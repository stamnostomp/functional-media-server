module FMS.Modules.Requests.Janitor
  ( startRequestsJanitor
  , StallAction(..)
  , stallAction
  , cooldownElapsed
  ) where

-- | m82/m110/m113: requests janitor thread. Every 60s it asks the native
-- libtorrent session for the rich torrent statuses
-- (name/state/progress/rate/seeds/peers/copies) and:
--
-- * m113: imports the media of every Downloading request whose live
--   torrent reports DONE (>= 99.9% / Seeding) via markImported --
--   previously that only ran on GET /Requests, so a finished download sat
--   un-imported until someone opened the Requests page;
-- * for every Downloading request whose live torrent matches but has ~0
--   progress AND 0 connected seeds/copies, recovers it at most once per 30
--   minutes per request (m102; was 10). m110: when the stalled torrent
--   STILL EXISTS in the session the janitor calls forceReannounce on it
--   instead of removing + re-adding — TorrentDay's tracker
--   (td.jumbohostpro.eu, passkey in the announce URL) returns the FULL peer
--   list only on the FIRST announce per (passkey, info_hash) per ~1800s
--   window, and the server shares the desktop's passkey, so a re-add that
--   loses the race gets HTTP 200 "Announce OK" with an EMPTY peer list and
--   the torrent stalls at 0 real copies. Only when the torrent is MISSING
--   from the session does the janitor fall back to the remove + re-add path.
--
-- Phase 3 (docs/libtorrent-integration.org): the status poll and recovery
-- actions are in-process FFI calls through the shared TorrentClient — no
-- Deluge HTTP/JSON-RPC anymore.

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, catch)
import Control.Monad (forever, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HM
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)

import FMS.Core.Monad (AppEnv, AppM, logInfo, logWarn, runApp)
import FMS.Modules.AnnounceTrackers (currentAnnounceTrackers)
import FMS.Modules.Requests.Monad (MonadRequests (..), getTorrentClient)
import FMS.Modules.Requests.Push
  ( btihFromMagnet
  , forceReannounce
  , importComplete
  , readdTorrent
  , torrentStatusesRich
  , matchesTorrentTitle
  )
import FMS.Modules.Requests.Routes (markImported)
import FMS.Modules.Requests.Types (Request (..), RequestStatus (..))
import FMS.Modules.Torrent.Client (TorrentClient)

-- | Stalled-torrent threshold: progress below 0.5% with 0 connected seeds.
stalledProgress :: Double
stalledProgress = 0.5

-- | Minimum seconds between recovery actions (force_reannounce OR re-add)
-- of the same request.
-- m102: raised 600 -> 1800 (30 min) to reduce announce storms against the
-- NAT (each re-add triggers a full reannounce; hammering it every 10 min
-- wedges deluged into CPU spin). m110: the same cooldown also gates
-- force_reannounce — the TorrentDay tracker window is ~1800s per
-- (passkey, info_hash), so more frequent announces are useless.
recoveryCooldownSecs :: NominalDiffTime
recoveryCooldownSecs = 1800

-- | m110: recovery action for a stalled request.
data StallAction
  = ForceReannounce  -- ^ torrent still exists in the session: forceReannounce it
  | Readd            -- ^ torrent missing from the session: remove + re-add the magnet
  deriving (Eq, Show)

-- | Pure (m110): decide the recovery action for a request.
-- @torrentPresent@ = the request's torrent still exists in the session;
-- @stalled@ = it is stalled (live progress below 'stalledProgress' with 0
-- seeds/copies; a torrent missing from the session counts as stalled).
-- Healthy requests get 'Nothing'; a present stalled torrent gets
-- 'ForceReannounce' (re-announcing the existing torrent does not burn
-- TorrentDay's one-shot peer-list announce); a missing torrent gets 'Readd'.
stallAction :: Bool -> Bool -> Maybe StallAction
stallAction _ False     = Nothing
stallAction True  True  = Just ForceReannounce
stallAction False True  = Just Readd

-- | Pure (m110): True when @rid@ is outside its recovery cooldown window
-- (or was never acted on). Gates BOTH force_reannounce and re-adds so the
-- janitor never announce-spams within the ~1800s tracker window.
cooldownElapsed :: HashMap Text UTCTime -> UTCTime -> Text -> Bool
cooldownElapsed last now rid =
  maybe True (\t -> diffUTCTime now t >= recoveryCooldownSecs) (HM.lookup rid last)

-- | Fork the janitor loop (called once from the requests module init).
startRequestsJanitor :: AppM ()
startRequestsJanitor = do
  env <- ask
  liftIO $ do
    ref <- newIORef (HM.empty :: HashMap Text UTCTime)
    _ <- forkIO (janitorLoop env ref `catch` \e ->
          void (runApp env (logWarn ("requests janitor: thread died: " <> T.pack (show (e :: SomeException))))))
    pure ()

janitorLoop :: AppEnv -> IORef (HashMap Text UTCTime) -> IO ()
janitorLoop env ref = forever $ do
  threadDelay 60000000   -- 60s
  void (runApp env (janitorPass ref)) `catch` \e ->
    void (runApp env (logWarn ("requests janitor: pass failed: " <> T.pack (show (e :: SomeException)))))

janitorPass :: IORef (HashMap Text UTCTime) -> AppM ()
janitorPass ref = do
  ec <- getTorrentClient
  case ec of
    Left _ -> pure ()   -- client disabled/unavailable: nothing to recover
    Right client -> do
      reqs <- listRequests
      eres <- liftIO (torrentStatusesRich client)
      case eres of
        Left _ -> pure ()
        Right sts -> do
          trackers <- currentAnnounceTrackers
          now <- liftIO getCurrentTime
          let downloading = [ r | r <- reqs, reqStatus r == Downloading, isJust (reqMagnet r) ]
              -- 4-tuple projection for the import-complete check / markImported
              basic = map (\(n, s, p, r, _, _, _, _) -> (n, s, p, r)) sts
          -- m113: import the media as soon as the torrent backend reports
          -- a Downloading request done (>= 99.9% / Seeding). The download-dir
          -- scan + library rescan only run when something actually completed;
          -- 'markImported' re-checks every condition fail-closed (matching
          -- media file present, live torrent complete) before marking
          -- anything Imported.
          when (any (\r -> importComplete True basic (reqTitle r) (reqSourceRelease r))
                    [ r | r <- reqs, reqStatus r == Downloading ]) $
            markImported True basic reqs
          mapM_ (recoverOne client trackers sts ref now) downloading

-- | One stalled-download recovery attempt for a request.
recoverOne
  :: TorrentClient
  -> [Text]
  -> [(Text, Text, Double, Double, Int, Int, Double, Double)]
  -> IORef (HashMap Text UTCTime)
  -> UTCTime
  -> Request
  -> AppM ()
recoverOne client trackers sts ref now r =
  case matchRich (reqTitle r) (reqSourceRelease r) sts of
    Just (_name, _state, prog, _rate, seeds, _peers, copies, _done) ->
      runAction (stallAction True (prog < stalledProgress && (seeds == 0 || copies == 0)))
    -- m110: no matching torrent in the session -> missing = stalled -> re-add
    Nothing ->
      runAction (stallAction False True)
  where
    runAction Nothing            = pure ()
    runAction (Just ForceReannounce) = tryForceReannounce client ref now r
    runAction (Just Readd)           = tryReadd client trackers ref now r

-- | m110: forceReannounce the EXISTING stalled torrent (no re-add) at most
-- once per cooldown window per request.
tryForceReannounce :: TorrentClient -> IORef (HashMap Text UTCTime) -> UTCTime -> Request -> AppM ()
tryForceReannounce client ref now r = do
  last <- liftIO (readIORef ref)
  when (cooldownElapsed last now (reqId r)) $
    case reqMagnet r >>= btihFromMagnet of
      Just hash -> do
        eres <- liftIO (forceReannounce client hash)
        case eres of
          Right () -> do
            liftIO (modifyIORef' ref (HM.insert (reqId r) now))
            logInfo ("requests janitor: force_reannounce'd stalled torrent for request " <> reqId r <> " (" <> reqTitle r <> ")")
          Left err ->
            logWarn ("requests janitor: force_reannounce failed for " <> reqTitle r <> ": " <> T.pack err)
      Nothing -> pure ()

-- | Re-add at most once per cooldown window per request.
tryReadd :: TorrentClient -> [Text] -> IORef (HashMap Text UTCTime) -> UTCTime -> Request -> AppM ()
tryReadd client trackers ref now r = do
  last <- liftIO (readIORef ref)
  when (cooldownElapsed last now (reqId r)) $
    case (reqMagnet r, reqMagnet r >>= btihFromMagnet) of
      (Just mag, Just hash) -> do
        eres <- liftIO (readdTorrent client mag hash trackers)
        case eres of
          Right () -> do
            liftIO (modifyIORef' ref (HM.insert (reqId r) now))
            logInfo ("requests janitor: re-added stalled torrent for request " <> reqId r <> " (" <> reqTitle r <> ")")
          Left err ->
            logWarn ("requests janitor: re-add failed for " <> reqTitle r <> ": " <> T.pack err)
      _ -> pure ()

-- | m82/m105: match a request against the rich status list (same normalized
-- equality/containment rule as matchTorrentProgress, on 8-tuples).
matchRich
  :: Text
  -> Maybe Text
  -> [(Text, Text, Double, Double, Int, Int, Double, Double)]
  -> Maybe (Text, Text, Double, Double, Int, Int, Double, Double)
matchRich title mRelease torrents =
  case filter matchesOne torrents of
    (t : _) -> Just t
    []      -> Nothing
  where
    matchesOne (name, _st, _prog, _rate, _seeds, _peers, _copies, _done) =
      matchesTorrentTitle title mRelease name