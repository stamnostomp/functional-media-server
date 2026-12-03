module FMS.Modules.Requests.Janitor
  ( startRequestsJanitor
  , StallAction(..)
  , stallAction
  , cooldownElapsed
  ) where

-- | m82/m110: requests janitor thread. Every 60s it asks Deluge for the rich
-- torrent statuses (name/state/progress/rate/seeds/peers/copies) and, for
-- every Downloading request whose live torrent matches but has ~0 progress
-- AND 0 connected seeds/copies, recovers it at most once per 30 minutes per
-- request (m102; was 10). m110: when the stalled torrent STILL EXISTS in
-- deluge the janitor now calls core.force_reannounce on it instead of
-- removing + re-adding — TorrentDay's tracker (td.jumbohostpro.eu, passkey
-- in the announce URL) returns the FULL peer list only on the FIRST
-- announce per (passkey, info_hash) per ~1800s window, and the server
-- shares the desktop's passkey, so a re-add that loses the race gets HTTP
-- 200 "Announce OK" with an EMPTY peer list and the torrent stalls at 0
-- real copies. Only when the torrent is MISSING from deluge does the
-- janitor fall back to the remove + re-add path.

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, catch)
import Control.Monad (forever, unless, void, when)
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
import FMS.Modules.Requests.Monad (MonadRequests (..), getRequestSettings)
import FMS.Modules.Requests.Push
  ( btihFromMagnet
  , delugeForceReannounce
  , delugeReaddTorrent
  , delugeTorrentStatusesRich
  , matchesTorrentTitle
  )
import FMS.Modules.Requests.Types (Request (..), RequestSettings (..), RequestStatus (..))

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
  = ForceReannounce  -- ^ torrent still exists in deluge: core.force_reannounce it
  | Readd            -- ^ torrent missing from deluge: remove + re-add the magnet
  deriving (Eq, Show)

-- | Pure (m110): decide the recovery action for a request.
-- @torrentPresent@ = the request's torrent still exists in deluge;
-- @stalled@ = it is stalled (live progress below 'stalledProgress' with 0
-- seeds/copies; a torrent missing from deluge counts as stalled).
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
  s <- getRequestSettings
  unless (T.null (rsDelugeUrl s)) $ do
    reqs <- listRequests
    eres <- liftIO (delugeTorrentStatusesRich (rsDelugeUrl s) (rsDelugePassword s))
    case eres of
      Left _ -> pure ()
      Right sts -> do
        trackers <- currentAnnounceTrackers
        now <- liftIO getCurrentTime
        let dir = T.unpack (rsDownloadDir s)
            downloading = [ r | r <- reqs, reqStatus r == Downloading, isJust (reqMagnet r) ]
        mapM_ (recoverOne s dir trackers sts ref now) downloading

-- | One stalled-download recovery attempt for a request.
recoverOne
  :: RequestSettings
  -> FilePath
  -> [Text]
  -> [(Text, Text, Double, Double, Int, Int, Double, Double)]
  -> IORef (HashMap Text UTCTime)
  -> UTCTime
  -> Request
  -> AppM ()
recoverOne s dir trackers sts ref now r =
  case matchRich (reqTitle r) (reqSourceRelease r) sts of
    Just (_name, _state, prog, _rate, seeds, _peers, copies, _done) ->
      runAction (stallAction True (prog < stalledProgress && (seeds == 0 || copies == 0)))
    -- m110: no matching torrent in deluge -> missing = stalled -> re-add
    Nothing ->
      runAction (stallAction False True)
  where
    runAction Nothing            = pure ()
    runAction (Just ForceReannounce) = tryForceReannounce s ref now r
    runAction (Just Readd)           = tryReadd s dir trackers ref now r

-- | m110: force_reannounce the EXISTING stalled torrent (no re-add) at most
-- once per cooldown window per request.
tryForceReannounce :: RequestSettings -> IORef (HashMap Text UTCTime) -> UTCTime -> Request -> AppM ()
tryForceReannounce s ref now r = do
  last <- liftIO (readIORef ref)
  when (cooldownElapsed last now (reqId r)) $
    case reqMagnet r >>= btihFromMagnet of
      Just hash -> do
        eres <- liftIO (delugeForceReannounce (rsDelugeUrl s) (rsDelugePassword s) hash)
        case eres of
          Right () -> do
            liftIO (modifyIORef' ref (HM.insert (reqId r) now))
            logInfo ("requests janitor: force_reannounce'd stalled torrent for request " <> reqId r <> " (" <> reqTitle r <> ")")
          Left err ->
            logWarn ("requests janitor: force_reannounce failed for " <> reqTitle r <> ": " <> T.pack err)
      Nothing -> pure ()

-- | Re-add at most once per cooldown window per request.
tryReadd :: RequestSettings -> FilePath -> [Text] -> IORef (HashMap Text UTCTime) -> UTCTime -> Request -> AppM ()
tryReadd s dir trackers ref now r = do
  last <- liftIO (readIORef ref)
  when (cooldownElapsed last now (reqId r)) $
    case (reqMagnet r, reqMagnet r >>= btihFromMagnet) of
      (Just mag, Just hash) -> do
        eres <- liftIO (delugeReaddTorrent (rsDelugeUrl s) (rsDelugePassword s) dir mag hash trackers)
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
