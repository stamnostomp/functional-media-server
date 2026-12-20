-- | Push pipeline for the media-request queue (docs/libtorrent-integration.org,
-- phase 3). The Deluge HTTP\/JSON-RPC client is gone: every download-client
-- operation is an in-process FFI call through "FMS.Modules.Torrent.Client".
-- The pure title\/file matching and import-detection helpers are unchanged.
module FMS.Modules.Requests.Push
  ( slugify
  , autoApproveSize
  , matchesDownload
  , matchesRequestDownload
  , base64Encode
  , matchTorrentProgress
  , matchTorrentName
  , matchesTorrentTitle
  , matchesDownloadAny
  , importComplete
  , btihFromMagnet
  , parseProxiedPath
  , pushRequest
  , torrentStatuses
  , torrentStatusesRich
  , forceReannounce
  , readdTorrent
  ) where

import Control.Exception (SomeException, try)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Char (isDigit)
import Data.Maybe (catMaybes, listToMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>), (<.>), takeExtension)

import FMS.Modules.Metadata.Api.Types (cleanTitleForProvider)
import FMS.Modules.Requests.Types (normalizeTitle)
import FMS.Modules.Library.Scan (isMediaFile)
import qualified FMS.Modules.Torrent.Client as TC

-- | Pure: slug for fallback file names -- normalized title with spaces as
-- dashes; empty becomes "request".
slugify :: Text -> String
slugify t =
  let s = map (\c -> if c == ' ' then '-' else c) (T.unpack (normalizeTitle t))
  in if null s then "request" else s

-- | Pure: auto-approve decision (m20b). No known size -> approve; a known
-- size at or under @thresholdBytes@ -> approve.
autoApproveSize :: Maybe Integer -> Integer -> Bool
autoApproveSize mSize thresholdBytes =
  maybe True (<= thresholdBytes) mSize

-- | Pure: does any file name in the download dir normalize to the same
-- title as the request (extension stripped first)? Used to mark requests
-- Imported when a matching media file appears in the download dir.
matchesDownload :: Text -> [FilePath] -> Bool
matchesDownload title files0 =
  -- m97: only real media files can satisfy a request -- the .magnet/.nfo
  -- sidecars fms writes into the download dir normalize to the bare title
  -- and used to false-match (wrong-version import)
  let files = filter isMediaFile files0
      target = normalizeTitle title
      stripExt p =
        let e = takeExtension p
        in if null e then p else take (length p - length e) p
      -- m80: match against EVERY path component (Deluge saves into
      -- <downloads>/<Torrent.Name>/<release file>), not just the file name
      comps f = filter (not . T.null) (T.splitOn "/" (T.pack f))
      matches f =
        let nf c = normalizeTitle (T.pack (stripExt (T.unpack c)))
            n0 c = normalizeTitle c
            yearSuffix r = not (T.null target) && T.length (T.strip r) == 4 && T.all isDigit (T.strip r)
            -- m80b: compare the raw component too -- takeExtension mangles
            -- folder names containing dots in brackets (e.g. "[YTS.AM]")
            compOk c = let n = nf c
                       in n == target || n0 c == target || maybe False yearSuffix (T.stripPrefix target n)
        in any compOk (comps f)
  in any matches files

-- | m31: like 'matchesDownload' but also tries the SOURCE RELEASE name
-- (Deluge names files after the release, not the request title -- e.g.
-- title \"Shrek 2001\" vs file \"Shrek.2001.1080p.BluRay.x265-LAMA.mkv\").
-- Pure: title match OR release match.
matchesRequestDownload :: Text -> Maybe Text -> [FilePath] -> Bool
matchesRequestDownload title mRelease files =
  matchesDownload title files
  || maybe False (\rel -> matchesDownload rel files) mRelease

-- | Pure base64 encoder (RFC 4648 with padding; the @base64@ package is
-- not a dependency, so this is implemented here with bytestring only).
base64Encode :: BS.ByteString -> Text
base64Encode bs = T.pack (go (BSC.unpack bs))
  where
    alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" :: String
    go []           = ""
    go (a : b : c : rest) =
      let n = (fromEnum a `shiftL` 16) .|. (fromEnum b `shiftL` 8) .|. fromEnum c :: Int
      in [ alphabet !! ((n `shiftR` 18) .&. 63), alphabet !! ((n `shiftR` 12) .&. 63)
         , alphabet !! ((n `shiftR` 6) .&. 63), alphabet !! (n .&. 63) ] ++ go rest
    go [a, b] =
      let n = (fromEnum a `shiftL` 16) .|. (fromEnum b `shiftL` 8) :: Int
      in [ alphabet !! ((n `shiftR` 18) .&. 63), alphabet !! ((n `shiftR` 12) .&. 63)
         , alphabet !! ((n `shiftR` 6) .&. 63), '=' ]
    go [a] =
      let n = fromEnum a `shiftL` 16 :: Int
      in [ alphabet !! ((n `shiftR` 18) .&. 63), alphabet !! ((n `shiftR` 12) .&. 63), '=', '=' ]

-- | Parse a same-origin proxied indexer download path
-- @/Indexers/<id>/Download?r=<releaseId>@ into @(indexerId, releaseId)@.
-- Pure; used so the push pipeline can resolve proxied URLs in-process
-- instead of HTTP-fetching its own auth-gated route (m21 fix).
parseProxiedPath :: Text -> Maybe (Text, Text)
parseProxiedPath u =
  case T.stripPrefix "/Indexers/" u of
    Nothing -> Nothing
    Just rest ->
      let (iid, rq) = T.breakOn "/Download" rest
      in case T.stripPrefix "?r=" (T.drop 9 rq) of
           Just r | not (T.null iid) && not (T.null r) -> Just (iid, r)
           _ -> Nothing

-- | Push a release to the native libtorrent session (magnet preferred,
-- else fetch the .torrent and add it from disk). On ANY failure, fall back
-- to writing the magnet / torrent bytes into the download dir so an
-- external client or the auto-import can pick it up. Returns Right () when
-- the release is added to the session, Left err otherwise (m111: the
-- fallback is NOT a fake success -- the request is marked Failed).
-- The @resolveDownload@ callback resolves download URLs: same-origin
-- @/Indexers/...@ paths in-process (see 'parseProxiedPath'), anything else
-- by fetching the .torrent bytes (the caller owns the HTTP fetch, so this
-- module stays free of HTTP client code).
--
-- Torrents save into the session's default save path (the effective
-- download dir at session creation, see
-- 'FMS.Modules.Requests.Monad.getTorrentClient'); @downloadDir@ is used
-- for the fallback sidecars.
pushRequest
  :: TC.TorrentClient -- ^ shared native libtorrent client
  -> FilePath   -- ^ download dir (fallback sidecars)
  -> Maybe Text -- ^ magnet
  -> Maybe Text -- ^ download (torrent) url
  -> Text       -- ^ title (for the fallback slug)
  -> [Text]     -- ^ announce trackers to attach (m62/m79)
  -> (Text -> IO (Either String BS.ByteString)) -- ^ resolve a download url to .torrent bytes
  -> IO (Either String ())
pushRequest client downloadDir mMagnet mDownloadUrl title trackers resolveDownload = do
  eres <- try $ do
    createDirectoryIfMissing True downloadDir
    case (mMagnet, mDownloadUrl) of
      (Nothing, Nothing) -> pure (Left "no magnet or download url on request")
      _ -> do
        pushed <- tryPush
        case pushed of
          Right () -> pure (Right ())
          Left err -> do
            wrote <- writeFallback
            pure (Left (if wrote
                          then err ++ " - wrote source to download dir for manual pickup"
                          else err))
  case eres of
    Left (e :: SomeException) -> pure (Left ("push failed: " ++ show e))
    Right r                   -> pure r
  where
    slug = slugify title
    torrentPath = downloadDir </> (slug <.> "torrent")
    magnetPath = downloadDir </> (slug <.> "magnet")
    tryPush = case mMagnet of
      Just mag -> do
        er <- TC.addMagnet client mag
        case er of
          Right hash -> do
            attachTrackers hash
            pure (Right ())
          Left magnetErr ->
            -- m111: magnet add failed — when a .torrent download URL is
            -- also available, try addTorrentFile before giving up (some
            -- indexers' magnets are dead but the .torrent is fine)
            case mDownloadUrl of
              Nothing -> pure (Left (show magnetErr))
              Just u -> do
                ef <- resolveDownload u
                case ef of
                  Left fetchErr -> pure (Left (show magnetErr ++ "; torrent fetch: " ++ fetchErr))
                  Right bytes -> do
                    ef2 <- addFile bytes
                    pure (either (\fileErr -> Left (show magnetErr ++ "; torrent file: " ++ fileErr))
                                 Right ef2)
      Nothing -> case mDownloadUrl of
        Nothing -> pure (Left "no magnet")
        Just u -> do
          ef <- resolveDownload u
          case ef of
            Left err -> pure (Left err)
            Right bytes -> addFile bytes
    -- Write the .torrent into the download dir (it doubles as the fallback
    -- sidecar) and add it from disk.
    addFile bytes = do
      BS.writeFile torrentPath bytes
      er <- TC.addTorrentFile client torrentPath
      case er of
        Right hash -> do
          attachTrackers hash
          pure (Right ())
        Left e -> pure (Left (show e))
    -- m79: attach the refreshed public announce-tracker list explicitly
    -- (best-effort; libtorrent keeps existing trackers and ignores
    -- duplicates, so this is idempotent).
    attachTrackers hash
      | null trackers = pure ()
      | otherwise = do
          _ <- TC.addTrackers client hash trackers
          pure ()
    -- m111: the fallback writes the magnet/torrent into the download dir
    -- for MANUAL pickup, but nothing is actually downloading -- the caller
    -- marks the request Failed with the error instead of Downloading.
    writeFallback = case mMagnet of
      Just mag -> do
        BS.writeFile magnetPath (TE.encodeUtf8 mag)
        pure True
      Nothing -> doesFileExist torrentPath  -- written by addFile when the fetch succeeded

-- | Deluge-compatible state names for the live-status projections (the
-- Elm UI and 'importComplete' key off these strings).
stateName :: TC.TorrentState -> Text
stateName s = case s of
  TC.Queued             -> "Queued"
  TC.Checking           -> "Checking"
  TC.Downloading        -> "Downloading"
  TC.Finished           -> "Finished"
  TC.Seeding            -> "Seeding"
  TC.Allocating         -> "Allocating"
  TC.CheckingResumeData -> "CheckingResumeData"

-- | m37: live torrent statuses from the native session (replaces the
-- Deluge core.get_torrents_status poll). Returns @(name, state, progress
-- 0-100, download rate bytes/sec)@ per torrent; Left err on any failure.
-- Never throws.
torrentStatuses :: TC.TorrentClient -> IO (Either String [(Text, Text, Double, Double)])
torrentStatuses client = do
  e <- TC.listTorrents client
  pure (either (Left . show) (Right . map proj) e)
  where
    proj ti = (TC.tiName ti, stateName (TC.tiState ti), TC.tiProgress ti, fromIntegral (TC.tiDownRate ti))

-- | m82/m105: like 'torrentStatuses' but the rich 8-tuple
-- @(name, state, progress 0-100, rate, num_seeds, num_peers,
-- distributed_copies, total_done)@ the requests janitor needs.
--
-- NOTE: the FFI status snapshot does not carry libtorrent's
-- @distributed_copies@ yet, so copies is approximated by the connected
-- seed count (every seed is one full copy). The janitor's stall check
-- (@seeds == 0 || copies == 0@) therefore reduces to \"no seeds\", which
-- is the signal it needs.
torrentStatusesRich
  :: TC.TorrentClient
  -> IO (Either String [(Text, Text, Double, Double, Int, Int, Double, Double)])
torrentStatusesRich client = do
  e <- TC.listTorrents client
  pure (either (Left . show) (Right . map proj) e)
  where
    proj ti =
      ( TC.tiName ti, stateName (TC.tiState ti), TC.tiProgress ti, fromIntegral (TC.tiDownRate ti)
      , TC.tiSeeds ti, TC.tiPeers ti, fromIntegral (TC.tiSeeds ti), TC.tiTotalDone ti )

-- | m110: force an immediate tracker reannounce of an EXISTING torrent
-- (no remove/re-add). The requests janitor calls this for a stalled
-- torrent that still exists in the session: TorrentDay's tracker hands
-- out its full peer list only on the FIRST announce per (passkey,
-- info_hash) per ~1800s window, so a re-add that loses the race gets an
-- empty peer list — re-announcing the existing torrent does not burn that
-- one-shot. Never throws; Left carries the error.
forceReannounce :: TC.TorrentClient -> Text -> IO (Either String ())
forceReannounce client hash =
  either (Left . show) Right <$> TC.forceReannounce client hash

-- | m82: remove (keep data) + re-add a stalled torrent's magnet for fresh
-- peer state, then attach the announce trackers, reannounce and resume.
-- The janitor calls this for Downloading requests whose live torrent is
-- MISSING from the session (a NotFound on remove is fine — nothing to
-- remove). Never throws; Left carries the error.
readdTorrent
  :: TC.TorrentClient
  -> Text       -- ^ magnet
  -> Text       -- ^ info hash (btih)
  -> [Text]     -- ^ announce trackers
  -> IO (Either String ())
readdTorrent client magnet hash trackers = do
  er <- TC.removeTorrent client hash False
  case er of
    Left (TC.NotFound _) -> readd  -- missing = already removed
    Left e               -> pure (Left ("remove_torrent: " ++ show e))
    Right ()             -> readd
  where
    readd = do
      ea <- TC.addMagnet client magnet
      case ea of
        Left e -> pure (Left ("add_torrent_magnet: " ++ show e))
        Right hash' -> do
          -- best-effort: trackers + reannounce, then resume (critical)
          _ <- TC.addTrackers client hash' trackers
          _ <- TC.forceReannounce client hash'
          either (Left . show) Right <$> TC.resumeTorrent client hash'

-- | m37: pure matcher -- find the live torrent matching a request by
-- normalized name equality OR containment against the request title /
-- source release name. Returns the first match's @(progress, state)@.
matchTorrentProgress
  :: Text                              -- ^ request title
  -> Maybe Text                        -- ^ source release name (optional)
  -> [(Text, Text, Double, Double)]    -- ^ (torrent name, state, progress, rate)
  -> Maybe (Double, Text)
matchTorrentProgress title mRelease torrents =
  case matchTorrentName' title mRelease torrents of
    Nothing -> Nothing
    Just (name, st, prog) -> Just (prog, st)

-- | m80: like 'matchTorrentProgress' but also returns the matched live
-- torrent's NAME -- Deluge names the download folder/files after the torrent
-- name, not the request title, so file matching needs it when the release
-- name differs (e.g. request "Shrek 2001" pushed as a magnet whose swarm
-- name is "Shrek (2001) [1080p]").
matchTorrentName
  :: Text
  -> Maybe Text
  -> [(Text, Text, Double, Double)]
  -> Maybe Text
matchTorrentName title mRelease torrents =
  case matchTorrentName' title mRelease torrents of
    Nothing -> Nothing
    Just (name, _st, _prog) -> Just name

matchTorrentName'
  :: Text -> Maybe Text -> [(Text, Text, Double, Double)] -> Maybe (Text, Text, Double)
matchTorrentName' title mRelease torrents =
  listToMaybe [ (name, st, prog) | (name, st, prog, _rate) <- torrents, matchesOne name ]
  where
    matchesOne = matchesTorrentTitle title mRelease

-- | Pure: compare a torrent name against a request title and optional
-- source release name. Titles are cleaned of scene tags and release years;
-- when both sides carry a four-digit year they must agree, so a torrent
-- for a different year's release cannot match a request. Containment is
-- retained for the tag-stripped titles (e.g. torrent "Other Movie 2020"
-- still matches the untagged request title "Other Movie").
matchesTorrentTitle :: Text -> Maybe Text -> Text -> Bool
matchesTorrentTitle title mRelease name =
  let (ct, yTitle) = cleanTitleForProvider title
      mRel = fmap cleanTitleForProvider mRelease
      years = catMaybes [yTitle, mRel >>= snd]
      (cn, yName) = cleanTitleForProvider name
      -- Enforce the year only when both sides carry one. A missing year
      -- supplies no evidence of a mismatch, while conflicting explicit
      -- years must not match.
      yearOk = maybe True (\y -> null years || y `elem` years) yName
      titleOk c = not (T.null c)
               && (c == cn || T.isInfixOf c cn || T.isInfixOf cn c)
  in yearOk && any titleOk (ct : maybe [] (pure . fst) mRel)

-- | m80: does any candidate name match a file in the download dir? Used to
-- also try the live Deluge torrent name (see 'matchTorrentName') when the
-- request title / release name do not match the downloaded file name.
matchesDownloadAny :: [Text] -> [FilePath] -> Bool
matchesDownloadAny cands files = any (\c -> matchesDownload c files) cands

-- | m82: extract the info hash from @magnet:?xt=urn:btih:<hash>&...@.
btihFromMagnet :: Text -> Maybe Text
btihFromMagnet mag =
  case T.splitOn "urn:btih:" (T.toLower mag) of
    _ : rest : _ ->
      let h = T.take 40 rest
          hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
      in if T.length h == 40 && T.all hex h then Just (T.toLower h) else Nothing
    _ -> Nothing

-- | m38: should a Downloading request be marked Imported? When a live
-- Deluge torrent matches (by title/release name), only when it is complete
-- (progress >= 99.9 or state Seeding) -- Deluge creates the file
-- immediately and fills it progressively. When no torrent matches (fallback
-- file mode), keep the file-exists behavior. m111: fail-closed -- when
-- no live Deluge torrent matches (either Deluge is unreachable and the
-- status list is empty, or Deluge is reachable but no torrent name matches
-- the request title/release), return False. A matching file on disk is NOT
-- sufficient evidence of completion -- Deluge creates files immediately
-- and fills them progressively, so a partial file must never mark a request
-- Imported. The request stays Downloading until the live torrent reports
-- >= 99.9% or Seeding.
importComplete :: Bool -> [(Text, Text, Double, Double)] -> Text -> Maybe Text -> Bool
importComplete _statusQueryOk statuses title mRelease =
  case matchTorrentProgress title mRelease statuses of
    Just (p, st) -> p >= 99.9 || st == "Seeding"
    Nothing      -> False