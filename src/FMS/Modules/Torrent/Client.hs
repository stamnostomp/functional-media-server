-- | Safe, high-level client for the native libtorrent session
-- (docs\/libtorrent-integration.org, phases 1-2). Replaces the Deluge
-- HTTP\/JSON-RPC layer: every operation is an in-process FFI call.
--
-- Resource safety: the session handle lives in a 'ForeignPtr' whose
-- finalizer destroys the libtorrent session, so even a leaked
-- 'TorrentClient' cannot leak the C++ object. 'withClient' additionally
-- gives deterministic, bracket-style cleanup. No raw 'Ptr' escapes this
-- module — the 'TorrentClient' constructor is not exported.
--
-- Error convention: session acquisition ('newClient') throws
-- 'TorrentError' (it is an 'Exception'), while per-torrent operations
-- return @Either 'TorrentError' a@.
module FMS.Modules.Torrent.Client
  ( -- * Client lifecycle
    TorrentClient
  , ClientConfig (..)
  , defaultClientConfig
  , newClient
  , closeClient
  , withClient
    -- * Types
  , TorrentInfo (..)
  , TorrentState (..)
  , TorrentError (..)
  , SessionStats (..)
  , toState
    -- * Operations
  , addMagnet
  , addTorrentFile
  , listTorrents
  , getTorrent
  , pauseTorrent
  , resumeTorrent
  , removeTorrent
  , forceReannounce
  , addTrackers
  , moveStorage
    -- * Settings
  , setRateLimits
  , setDht
  , setUploadLimit
  , setDownloadLimit
  , setListenPort
    -- * Session stats
  , getSessionStats
    -- * VPN port forwarding
  , readForwardedPort
  , resolveListenPort
  ) where

import Control.Exception (Exception, IOException, bracket, evaluate, finally, throwIO, try)
import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.C.Types (CInt)
import Foreign.ForeignPtr
  (ForeignPtr, finalizeForeignPtr, newForeignPtr, withForeignPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (withArray)
import Foreign.Marshal.Utils (withMany)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek, peekElemOff)
import System.Directory (createDirectoryIfMissing)
import Text.Read (readMaybe)

import qualified FMS.Modules.Torrent.FFI as FFI

-- | A live libtorrent session. Opaque: the underlying 'ForeignPtr' is
-- private so no raw pointer can escape. Do not use a client after
-- 'closeClient'; prefer 'withClient' for scoped usage.
newtype TorrentClient = TorrentClient (ForeignPtr FFI.LtSession)

-- | Session configuration. Rate limits etc. are applied with
-- 'setRateLimits' \/ 'setUploadLimit' \/ 'setDownloadLimit' \/ 'setDht'
-- after creation.
data ClientConfig = ClientConfig
  { ccDownloadDir :: FilePath  -- ^ default save path (created if missing)
  , ccListenPort  :: Int       -- ^ BitTorrent listen port; <= 0 = 6881
  , ccForwardedPortFile :: Maybe FilePath
      -- ^ gluetun VPN forwarded-port file (e.g.
      -- @.\/var\/gluetun\/forwarded_port@). When 'Just' and the file
      -- holds a valid port at session init, it overrides
      -- 'ccListenPort' (phase 2, replaces deluge-port-sync.sh).
  } deriving (Eq, Show)

-- | Defaults: save into the current directory, libtorrent default port,
-- no forwarded-port file.
defaultClientConfig :: ClientConfig
defaultClientConfig = ClientConfig
  { ccDownloadDir = "."
  , ccListenPort  = 0
  , ccForwardedPortFile = Nothing
  }

-- | Errors surfaced by the native client. 'NotFound' carries the
-- requested info hash; the others carry the C wrapper's error message.
data TorrentError
  = SessionError Text  -- ^ session creation failed
  | AddFailed Text     -- ^ magnet could not be added
  | NotFound Text      -- ^ no torrent with this info hash
  | FFIError Text      -- ^ any other C-side failure
  deriving (Eq, Show)

instance Exception TorrentError

-- | Create a session (throws 'SessionError' on failure). The download
-- directory is created if missing. The listen port comes from
-- 'resolveListenPort' (gluetun forwarded-port file wins over
-- 'ccListenPort'). The session is also protected by a GC finalizer, but
-- prefer 'withClient' or an explicit 'closeClient'.
newClient :: ClientConfig -> IO TorrentClient
newClient cfg = do
  createDirectoryIfMissing True (ccDownloadDir cfg)
  port <- resolveListenPort cfg
  p <- withCString (ccDownloadDir cfg) $ \dir ->
    FFI.c_lt_session_create dir (fromIntegral port)
  if p == nullPtr
    then do
      msg <- lastErrorText
      throwIO (SessionError msg)
    else TorrentClient <$> newForeignPtr FFI.c_lt_session_destroy_finalizer p

-- | Deterministically destroy the session (runs the finalizer now; the
-- GC will not run it again). The client must not be used afterwards.
closeClient :: TorrentClient -> IO ()
closeClient (TorrentClient fp) = finalizeForeignPtr fp

-- | Scoped session usage: @withClient cfg $ \\c -> ...@. The session is
-- destroyed when the action finishes, including on exceptions.
withClient :: ClientConfig -> (TorrentClient -> IO a) -> IO a
withClient cfg = bracket (newClient cfg) closeClient

-- | Snapshot of one torrent, mirroring the shape the Deluge client used
-- to report (so the Requests\/Torrents\/Janitor modules can swap over in
-- later phases without API-shape changes).
data TorrentInfo = TorrentInfo
  { tiInfoHash  :: Text
  , tiName      :: Text
  , tiState     :: TorrentState
  , tiProgress  :: Double    -- ^ 0-100
  , tiDownRate  :: Int       -- ^ payload bytes\/sec
  , tiUpRate    :: Int       -- ^ payload bytes\/sec
  , tiSeeds     :: Int
  , tiPeers     :: Int
  , tiTotalDone :: Double    -- ^ bytes
  , tiTotalSize :: Double    -- ^ bytes
  , tiSavePath  :: FilePath
  , tiEta       :: Int       -- ^ seconds, -1 = unknown
  } deriving (Eq, Show)

-- | Deluge-compatible state names. libtorrent's @downloading_metadata@
-- maps to 'Queued' (no data is transferring yet).
data TorrentState
  = Queued
  | Checking
  | Downloading
  | Finished
  | Seeding
  | Allocating
  | CheckingResumeData
  deriving (Eq, Show)

-- | Map libtorrent's @torrent_status::state_t@ (verified against
-- libtorrent 2.0.x: values are 1..7, not 0..6).
toState :: Int -> TorrentState
toState 1 = Checking
toState 2 = Queued               -- downloading_metadata
toState 3 = Downloading
toState 4 = Finished
toState 5 = Seeding
toState 6 = Allocating
toState 7 = CheckingResumeData
toState _ = Queued               -- unknown/future state: treat as queued

-- | Add a magnet URI; returns the torrent's hex info hash. Adding a
-- duplicate succeeds and returns the existing torrent's hash.
addMagnet :: TorrentClient -> Text -> IO (Either TorrentError Text)
addMagnet (TorrentClient fp) magnet =
  withForeignPtr fp $ \s ->
    withCString (T.unpack magnet) $ \m ->
      bracket (FFI.c_lt_add_magnet s m nullPtr)
              (\r -> unless (r == nullPtr) (FFI.c_lt_free_string r))
              $ \r ->
        if r == nullPtr
          then Left . AddFailed <$> lastErrorText
          else Right . T.pack <$> peekCString r

-- | Add a .torrent file from disk; returns the torrent's hex info hash.
-- Uses the session default save path ('ccDownloadDir').
addTorrentFile :: TorrentClient -> FilePath -> IO (Either TorrentError Text)
addTorrentFile (TorrentClient fp) path =
  withForeignPtr fp $ \s ->
    withCString path $ \p ->
      bracket (FFI.c_lt_add_torrent_file s p nullPtr)
              (\r -> unless (r == nullPtr) (FFI.c_lt_free_string r))
              $ \r ->
        if r == nullPtr
          then Left . AddFailed <$> lastErrorText
          else Right . T.pack <$> peekCString r

-- | Snapshot every torrent in the session.
listTorrents :: TorrentClient -> IO (Either TorrentError [TorrentInfo])
listTorrents (TorrentClient fp) =
  withForeignPtr fp $ \s ->
    alloca $ \(cntPtr :: Ptr CInt) -> do
      arr <- FFI.c_lt_get_torrents s cntPtr
      if arr == nullPtr
        then Left . FFIError <$> lastErrorText
        else do
          n <- peek cntPtr
          let count = fromIntegral n :: Int
          sts <- mapM (peekElemOff arr) [0 .. count - 1]
                   `finally` FFI.c_lt_free_torrents arr
          pure (Right (map toTorrentInfo sts))

-- | Snapshot one torrent by hex info hash.
getTorrent :: TorrentClient -> Text -> IO (Either TorrentError TorrentInfo)
getTorrent (TorrentClient fp) hash =
  withForeignPtr fp $ \s ->
    withCString (T.unpack hash) $ \h ->
      alloca $ \(out :: Ptr FFI.LtStatus) -> do
        rc <- FFI.c_lt_get_torrent s h out
        case rc of
          0 -> Right . toTorrentInfo <$> peek out
          1 -> pure (Left (NotFound hash))
          _ -> Left . FFIError <$> lastErrorText

-- | Pause a torrent (stays paused until 'resumeTorrent').
pauseTorrent :: TorrentClient -> Text -> IO (Either TorrentError ())
pauseTorrent = torrentOp FFI.c_lt_pause_torrent

-- | Resume a paused torrent.
resumeTorrent :: TorrentClient -> Text -> IO (Either TorrentError ())
resumeTorrent = torrentOp FFI.c_lt_resume_torrent

-- | Force an immediate tracker reannounce (Janitor stall recovery).
forceReannounce :: TorrentClient -> Text -> IO (Either TorrentError ())
forceReannounce = torrentOp FFI.c_lt_force_reannounce

-- | Remove a torrent; 'True' also deletes the downloaded data.
removeTorrent :: TorrentClient -> Text -> Bool -> IO (Either TorrentError ())
removeTorrent (TorrentClient fp) hash deleteFiles =
  withForeignPtr fp $ \s ->
    withCString (T.unpack hash) $ \h -> do
      rc <- FFI.c_lt_remove_torrent s h (if deleteFiles then 1 else 0)
      case rc of
        0 -> pure (Right ())
        1 -> pure (Left (NotFound hash))
        _ -> Left . FFIError <$> lastErrorText

-- | Add announce trackers to a torrent (phase 2). Existing trackers are
-- kept and duplicates are ignored by libtorrent; empty URLs are
-- skipped. Call 'forceReannounce' afterwards for immediate effect.
addTrackers :: TorrentClient -> Text -> [Text] -> IO (Either TorrentError ())
addTrackers (TorrentClient fp) hash urls =
  withForeignPtr fp $ \s ->
    withCString (T.unpack hash) $ \h ->
      withMany withCString (map T.unpack urls) $ \cstrs ->
        withArray cstrs $ \arr -> do
          rc <- FFI.c_lt_torrent_set_trackers s h arr (fromIntegral (length urls))
          case rc of
            0 -> pure (Right ())
            1 -> pure (Left (NotFound hash))
            _ -> Left . FFIError <$> lastErrorText

-- | Move a torrent's storage to a new directory (phase 2), e.g. moving
-- completed downloads out of the download dir. The directory is created
-- if missing; libtorrent moves the files asynchronously and replaces
-- existing files at the destination.
moveStorage :: TorrentClient -> Text -> FilePath -> IO (Either TorrentError ())
moveStorage (TorrentClient fp) hash newPath =
  withForeignPtr fp $ \s ->
    withCString (T.unpack hash) $ \h ->
      withCString newPath $ \p -> do
        createDirectoryIfMissing True newPath
        rc <- FFI.c_lt_torrent_move_storage s h p
        case rc of
          0 -> pure (Right ())
          1 -> pure (Left (NotFound hash))
          _ -> Left . FFIError <$> lastErrorText

-- | Session rate limits in bytes\/sec; <= 0 means unlimited.
setRateLimits :: TorrentClient -> Int -> Int -> IO (Either TorrentError ())
setRateLimits (TorrentClient fp) downBps upBps =
  withForeignPtr fp $ \s -> do
    rc <- FFI.c_lt_set_rate_limits s (fromIntegral downBps) (fromIntegral upBps)
    if rc == 0
      then pure (Right ())
      else Left . FFIError <$> lastErrorText

-- | Enable\/disable DHT.
setDht :: TorrentClient -> Bool -> IO (Either TorrentError ())
setDht (TorrentClient fp) enable =
  withForeignPtr fp $ \s -> do
    rc <- FFI.c_lt_set_dht s (if enable then 1 else 0)
    if rc == 0
      then pure (Right ())
      else Left . FFIError <$> lastErrorText

-- | Session upload limit in bytes\/sec; <= 0 means unlimited.
setUploadLimit :: TorrentClient -> Int -> IO (Either TorrentError ())
setUploadLimit (TorrentClient fp) bps =
  withForeignPtr fp $ \s -> do
    rc <- FFI.c_lt_set_upload_limit s (fromIntegral bps)
    if rc == 0
      then pure (Right ())
      else Left . FFIError <$> lastErrorText

-- | Session download limit in bytes\/sec; <= 0 means unlimited.
setDownloadLimit :: TorrentClient -> Int -> IO (Either TorrentError ())
setDownloadLimit (TorrentClient fp) bps =
  withForeignPtr fp $ \s -> do
    rc <- FFI.c_lt_set_download_limit s (fromIntegral bps)
    if rc == 0
      then pure (Right ())
      else Left . FFIError <$> lastErrorText

-- | Rebind the BitTorrent listen port (1..65535), e.g. when gluetun's
-- VPN forwarded port changes. Out-of-range ports are rejected without
-- touching the session. For periodic re-reads of the forwarded-port
-- file, compose 'readForwardedPort' with this function (a SIGHUP
-- handler can do the same).
setListenPort :: TorrentClient -> Int -> IO (Either TorrentError ())
setListenPort (TorrentClient fp) port
  | port <= 0 || port >= 65536 =
      pure (Left (FFIError (T.pack
        ("setListenPort: port out of range (1-65535): " ++ show port))))
  | otherwise =
      withForeignPtr fp $ \s -> do
        rc <- FFI.c_lt_set_listen_port s (fromIntegral port)
        if rc == 0
          then pure (Right ())
          else Left . FFIError <$> lastErrorText

-- Session stats -------------------------------------------------------------

-- | Session-wide statistics snapshot (phase 2), for @GET /Torrents/Status@
-- and the dashboard in later phases.
data SessionStats = SessionStats
  { ssTotalDownload :: Double  -- ^ payload bytes received since session start
  , ssTotalUpload   :: Double  -- ^ payload bytes sent since session start
  , ssDownRate      :: Int     -- ^ payload bytes\/sec, sum over torrents
  , ssUpRate        :: Int     -- ^ payload bytes\/sec, sum over torrents
  , ssNumPeers      :: Int     -- ^ connected peers, session-wide
  , ssNumTorrents   :: Int     -- ^ torrents in the session
  , ssDhtNodes      :: Int     -- ^ DHT routing table nodes (0 = DHT off)
  , ssDhtTorrents   :: Int     -- ^ torrents tracked in the DHT
  } deriving (Eq, Show)

-- | Snapshot session-wide statistics. Blocks briefly (up to ~2s in the
-- worst case) while libtorrent produces its stats alert.
getSessionStats :: TorrentClient -> IO (Either TorrentError SessionStats)
getSessionStats (TorrentClient fp) =
  withForeignPtr fp $ \s ->
    alloca $ \(out :: Ptr FFI.LtSessionStats) -> do
      rc <- FFI.c_lt_get_session_stats s out
      if rc == 0
        then Right . toSessionStats <$> peek out
        else Left . FFIError <$> lastErrorText

-- VPN port forwarding -------------------------------------------------------

-- | Read the VPN-forwarded port from gluetun's forwarded_port file
-- (e.g. @.\/var\/gluetun\/forwarded_port@, the file the old
-- deluge-port-sync.sh timer watched). Returns 'Nothing' when the file
-- is missing, unreadable, or does not contain a valid port (1..65535),
-- so callers can fall back to a configured port. Never throws.
readForwardedPort :: FilePath -> IO (Maybe Int)
readForwardedPort path = do
  -- Force the lazy readFile inside try so read errors are caught too.
  r <- try (readFile path >>= \s -> evaluate (length s) >> pure s)
  pure $ case r of
    Left (_ :: IOException) -> Nothing
    Right s -> do
      p <- readMaybe (T.unpack (T.strip (T.pack s)))
      if p > 0 && p < 65536 then Just p else Nothing

-- | Effective listen port for a config: the gluetun forwarded-port file
-- (when configured and readable) wins over 'ccListenPort'. Used by
-- 'newClient' at session init; exposed so callers can report or re-check
-- the effective port.
resolveListenPort :: ClientConfig -> IO Int
resolveListenPort cfg = do
  mFwd <- maybe (pure Nothing) readForwardedPort (ccForwardedPortFile cfg)
  pure (fromMaybe (ccListenPort cfg) mFwd)

-- Internals -----------------------------------------------------------------

-- | Shared shape for the by-hash operations returning 0\/1\/-1.
torrentOp
  :: (Ptr FFI.LtSession -> CString -> IO CInt)
  -> TorrentClient
  -> Text
  -> IO (Either TorrentError ())
torrentOp op (TorrentClient fp) hash =
  withForeignPtr fp $ \s ->
    withCString (T.unpack hash) $ \h -> do
      rc <- op s h
      case rc of
        0 -> pure (Right ())
        1 -> pure (Left (NotFound hash))
        _ -> Left . FFIError <$> lastErrorText

toTorrentInfo :: FFI.LtStatus -> TorrentInfo
toTorrentInfo st = TorrentInfo
  { tiInfoHash  = T.pack (FFI.lsInfoHash st)
  , tiName      = T.pack (FFI.lsName st)
  , tiState     = toState (FFI.lsState st)
  , tiProgress  = FFI.lsProgress st * 100
  , tiDownRate  = FFI.lsDownRate st
  , tiUpRate    = FFI.lsUpRate st
  , tiSeeds     = FFI.lsSeeds st
  , tiPeers     = FFI.lsPeers st
  , tiTotalDone = FFI.lsTotalDone st
  , tiTotalSize = FFI.lsTotalSize st
  , tiSavePath  = FFI.lsSavePath st
  , tiEta       = FFI.lsEta st
  }

toSessionStats :: FFI.LtSessionStats -> SessionStats
toSessionStats ss = SessionStats
  { ssTotalDownload = FFI.lssTotalDownload ss
  , ssTotalUpload   = FFI.lssTotalUpload ss
  , ssDownRate      = FFI.lssDownRate ss
  , ssUpRate        = FFI.lssUpRate ss
  , ssNumPeers      = FFI.lssNumPeers ss
  , ssNumTorrents   = FFI.lssNumTorrents ss
  , ssDhtNodes      = FFI.lssDhtNodes ss
  , ssDhtTorrents   = FFI.lssDhtTorrents ss
  }

-- | Peek the C wrapper's thread-local error message immediately (the
-- buffer is reused by the next failing call).
lastErrorText :: IO Text
lastErrorText = do
  p <- FFI.c_lt_last_error
  if p == nullPtr
    then pure (T.pack "unknown error")
    else T.pack <$> peekCString p