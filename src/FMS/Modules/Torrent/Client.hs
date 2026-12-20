-- | Safe, high-level client for the native libtorrent session
-- (docs\/libtorrent-integration.org, phase 1). Replaces the Deluge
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
  , toState
    -- * Operations
  , addMagnet
  , listTorrents
  , getTorrent
  , pauseTorrent
  , resumeTorrent
  , removeTorrent
  , forceReannounce
    -- * Settings
  , setRateLimits
  , setDht
  ) where

import Control.Exception (Exception, bracket, finally, throwIO)
import Control.Monad (unless)
import Data.Text (Text)
import qualified Data.Text as T
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.C.Types (CInt)
import Foreign.ForeignPtr
  (ForeignPtr, finalizeForeignPtr, newForeignPtr, withForeignPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek, peekElemOff)
import System.Directory (createDirectoryIfMissing)

import qualified FMS.Modules.Torrent.FFI as FFI

-- | A live libtorrent session. Opaque: the underlying 'ForeignPtr' is
-- private so no raw pointer can escape. Do not use a client after
-- 'closeClient'; prefer 'withClient' for scoped usage.
newtype TorrentClient = TorrentClient (ForeignPtr FFI.LtSession)

-- | Session configuration (phase 1 subset; rate limits etc. are applied
-- with 'setRateLimits' \/ 'setDht' after creation).
data ClientConfig = ClientConfig
  { ccDownloadDir :: FilePath  -- ^ default save path (created if missing)
  , ccListenPort  :: Int       -- ^ BitTorrent listen port; <= 0 = 6881
  } deriving (Eq, Show)

-- | Defaults: save into the current directory, libtorrent default port.
defaultClientConfig :: ClientConfig
defaultClientConfig = ClientConfig
  { ccDownloadDir = "."
  , ccListenPort  = 0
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
-- directory is created if missing. The session is also protected by a
-- GC finalizer, but prefer 'withClient' or an explicit 'closeClient'.
newClient :: ClientConfig -> IO TorrentClient
newClient cfg = do
  createDirectoryIfMissing True (ccDownloadDir cfg)
  p <- withCString (ccDownloadDir cfg) $ \dir ->
    FFI.c_lt_session_create dir (fromIntegral (ccListenPort cfg))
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

-- | Peek the C wrapper's thread-local error message immediately (the
-- buffer is reused by the next failing call).
lastErrorText :: IO Text
lastErrorText = do
  p <- FFI.c_lt_last_error
  if p == nullPtr
    then pure (T.pack "unknown error")
    else T.pack <$> peekCString p