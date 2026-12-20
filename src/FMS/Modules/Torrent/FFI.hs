{-# LANGUAGE ForeignFunctionInterface #-}

-- | Low-level FFI bindings to the thin C wrapper around
-- libtorrent-rasterbar (@cbits\/lt_wrapper.cpp@, ABI declared in
-- @cbits\/lt_wrapper.h@). See @docs\/libtorrent-integration.org@,
-- phases 1-2.
--
-- This module is internal plumbing: raw 'Ptr' handles must never escape
-- "FMS.Modules.Torrent.Client", which owns them via 'ForeignPtr'
-- finalizers and exposes a safe API. Feature modules should import the
-- Client, not this module.
--
-- The 'LtStatus' and 'LtSessionStats' 'Storable' instances mirror
-- @lt_status_t@ \/ @lt_session_stats_t@ from @cbits\/lt_wrapper.h@; the
-- C++ side pins the same layouts with @static_assert@s, so any drift
-- fails the build rather than corrupting memory.
module FMS.Modules.Torrent.FFI
  ( -- * Opaque session handle
    LtSession
    -- * Torrent status snapshot (read-only, filled by the C wrapper)
  , LtStatus (..)
    -- * Session stats snapshot (read-only, filled by the C wrapper)
  , LtSessionStats (..)
    -- * Session lifecycle
  , c_lt_session_create
  , c_lt_session_destroy
  , c_lt_session_destroy_finalizer
    -- * Torrent operations
  , c_lt_add_magnet
  , c_lt_add_torrent_file
  , c_lt_torrent_count
  , c_lt_get_torrents
  , c_lt_free_torrents
  , c_lt_get_torrent
  , c_lt_pause_torrent
  , c_lt_resume_torrent
  , c_lt_remove_torrent
  , c_lt_force_reannounce
  , c_lt_torrent_set_trackers
  , c_lt_torrent_move_storage
    -- * Settings
  , c_lt_set_rate_limits
  , c_lt_set_dht
  , c_lt_set_upload_limit
  , c_lt_set_download_limit
  , c_lt_set_listen_port
    -- * Session stats
  , c_lt_get_session_stats
    -- * Errors and memory
  , c_lt_last_error
  , c_lt_free_string
  ) where

import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CDouble(..), CInt(..))
import Foreign.Ptr (FunPtr, Ptr, castPtr, plusPtr)
import Foreign.Storable (Storable (..))

-- | Opaque handle to a @lt_session_t@ (one libtorrent session). Only
-- "FMS.Modules.Torrent.Client" constructs values of this type, and it
-- keeps them inside a 'ForeignPtr' with 'c_lt_session_destroy_finalizer'.
data LtSession

-- | Read-only snapshot of one torrent, filled by @lt_get_torrents@ \/
-- @lt_get_torrent@. Field semantics follow libtorrent's @torrent_status@:
-- progress is 0..1, rates are payload bytes\/sec, sizes are bytes, state
-- is libtorrent's @state_t@ (1..7, see 'FMS.Modules.Torrent.Client.toState'
-- mapping), eta is seconds or -1 when unknown.
data LtStatus = LtStatus
  { lsInfoHash  :: String  -- ^ hex SHA-1 info hash (40 chars)
  , lsName      :: String  -- ^ torrent name (empty until metadata arrives)
  , lsSavePath  :: String  -- ^ download directory
  , lsProgress  :: Double  -- ^ 0.0 .. 1.0
  , lsTotalDone :: Double  -- ^ bytes downloaded
  , lsTotalSize :: Double  -- ^ bytes wanted
  , lsState     :: Int     -- ^ libtorrent state_t: 1=checking 2=metadata
                           --   3=downloading 4=finished 5=seeding
                           --   6=allocating 7=checking resume data
  , lsDownRate  :: Int     -- ^ payload bytes\/sec
  , lsUpRate    :: Int     -- ^ payload bytes\/sec
  , lsSeeds     :: Int
  , lsPeers     :: Int
  , lsEta       :: Int     -- ^ seconds, -1 = unknown
  } deriving (Eq, Show)

-- | Layout contract with @lt_status_t@ (see static_asserts in
-- @cbits\/lt_wrapper.cpp@):
--
-- > offset    0  char info_hash[48]
-- > offset   48  char name[512]
-- > offset  560  char save_path[1024]
-- > offset 1584  double progress
-- > offset 1592  double total_done
-- > offset 1600  double total_size
-- > offset 1608  int state
-- > offset 1612  int download_rate
-- > offset 1616  int upload_rate
-- > offset 1620  int num_seeds
-- > offset 1624  int num_peers
-- > offset 1628  int eta
-- > size   1632  alignment 8
instance Storable LtStatus where
  sizeOf _ = 1632
  alignment _ = 8
  peek p = do
    infoHash <- peekCString (castPtr p)
    name     <- peekCString (castPtr (plusPtr p 48))
    savePath <- peekCString (castPtr (plusPtr p 560))
    pr  <- peekByteOff p 1584
    td  <- peekByteOff p 1592
    ts  <- peekByteOff p 1600
    st  <- peekByteOff p 1608
    dr  <- peekByteOff p 1612
    ur  <- peekByteOff p 1616
    ns  <- peekByteOff p 1620
    np  <- peekByteOff p 1624
    eta <- peekByteOff p 1628
    pure LtStatus
      { lsInfoHash  = infoHash
      , lsName      = name
      , lsSavePath  = savePath
      , lsProgress  = realToFrac (pr :: CDouble)
      , lsTotalDone = realToFrac (td :: CDouble)
      , lsTotalSize = realToFrac (ts :: CDouble)
      , lsState     = fromIntegral (st :: CInt)
      , lsDownRate  = fromIntegral (dr :: CInt)
      , lsUpRate    = fromIntegral (ur :: CInt)
      , lsSeeds     = fromIntegral (ns :: CInt)
      , lsPeers     = fromIntegral (np :: CInt)
      , lsEta       = fromIntegral (eta :: CInt)
      }
  -- The wrapper only ever writes this struct on the C side; Haskell
  -- never allocates one for writing. Keep the instance total-ish but
  -- refuse to silently produce a malformed struct.
  poke _ _ = error "FMS.Modules.Torrent.FFI.poke: LtStatus is read-only (filled by lt_wrapper.cpp)"

-- | Read-only session-wide statistics snapshot, filled by
-- @lt_get_session_stats@ (phase 2). Totals are payload bytes since
-- session start; rates are sums of per-torrent payload rates
-- (bytes\/sec); DHT counters are 0 when DHT is disabled.
data LtSessionStats = LtSessionStats
  { lssTotalDownload :: Double  -- ^ payload bytes received
  , lssTotalUpload   :: Double  -- ^ payload bytes sent
  , lssDownRate      :: Int     -- ^ payload bytes\/sec, all torrents
  , lssUpRate        :: Int     -- ^ payload bytes\/sec, all torrents
  , lssNumPeers      :: Int     -- ^ connected peers, session-wide
  , lssNumTorrents   :: Int     -- ^ torrents in the session
  , lssDhtNodes      :: Int     -- ^ DHT routing table nodes
  , lssDhtTorrents   :: Int     -- ^ torrents tracked in the DHT
  } deriving (Eq, Show)

-- | Layout contract with @lt_session_stats_t@ (see static_asserts in
-- @cbits\/lt_wrapper.cpp@):
--
-- > offset  0  double total_download
-- > offset  8  double total_upload
-- > offset 16  int download_rate
-- > offset 20  int upload_rate
-- > offset 24  int num_peers
-- > offset 28  int num_torrents
-- > offset 32  int dht_nodes
-- > offset 36  int dht_torrents
-- > size   40  alignment 8
instance Storable LtSessionStats where
  sizeOf _ = 40
  alignment _ = 8
  peek p = do
    td <- peekByteOff p 0
    tu <- peekByteOff p 8
    dr <- peekByteOff p 16
    ur <- peekByteOff p 20
    np <- peekByteOff p 24
    nt <- peekByteOff p 28
    dn <- peekByteOff p 32
    dt <- peekByteOff p 36
    pure LtSessionStats
      { lssTotalDownload = realToFrac (td :: CDouble)
      , lssTotalUpload   = realToFrac (tu :: CDouble)
      , lssDownRate      = fromIntegral (dr :: CInt)
      , lssUpRate        = fromIntegral (ur :: CInt)
      , lssNumPeers      = fromIntegral (np :: CInt)
      , lssNumTorrents   = fromIntegral (nt :: CInt)
      , lssDhtNodes      = fromIntegral (dn :: CInt)
      , lssDhtTorrents   = fromIntegral (dt :: CInt)
      }
  -- Read-only, like LtStatus: only the C wrapper writes this struct.
  poke _ _ = error "FMS.Modules.Torrent.FFI.poke: LtSessionStats is read-only (filled by lt_wrapper.cpp)"

-- Session lifecycle ---------------------------------------------------------

-- | Create a session. @download_dir@ is the default save path;
-- @listen_port@ <= 0 falls back to 6881. Returns 'nullPtr' on failure
-- (see 'c_lt_last_error').
foreign import ccall safe "lt_wrapper.h lt_session_create"
  c_lt_session_create :: CString -> CInt -> IO (Ptr LtSession)

-- | Destroy a session (blocks until libtorrent's threads stop). Prefer
-- the finalizer below; this is exported for completeness.
foreign import ccall safe "lt_wrapper.h lt_session_destroy"
  c_lt_session_destroy :: Ptr LtSession -> IO ()

-- | Function-pointer form of 'c_lt_session_destroy' for 'newForeignPtr'.
-- @safe@ because session teardown joins threads and can block.
foreign import ccall safe "lt_wrapper.h &lt_session_destroy"
  c_lt_session_destroy_finalizer :: FunPtr (Ptr LtSession -> IO ())

-- Torrent operations --------------------------------------------------------

-- | Add a magnet URI; third argument is an optional save path
-- ('nullPtr' = session default). Returns a malloc'd hex info-hash
-- string (free with 'c_lt_free_string'), or 'nullPtr' on failure.
foreign import ccall safe "lt_wrapper.h lt_add_magnet"
  c_lt_add_magnet :: Ptr LtSession -> CString -> CString -> IO CString

-- | Add a .torrent file from disk; third argument is an optional save
-- path ('nullPtr' = session default). Returns a malloc'd hex info-hash
-- string (free with 'c_lt_free_string'), or 'nullPtr' on failure.
foreign import ccall safe "lt_wrapper.h lt_add_torrent_file"
  c_lt_add_torrent_file :: Ptr LtSession -> CString -> CString -> IO CString

-- | Number of torrents in the session.
foreign import ccall safe "lt_wrapper.h lt_torrent_count"
  c_lt_torrent_count :: Ptr LtSession -> IO CInt

-- | Snapshot all torrents. Writes the count to the second argument and
-- returns a malloc'd array of that many 'LtStatus' entries (always
-- non-NULL on success, even for 0 torrents; free with
-- 'c_lt_free_torrents'). Returns 'nullPtr' on failure.
foreign import ccall safe "lt_wrapper.h lt_get_torrents"
  c_lt_get_torrents :: Ptr LtSession -> Ptr CInt -> IO (Ptr LtStatus)

-- | Free an array returned by 'c_lt_get_torrents'.
foreign import ccall unsafe "lt_wrapper.h lt_free_torrents"
  c_lt_free_torrents :: Ptr LtStatus -> IO ()

-- | Snapshot one torrent by hex info hash into the out-pointer.
-- Returns 0 = ok, 1 = not found, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_get_torrent"
  c_lt_get_torrent :: Ptr LtSession -> CString -> Ptr LtStatus -> IO CInt

-- | Pause a torrent (also clears auto-managed so it stays paused).
-- Returns 0 = ok, 1 = not found, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_pause_torrent"
  c_lt_pause_torrent :: Ptr LtSession -> CString -> IO CInt

-- | Resume a paused torrent. Returns 0 = ok, 1 = not found, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_resume_torrent"
  c_lt_resume_torrent :: Ptr LtSession -> CString -> IO CInt

-- | Remove a torrent; nonzero third argument deletes the data too.
-- Returns 0 = ok, 1 = not found, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_remove_torrent"
  c_lt_remove_torrent :: Ptr LtSession -> CString -> CInt -> IO CInt

-- | Force an immediate tracker reannounce.
-- Returns 0 = ok, 1 = not found, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_force_reannounce"
  c_lt_force_reannounce :: Ptr LtSession -> CString -> IO CInt

-- | Add announce trackers to a torrent: an array of @count@ C strings
-- (existing trackers are kept, duplicates ignored).
-- Returns 0 = ok, 1 = not found, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_torrent_set_trackers"
  c_lt_torrent_set_trackers :: Ptr LtSession -> CString -> Ptr CString -> CInt -> IO CInt

-- | Move a torrent's storage to a new directory (asynchronous move,
-- destination files replaced). Returns 0 = ok, 1 = not found, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_torrent_move_storage"
  c_lt_torrent_move_storage :: Ptr LtSession -> CString -> CString -> IO CInt

-- Settings ------------------------------------------------------------------

-- | Set session rate limits in bytes\/sec; <= 0 means unlimited.
-- Returns 0 = ok, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_set_rate_limits"
  c_lt_set_rate_limits :: Ptr LtSession -> CInt -> CInt -> IO CInt

-- | Enable\/disable DHT. Returns 0 = ok, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_set_dht"
  c_lt_set_dht :: Ptr LtSession -> CInt -> IO CInt

-- | Set the session upload limit in bytes\/sec; <= 0 means unlimited.
-- Returns 0 = ok, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_set_upload_limit"
  c_lt_set_upload_limit :: Ptr LtSession -> CInt -> IO CInt

-- | Set the session download limit in bytes\/sec; <= 0 means unlimited.
-- Returns 0 = ok, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_set_download_limit"
  c_lt_set_download_limit :: Ptr LtSession -> CInt -> IO CInt

-- | Rebind the listen port (1..65535; VPN forwarded-port changes).
-- Returns 0 = ok, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_set_listen_port"
  c_lt_set_listen_port :: Ptr LtSession -> CInt -> IO CInt

-- Session stats -------------------------------------------------------------

-- | Fill the out-pointer with session-wide statistics. Blocks briefly
-- (up to ~2s) waiting for libtorrent's stats alert.
-- Returns 0 = ok, -1 = error.
foreign import ccall safe "lt_wrapper.h lt_get_session_stats"
  c_lt_get_session_stats :: Ptr LtSession -> Ptr LtSessionStats -> IO CInt

-- Errors and memory ---------------------------------------------------------

-- | Thread-local description of the last failure (empty if none). The
-- pointer stays valid until the next failing call on this thread; do
-- not free it. Peek it immediately.
foreign import ccall unsafe "lt_wrapper.h lt_last_error"
  c_lt_last_error :: IO CString

-- | Free a malloc'd string returned by this library.
foreign import ccall unsafe "lt_wrapper.h lt_free_string"
  c_lt_free_string :: CString -> IO ()