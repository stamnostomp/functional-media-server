module FMS.Core.Http
  ( connectGraceMicros
  , withFetchTimeout
  , withDeadline
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, try)
import System.Timeout (timeout)

-- | Extra whole-fetch budget (microseconds) on top of a caller's
-- response timeout, covering DNS resolution + TCP/TLS connect — phases
-- that http-client's 'managerResponseTimeout' does NOT cover (it only
-- starts once the connection is established).
--
-- m114 (freeze incident 2026-12-24): when host DNS resolution stopped
-- answering, every outbound call hung for the full glibc resolver
-- timeout (~40s) instead of failing fast, because nothing bounded the
-- resolve/connect phase. Combined with the non-threaded RTS (one OS
-- thread, so a blocked safe FFI call froze the whole runtime) this took
-- the entire site down. The RTS is now built with -threaded, and the
-- TMDB/indexer/tracker fetches go through 'withFetchTimeout' so a slow
-- resolver costs the caller at most this grace plus its response timeout.
connectGraceMicros :: Int
connectGraceMicros = 10 * 1000000 -- 10s

-- | Run an IO action on a worker thread under a whole-operation deadline
-- of @responseMicros + connectGraceMicros@. See 'withDeadline'.
withFetchTimeout :: Int -> IO a -> IO (Maybe (Either SomeException a))
withFetchTimeout responseMicros = withDeadline (responseMicros + connectGraceMicros)

-- | Run an IO action on a worker thread under a whole-operation deadline
-- of @totalMicros@ microseconds.
--
-- Returns 'Nothing' when the deadline expires (the worker is abandoned —
-- it finishes whenever the underlying blocking call returns and its
-- result is simply dropped), 'Just (Left e)' when the action throws, and
-- 'Just (Right a)' on success.
--
-- Why a worker thread instead of applying 'System.Timeout.timeout'
-- directly to the action: glibc's @getaddrinfo@ runs under 'mask' in the
-- @network@ package, so an async exception cannot interrupt a blocked
-- DNS call — a direct timeout would only fire after the resolver gave up
-- on its own (~40s). Parking the action on a worker and waiting on an
-- MVar lets the caller proceed at the deadline regardless.
--
-- Abandoned workers are bounded in practice: each one lives at most as
-- long as the underlying blocking call (resolver/connect timeouts), and
-- GHC threads are cheap.
withDeadline :: Int -> IO a -> IO (Maybe (Either SomeException a))
withDeadline totalMicros action = do
  var <- newEmptyMVar
  _ <- forkIO $ try action >>= putMVar var
  timeout totalMicros (takeMVar var)
