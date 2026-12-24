module Main (main) where

-- m114 (freeze incident 2026-12-24): tests for FMS.Core.Http's
-- worker-thread deadline helper. Kept in a separate test suite
-- (test-timeout/) so it does not touch test/Spec.hs.

import Control.Concurrent (threadDelay)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import FMS.Core.Http (connectGraceMicros, withDeadline, withFetchTimeout)
import System.Exit (exitFailure)

check :: String -> Bool -> IO ()
check name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  if ok then pure () else exitFailure

main :: IO ()
main = do
  -- Success path: a fast action delivers Just (Right value).
  r1 <- withDeadline 1000000 (pure (42 :: Int))
  check "fast action succeeds" $
    case r1 of
      Just (Right v) -> v == (42 :: Int)
      _ -> False

  -- Exception path: a throwing action delivers Just (Left e).
  r2 <- withDeadline 1000000 (ioError (userError "boom") :: IO Int)
  check "exception captured as Left" $
    case r2 of
      Just (Left _) -> True
      _ -> False

  -- Timeout path: a slow action yields Nothing AND the caller returns
  -- promptly (well before the worker would have finished on its own) —
  -- this is the property that caps DNS-outage hangs.
  t0 <- getCurrentTime
  r3 <- withDeadline 300000 (threadDelay 5000000 >> pure (7 :: Int))
  t1 <- getCurrentTime
  let elapsed = realToFrac (diffUTCTime t1 t0) :: Double
  check "slow action times out to Nothing" $
    case r3 of
      Nothing -> True
      _ -> False
  check "caller returns promptly (elapsed < 2s, worker would take 5s)" (elapsed < 2.0)

  -- withFetchTimeout adds the connect grace to the response budget:
  -- a 0.2s response budget plus the 10s grace must NOT time out a 1s action.
  r4 <- withFetchTimeout 200000 (threadDelay 1000000 >> pure (9 :: Int))
  check "fetch timeout includes connect grace" $
    case r4 of
      Just (Right v) -> v == (9 :: Int)
      _ -> False

  check "connect grace is 10s" (connectGraceMicros == 10000000)
