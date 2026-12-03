module FMS.Modules.Torrents.Client
  ( torrentsStatusKeys
  , torrentsStatusBody
  , parseTorrents
  , pauseTorrentBody
  , resumeTorrentBody
  , reannounceTorrentBody
  , removeTorrentBody
  , rpcVoidOk
  , libtorrentVersionBody
  , listTorrentsIO
  , connectionStatusIO
  , getTorrentIO
  , addMagnetIO
  , addFromUrlIO
  , pauseTorrentIO
  , resumeTorrentIO
  , reannounceTorrentIO
  , removeTorrentIO
  ) where

import Control.Exception (SomeException, try)
import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client
  ( Manager
  , managerResponseTimeout
  , responseBody
  , responseStatus
  , responseTimeoutMicro
  )
import Network.HTTP.Conduit (httpLbs, newManager, parseRequest_)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (statusCode)
import System.FilePath ((<.>))

import FMS.Modules.Requests.Push
  ( base64Encode
  , delugeAddFileBody
  , delugeAddMagnetBody
  , delugeConnectBody
  , delugeGetHostsBody
  , delugeLoginBody
  , delugeSetConfigBody
  , getFirstHostId
  , postJson
  , rpcResult
  , rpcResultOk
  )
import FMS.Modules.Torrents.Types (ConnectionStatus (..), Torrent (..))

-- | The pinned core.get_torrents_status keys (the exact set the dashboard
-- Torrents table reads).
torrentsStatusKeys :: [Text]
torrentsStatusKeys =
  [ "name", "state", "progress", "download_payload_rate", "upload_payload_rate"
  , "num_seeds", "num_peers", "total_seeds", "total_peers", "total_size", "total_downloaded", "eta"
  , "save_path", "ratio", "distributed_copies", "total_done" ]

-- | Pure: Deluge core.get_torrents_status body asking for exactly
-- 'torrentsStatusKeys' of every torrent.
torrentsStatusBody :: Int -> Value
torrentsStatusBody rid =
  object [ "method" .= ("core.get_torrents_status" :: Text)
         , "params" .= [ object []
                       , Aeson.toJSON torrentsStatusKeys ]
         , "id" .= rid ]

-- | Pure: parse a core.get_torrents_status result object (torrent id ->
-- status object) into 'Torrent's. Missing fields default to 0 / "".
parseTorrents :: Value -> [Torrent]
parseTorrents (Aeson.Object o) =
  [ torrentFrom (Key.toText k) to
  | (k, Aeson.Object to) <- KeyMap.toList o
  ]
parseTorrents _ = []

torrentFrom :: Text -> KeyMap.KeyMap Value -> Torrent
torrentFrom tid to = Torrent
  { torrentId           = tid
  , torrentName         = textField "name"
  , torrentState        = textField "state"
  , torrentProgress     = numField "progress"
  , torrentDownloadRate = numField "download_payload_rate"
  , torrentUploadRate   = numField "upload_payload_rate"
  , torrentSeeds        = intField "num_seeds"
  , torrentPeers        = intField "num_peers"
  , torrentTotalSeeds   = intField "total_seeds"
  , torrentTotalPeers   = intField "total_peers"
  , torrentTotalSize    = numField "total_size"
  , torrentDownloaded   = numField "total_downloaded"
  , torrentEta          = numField "eta"
  , torrentRatio        = numField "ratio"
  , torrentSavePath     = textField "save_path"
  , torrentCopies       = numField "distributed_copies"
  , torrentDone         = numField "total_done"
  }
  where
    textField k = case KeyMap.lookup (Key.fromText k) to of
      Just (Aeson.String t) -> t
      _ -> ""
    numField k = case KeyMap.lookup (Key.fromText k) to of
      Just (Aeson.Number n) -> realToFrac n
      _ -> 0
    intField k = case KeyMap.lookup (Key.fromText k) to of
      Just (Aeson.Number n) -> round n
      _ -> 0

-- | Pure: Deluge core.pause_torrent body.
pauseTorrentBody :: Text -> Int -> Value
pauseTorrentBody tid rid =
  object [ "method" .= ("core.pause_torrent" :: Text)
         , "params" .= [[tid]]
         , "id" .= rid ]

-- | Pure: Deluge core.resume_torrent body.
resumeTorrentBody :: Text -> Int -> Value
resumeTorrentBody tid rid =
  object [ "method" .= ("core.resume_torrent" :: Text)
         , "params" .= [[tid]]
         , "id" .= rid ]

-- | Pure: Deluge core.force_reannounce body.
reannounceTorrentBody :: Text -> Int -> Value
reannounceTorrentBody tid rid =
  object [ "method" .= ("core.force_reannounce" :: Text)
         , "params" .= [[tid]]
         , "id" .= rid ]

-- | Pure: Deluge core.remove_torrent body (removeData decides whether the
-- downloaded data is deleted too).
removeTorrentBody :: Text -> Bool -> Int -> Value
removeTorrentBody tid removeData rid =
  object [ "method" .= ("core.remove_torrent" :: Text)
         , "params" .= [Aeson.String tid, Aeson.toJSON removeData]
         , "id" .= rid ]

-- | Pure: Deluge core.get_libtorrent_version body (best-effort).
libtorrentVersionBody :: Int -> Value
libtorrentVersionBody rid =
  object [ "method" .= ("core.get_libtorrent_version" :: Text)
         , "params" .= ([] :: [Text])
         , "id" .= rid ]

-- Internals ---------------------------------------------------------------

-- | A fresh HTTP manager with the same 10s timeout the push path uses.
newMgr :: IO Manager
newMgr = newManager (tlsManagerSettings
  { managerResponseTimeout = responseTimeoutMicro 10000000 })

-- | Login (id 1), then best-effort web.get_hosts (2) + web.connect (3)
-- with the first host id, then best-effort core.set_config. Returns the
-- manager and the session cookie for the ops. Never throws: Either String.
openSession :: Text -> Text -> IO (Either String (Manager, Maybe Text))
openSession delugeUrl delugePassword = do
  eres <- try $ do
    manager <- newMgr
    eLogin <- postJson manager delugeUrl Nothing (delugeLoginBody delugePassword 1)
    case eLogin of
      Left err -> pure (Left err)
      Right (body, cookie) ->
        case rpcResult body of
          Just res | rpcResultOk (Just res) -> do
            -- best-effort connect: proceed even when web.connect fails
            eHosts <- postJson manager delugeUrl cookie (delugeGetHostsBody 2)
            case eHosts of
              Left _ -> pure ()
              Right (hbody, _) ->
                case getFirstHostId hbody of
                  Nothing -> pure ()
                  Just hid -> do
                    _ <- postJson manager delugeUrl cookie (delugeConnectBody (T.pack hid) 3)
                    pure ()
            -- best-effort: re-assert the client settings FMS needs (id 100
            -- keeps the real ops on ids 4..n)
            _ <- postJson manager delugeUrl cookie (delugeSetConfigBody 100)
            pure (Right (manager, cookie))
          _ -> pure (Left "deluge auth.login failed")
  case eres of
    Left (e :: SomeException) -> pure (Left ("http failed: " ++ show e))
    Right r                   -> pure r

-- | Run one JSON-RPC op with the given id inside an open session; the
-- result must be rpc-ok, else Left.
sessionOp :: Manager -> Text -> Maybe Text -> Value -> IO (Either String Value)
sessionOp manager delugeUrl cookie body = do
  er <- postJson manager delugeUrl cookie body
  case er of
    Left err -> pure (Left err)
    Right (rbody, _)
      | rpcResultOk (rpcResult rbody) -> pure (Right (fromMaybe Aeson.Null (rpcResult rbody)))
      | otherwise -> pure (Left "deluge rpc returned no result")

-- | Pure: a JSON-RPC response is OK for a VOID op when it carries a
-- "result" key — even @null@: deluge returns @null@ on success for
-- core.pause_torrent / core.resume_torrent / core.force_reannounce /
-- core.remove_torrent (rpcResultOk alone would reject those as
-- failures). A non-null "error" is always a failure.
rpcVoidOk :: LBS.ByteString -> Either String ()
rpcVoidOk b =
  case Aeson.decode b of
    Just (Aeson.Object o) ->
      let mErr = KeyMap.lookup (Key.fromText "error") o
          hasRes = case KeyMap.lookup (Key.fromText "result") o of
            Just _  -> True
            Nothing -> False
      in case mErr of
           Just (Aeson.String e) -> Left (T.unpack e)
           Just Aeson.Null       -> if hasRes then Right () else Left "deluge rpc returned no result"
           Just _                -> Left "deluge rpc error"
           Nothing               -> if hasRes then Right () else Left "deluge rpc returned no result"
    _ -> Left "deluge rpc returned no result"

-- | Like 'sessionOp' but for void ops whose success result is null.
sessionOpVoid :: Manager -> Text -> Maybe Text -> Value -> IO (Either String ())
sessionOpVoid manager delugeUrl cookie body = do
  er <- postJson manager delugeUrl cookie body
  case er of
    Left err -> pure (Left err)
    Right (rbody, _) -> pure (rpcVoidOk rbody)

-- | GET raw bytes with a 10s timeout (local copy of the push-path fetch;
-- only 'postJson'/'rpcResult'/'rpcResultOk' are newly exported there).
fetchBytesLocal :: Text -> IO (Either String BS.ByteString)
fetchBytesLocal url = do
  manager <- newMgr
  eres <- try (httpLbs (parseRequest_ (T.unpack url)) manager)
  case eres of
    Left (e :: SomeException) -> pure (Left ("fetch failed: " ++ show e))
    Right resp
      | statusCode (responseStatus resp) == 200 -> pure (Right (LBS.toStrict (responseBody resp)))
      | otherwise -> pure (Left ("fetch returned HTTP " ++ show (statusCode (responseStatus resp))))

-- Public IO API (all never throw: Either String) ----------------------------

-- | core.get_torrents_status -> all torrents.
listTorrentsIO :: Text -> Text -> IO (Either String [Torrent])
listTorrentsIO delugeUrl delugePassword = do
  esess <- openSession delugeUrl delugePassword
  case esess of
    Left err -> pure (Left err)
    Right (manager, cookie) -> do
      e <- sessionOp manager delugeUrl cookie (torrentsStatusBody 4)
      pure (parseTorrents <$> e)

-- | Connection health: login + best-effort connect, then web.connected is
-- not re-queried -- 'csConnected' reports whether the connect call
-- succeeded; the libtorrent version is fetched best-effort. Never throws;
-- 'csOk' is False when even auth.login failed.
connectionStatusIO :: Text -> Text -> IO ConnectionStatus
connectionStatusIO delugeUrl delugePassword = do
  eres <- try $ do
    manager <- newMgr
    eLogin <- postJson manager delugeUrl Nothing (delugeLoginBody delugePassword 1)
    case eLogin of
      Left err -> pure (ConnectionStatus False False (Just (T.pack err)) Nothing)
      Right (body, cookie) ->
        case rpcResult body of
          Just res | rpcResultOk (Just res) -> do
            connected <- do
              eHosts <- postJson manager delugeUrl cookie (delugeGetHostsBody 2)
              case eHosts of
                Left _ -> pure False
                Right (hbody, _) ->
                  case getFirstHostId hbody of
                    Nothing -> pure False
                    Just hid -> do
                      eConn <- postJson manager delugeUrl cookie (delugeConnectBody (T.pack hid) 3)
                      case eConn of
                        Left _ -> pure False
                        Right (cbody, _) -> pure (rpcResultOk (rpcResult cbody))
            version <- do
              eV <- postJson manager delugeUrl cookie (libtorrentVersionBody 4)
              pure $ case eV of
                Right (vbody, _) -> case rpcResult vbody of
                  Just (Aeson.String v) -> Just v
                  _ -> Nothing
                Left _ -> Nothing
            pure (ConnectionStatus True connected Nothing version)
          _ -> pure (ConnectionStatus False False (Just "deluge auth.login failed") Nothing)
  case eres of
    Left (e :: SomeException) -> pure (ConnectionStatus False False (Just (T.pack ("http failed: " ++ show e))) Nothing)
    Right cs                  -> pure cs

-- | One torrent by info hash, or Nothing when absent.
getTorrentIO :: Text -> Text -> Text -> IO (Either String (Maybe Torrent))
getTorrentIO delugeUrl delugePassword tid = do
  e <- listTorrentsIO delugeUrl delugePassword
  pure (fmap (listToMaybe . filter (\t -> torrentId t == tid)) e)

-- | Add a magnet; returns the info hash Deluge reports.
addMagnetIO :: Text -> Text -> FilePath -> [Text] -> Text -> IO (Either String Text)
addMagnetIO delugeUrl delugePassword downloadDir trackers magnet = do
  esess <- openSession delugeUrl delugePassword
  case esess of
    Left err -> pure (Left err)
    Right (manager, cookie) -> do
      e <- sessionOp manager delugeUrl cookie (delugeAddMagnetBody magnet downloadDir trackers 4)
      pure $ case e of
        Right (Aeson.String h) -> Right h
        Right _                 -> Left "deluge add_torrent_magnet returned no hash"
        Left err                -> Left err

-- | Download a .torrent over HTTP and add it as a file; returns the info
-- hash Deluge reports. 'mName' optionally names the stored .torrent.
addFromUrlIO :: Text -> Text -> FilePath -> [Text] -> Text -> Maybe Text -> IO (Either String Text)
addFromUrlIO delugeUrl delugePassword downloadDir trackers url mName = do
  ef <- fetchBytesLocal url
  case ef of
    Left err -> pure (Left err)
    Right bytes -> do
      let name = case mName of
            Just n | not (T.null n) -> T.pack (T.unpack n <.> "torrent")
            _ -> "download.torrent"
      esess <- openSession delugeUrl delugePassword
      case esess of
        Left err -> pure (Left err)
        Right (manager, cookie) -> do
          e <- sessionOp manager delugeUrl cookie (delugeAddFileBody name (base64Encode bytes) downloadDir trackers 4)
          pure $ case e of
            Right (Aeson.String h) -> Right h
            Right _                 -> Left "deluge add_torrent_file returned no hash"
            Left err                -> Left err

-- | Shared shape for the single-id mutations (void core.* ops: null
-- result on success, so go through 'sessionOpVoid').
simpleOpIO :: (Text -> Int -> Value) -> Text -> Text -> Text -> IO (Either String ())
simpleOpIO body delugeUrl delugePassword tid = do
  esess <- openSession delugeUrl delugePassword
  case esess of
    Left err -> pure (Left err)
    Right (manager, cookie) -> sessionOpVoid manager delugeUrl cookie (body tid 4)

pauseTorrentIO :: Text -> Text -> Text -> IO (Either String ())
pauseTorrentIO = simpleOpIO pauseTorrentBody

resumeTorrentIO :: Text -> Text -> Text -> IO (Either String ())
resumeTorrentIO = simpleOpIO resumeTorrentBody

reannounceTorrentIO :: Text -> Text -> Text -> IO (Either String ())
reannounceTorrentIO = simpleOpIO reannounceTorrentBody

removeTorrentIO :: Text -> Text -> Text -> Bool -> IO (Either String ())
removeTorrentIO delugeUrl delugePassword tid removeData = do
  esess <- openSession delugeUrl delugePassword
  case esess of
    Left err -> pure (Left err)
    Right (manager, cookie) -> sessionOpVoid manager delugeUrl cookie (removeTorrentBody tid removeData 4)
