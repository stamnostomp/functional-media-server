module FMS.Modules.Torrents.Monad
  ( MonadTorrents (..)
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString as BS
import System.FilePath ((</>))

import FMS.Core.Monad (AppM)
import FMS.Modules.AnnounceTrackers (currentAnnounceTrackers)
import FMS.Modules.Indexers.Routes (fetchUrlBytes)
import FMS.Modules.Requests.Monad (getRequestSettings, getTorrentClient)
import FMS.Modules.Requests.Types (rsDownloadDir)
import qualified FMS.Modules.Torrent.Client as TC
import FMS.Modules.Torrents.Client (torrentInfoToTorrent)
import FMS.Modules.Torrents.Types (ConnectionStatus (..), Torrent)

-- | Capability for the backend-owned native libtorrent client: FMS is
-- the single owner of the torrent session, always using the shared
-- client from 'getTorrentClient' (Requests.Monad) -- the dashboard never
-- talks to a torrent daemon directly. Replaces the old Deluge HTTP
-- layer (docs/libtorrent-integration.org, phase 4).
class Monad m => MonadTorrents m where
  listTorrents       :: m (Either String [Torrent])
  connectionStatus   :: m (Either String ConnectionStatus)
  getTorrent         :: Text -> m (Either String (Maybe Torrent))
  addMagnet          :: Text -> m (Either String Text)                 -- ^ magnet -> info hash
  addFromUrl         :: Text -> Maybe Text -> m (Either String Text)   -- ^ .torrent url, optional name -> info hash
  pauseTorrent       :: Text -> m (Either String ())
  resumeTorrent      :: Text -> m (Either String ())
  reannounceTorrent  :: Text -> m (Either String ())
  removeTorrent      :: Text -> Bool -> m (Either String ())           -- ^ id, removeData

-- | Show a 'TC.TorrentError' as a String for the 'Either String' API.
showTorrentError :: TC.TorrentError -> String
showTorrentError (TC.SessionError t) = T.unpack t
showTorrentError (TC.AddFailed t)    = T.unpack t
showTorrentError (TC.NotFound t)     = "no torrent with hash " <> T.unpack t
showTorrentError (TC.FFIError t)     = T.unpack t

instance MonadTorrents AppM where
  listTorrents = do
    ec <- getTorrentClient
    case ec of
      Left err -> pure (Left (T.unpack err))
      Right c -> do
        e <- liftIO (TC.listTorrents c)
        pure (either (Left . showTorrentError) (Right . map torrentInfoToTorrent) e)

  connectionStatus = do
    ec <- getTorrentClient
    case ec of
      Left err -> pure (Left (T.unpack err))
      Right c -> do
        e <- liftIO (TC.getSessionStats c)
        case e of
          Left terr -> pure (Left (showTorrentError terr))
          Right _stats ->
            -- Session is alive and responding. Version is pinned at
            -- build time (libtorrent-rasterbar 2.0.15, see flake.nix).
            pure (Right (ConnectionStatus True True Nothing (Just "2.0.15")))

  getTorrent tid = do
    ec <- getTorrentClient
    case ec of
      Left err -> pure (Left (T.unpack err))
      Right c -> do
        e <- liftIO (TC.getTorrent c tid)
        pure (either (Left . showTorrentError) (Right . Just . torrentInfoToTorrent) e)

  addMagnet magnet = do
    ec <- getTorrentClient
    case ec of
      Left err -> pure (Left (T.unpack err))
      Right c -> do
        trackers <- currentAnnounceTrackers
        e <- liftIO (TC.addMagnet c magnet)
        case e of
          Left terr -> pure (Left (showTorrentError terr))
          Right hash -> do
            -- Attach the public announce tracker list after adding.
            _ <- liftIO (TC.addTrackers c hash trackers)
            pure (Right hash)

  addFromUrl url mName = do
    ec <- getTorrentClient
    case ec of
      Left err -> pure (Left (T.unpack err))
      Right c -> do
        s <- getRequestSettings
        trackers <- currentAnnounceTrackers
        -- Fetch the .torrent bytes over HTTP, write to a temp file in
        -- the download dir, then add via the native client's
        -- addTorrentFile (which takes a file path, not a URL).
        ebytes <- liftIO (fetchUrlBytes [] 30000000 (T.unpack url))
        case ebytes of
          Left err -> pure (Left err)
          Right bytes -> do
            let name = fromMaybe "download.torrent" mName
                tmpPath = T.unpack (rsDownloadDir s) </> T.unpack name
            liftIO (BS.writeFile tmpPath bytes)
            e <- liftIO (TC.addTorrentFile c tmpPath)
            case e of
              Left terr -> pure (Left (showTorrentError terr))
              Right hash -> do
                _ <- liftIO (TC.addTrackers c hash trackers)
                pure (Right hash)

  pauseTorrent tid = do
    ec <- getTorrentClient
    case ec of
      Left err -> pure (Left (T.unpack err))
      Right c -> liftIO (either (Left . showTorrentError) Right <$> TC.pauseTorrent c tid)

  resumeTorrent tid = do
    ec <- getTorrentClient
    case ec of
      Left err -> pure (Left (T.unpack err))
      Right c -> liftIO (either (Left . showTorrentError) Right <$> TC.resumeTorrent c tid)

  reannounceTorrent tid = do
    ec <- getTorrentClient
    case ec of
      Left err -> pure (Left (T.unpack err))
      Right c -> liftIO (either (Left . showTorrentError) Right <$> TC.forceReannounce c tid)

  removeTorrent tid removeData = do
    ec <- getTorrentClient
    case ec of
      Left err -> pure (Left (T.unpack err))
      Right c -> liftIO (either (Left . showTorrentError) Right <$> TC.removeTorrent c tid removeData)
