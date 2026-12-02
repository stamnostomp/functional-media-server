module FMS.Modules.Torrents.Monad
  ( MonadTorrents (..)
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import FMS.Core.Monad (AppM)
import FMS.Modules.AnnounceTrackers (currentAnnounceTrackers)
import FMS.Modules.Requests.Monad (getRequestSettings)
import FMS.Modules.Requests.Types (rsDelugePassword, rsDelugeUrl, rsDownloadDir)
import FMS.Modules.Torrents.Client
  ( addFromUrlIO
  , addMagnetIO
  , connectionStatusIO
  , getTorrentIO
  , listTorrentsIO
  , pauseTorrentIO
  , reannounceTorrentIO
  , removeTorrentIO
  , resumeTorrentIO
  )
import FMS.Modules.Torrents.Types (ConnectionStatus (..), Torrent)

-- | Capability for the backend-owned Deluge connection: FMS is the single
-- owner of the Deluge client, always using the effective request settings
-- ('getRequestSettings') -- the dashboard never talks to Deluge directly.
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

instance MonadTorrents AppM where
  listTorrents = do
    s <- getRequestSettings
    liftIO (listTorrentsIO (rsDelugeUrl s) (rsDelugePassword s))

  connectionStatus = do
    s <- getRequestSettings
    liftIO $ do
      cs <- connectionStatusIO (rsDelugeUrl s) (rsDelugePassword s)
      -- Left carries the error when even auth.login failed; otherwise the
      -- status (Connected/Version) is reported in the Right.
      pure $ if csOk cs
        then Right cs
        else Left (T.unpack (fromMaybe "deluge unreachable" (csError cs)))

  getTorrent tid = do
    s <- getRequestSettings
    liftIO (getTorrentIO (rsDelugeUrl s) (rsDelugePassword s) tid)

  addMagnet magnet = do
    s <- getRequestSettings
    trackers <- currentAnnounceTrackers
    liftIO (addMagnetIO (rsDelugeUrl s) (rsDelugePassword s)
             (T.unpack (rsDownloadDir s)) trackers magnet)

  addFromUrl url mName = do
    s <- getRequestSettings
    trackers <- currentAnnounceTrackers
    liftIO (addFromUrlIO (rsDelugeUrl s) (rsDelugePassword s)
             (T.unpack (rsDownloadDir s)) trackers url mName)

  pauseTorrent tid = do
    s <- getRequestSettings
    liftIO (pauseTorrentIO (rsDelugeUrl s) (rsDelugePassword s) tid)

  resumeTorrent tid = do
    s <- getRequestSettings
    liftIO (resumeTorrentIO (rsDelugeUrl s) (rsDelugePassword s) tid)

  reannounceTorrent tid = do
    s <- getRequestSettings
    liftIO (reannounceTorrentIO (rsDelugeUrl s) (rsDelugePassword s) tid)

  removeTorrent tid removeData = do
    s <- getRequestSettings
    liftIO (removeTorrentIO (rsDelugeUrl s) (rsDelugePassword s) tid removeData)
