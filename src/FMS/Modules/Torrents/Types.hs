module FMS.Modules.Torrents.Types
  ( Torrent (..)
  , ConnectionStatus (..)
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:?), (.!=), (.=))
import Data.Text (Text)

-- | One torrent as reported by Deluge core.get_torrents_status, in the
-- PascalCase API shape the dashboard consumes. Missing Deluge fields
-- default to 0 / "" (see 'FMS.Modules.Torrents.Client.parseTorrents').
data Torrent = Torrent
  { torrentId          :: !Text    -- ^ info hash
  , torrentName        :: !Text
  , torrentState       :: !Text
  , torrentProgress    :: !Double  -- ^ 0-100
  , torrentDownloadRate :: !Double -- ^ bytes/s
  , torrentUploadRate  :: !Double  -- ^ bytes/s
  , torrentSeeds       :: !Int
  , torrentPeers       :: !Int
  , torrentTotalSeeds  :: !Int     -- ^ swarm total (tracker scrape)
  , torrentTotalPeers  :: !Int     -- ^ swarm total (tracker scrape)
  , torrentTotalSize   :: !Double  -- ^ bytes
  , torrentDownloaded  :: !Double  -- ^ bytes
  , torrentEta         :: !Double  -- ^ seconds
  , torrentRatio       :: !Double
  , torrentSavePath    :: !Text
  , torrentCopies      :: !Double  -- ^ distributed copies (0.0 for fake swarms)
  , torrentDone        :: !Double  -- ^ total done bytes in swarm (0.0 for fake swarms)
  } deriving (Eq, Show)

instance ToJSON Torrent where
  toJSON t = object
    [ "Id" .= torrentId t
    , "Name" .= torrentName t
    , "State" .= torrentState t
    , "Progress" .= torrentProgress t
    , "DownloadRate" .= torrentDownloadRate t
    , "UploadRate" .= torrentUploadRate t
    , "Seeds" .= torrentSeeds t
    , "Peers" .= torrentPeers t
    , "TotalSeeds" .= torrentTotalSeeds t
    , "TotalPeers" .= torrentTotalPeers t
    , "TotalSize" .= torrentTotalSize t
    , "Downloaded" .= torrentDownloaded t
    , "Eta" .= torrentEta t
    , "Ratio" .= torrentRatio t
    , "SavePath" .= torrentSavePath t
    , "DistributedCopies" .= torrentCopies t
    , "TotalDone" .= torrentDone t
    ]

instance FromJSON Torrent where
  parseJSON = withObject "Torrent" $ \o ->
    Torrent
      <$> o .:? "Id"     .!= ""
      <*> o .:? "Name"   .!= ""
      <*> o .:? "State"  .!= ""
      <*> o .:? "Progress"    .!= 0
      <*> o .:? "DownloadRate" .!= 0
      <*> o .:? "UploadRate"  .!= 0
      <*> o .:? "Seeds"       .!= 0
      <*> o .:? "Peers"       .!= 0
      <*> o .:? "TotalSeeds"  .!= 0
      <*> o .:? "TotalPeers"  .!= 0
      <*> o .:? "TotalSize"   .!= 0
      <*> o .:? "Downloaded"  .!= 0
      <*> o .:? "Eta"         .!= 0
      <*> o .:? "Ratio"       .!= 0
      <*> o .:? "SavePath"    .!= ""
      <*> o .:? "DistributedCopies" .!= 0
      <*> o .:? "TotalDone"   .!= 0

-- | Deluge connection health, as @GET /Torrents/Status@ reports it.
-- 'csError' / 'csVersion' are null when unknown.
data ConnectionStatus = ConnectionStatus
  { csOk        :: !Bool
  , csConnected :: !Bool
  , csError     :: !(Maybe Text)
  , csVersion   :: !(Maybe Text)
  } deriving (Eq, Show)

instance ToJSON ConnectionStatus where
  toJSON c = object
    [ "Ok" .= csOk c
    , "Connected" .= csConnected c
    , "Error" .= csError c
    , "Version" .= csVersion c
    ]

instance FromJSON ConnectionStatus where
  parseJSON = withObject "ConnectionStatus" $ \o ->
    ConnectionStatus
      <$> o .:? "Ok"        .!= False
      <*> o .:? "Connected" .!= False
      <*> o .:? "Error"
      <*> o .:? "Version"
