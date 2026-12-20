module FMS.Modules.Torrents.Client
  ( torrentsStatusKeys
  , torrentInfoToTorrent
  , torrentStateText
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import qualified FMS.Modules.Torrent.Client as TC
import FMS.Modules.Torrents.Types (Torrent (..))

-- | The status fields the dashboard Torrents table reads. Kept for
-- reference and test compatibility; the native libtorrent client
-- (FMS.Modules.Torrent.Client) provides these directly via FFI — there
-- is no more Deluge JSON-RPC to construct.
torrentsStatusKeys :: [Text]
torrentsStatusKeys =
  [ "name", "state", "progress", "download_payload_rate", "upload_payload_rate"
  , "num_seeds", "num_peers", "total_seeds", "total_peers", "total_size", "total_downloaded", "eta"
  , "save_path", "ratio", "distributed_copies", "total_done" ]

-- | Deluge-compatible state name for the API. The dashboard and Elm
-- frontend display this string directly.
torrentStateText :: TC.TorrentState -> Text
torrentStateText TC.Queued             = "Queued"
torrentStateText TC.Checking           = "Checking"
torrentStateText TC.Downloading        = "Downloading"
torrentStateText TC.Finished           = "Finished"
torrentStateText TC.Seeding            = "Seeding"
torrentStateText TC.Allocating         = "Allocating"
torrentStateText TC.CheckingResumeData = "Checking"

-- | Convert a native libtorrent 'TC.TorrentInfo' to the API 'Torrent'
-- shape. Fields the native client does not track (swarm totals from
-- tracker scrapes, ratio, distributed copies) default to 0 — the
-- dashboard degrades gracefully.
torrentInfoToTorrent :: TC.TorrentInfo -> Torrent
torrentInfoToTorrent ti = Torrent
  { torrentId          = TC.tiInfoHash ti
  , torrentName        = TC.tiName ti
  , torrentState       = torrentStateText (TC.tiState ti)
  , torrentProgress    = TC.tiProgress ti
  , torrentDownloadRate = fromIntegral (TC.tiDownRate ti)
  , torrentUploadRate  = fromIntegral (TC.tiUpRate ti)
  , torrentSeeds       = TC.tiSeeds ti
  , torrentPeers       = TC.tiPeers ti
  , torrentTotalSeeds  = 0  -- not tracked by native client (was tracker scrape)
  , torrentTotalPeers  = 0  -- not tracked by native client (was tracker scrape)
  , torrentTotalSize   = TC.tiTotalSize ti
  , torrentDownloaded  = TC.tiTotalDone ti
  , torrentEta         = fromIntegral (TC.tiEta ti)
  , torrentRatio       = 0  -- not tracked by native client
  , torrentSavePath    = T.pack (TC.tiSavePath ti)
  , torrentCopies      = 0  -- not tracked by native client
  , torrentDone        = 0  -- not tracked by native client
  }
