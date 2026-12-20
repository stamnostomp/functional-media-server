module FMS.Modules.Torrents
  ( torrentsModule
  , MonadTorrents (..)
  ) where

import FMS.Core.Module (Module (..))
import FMS.Modules.Torrents.Monad (MonadTorrents (..))
import FMS.Modules.Torrents.Routes (torrentsRoutes)

-- | The Torrents API module: FMS itself is the single owner of the
-- native libtorrent session (the dashboard UI never talks to a torrent
-- daemon directly; it calls these routes, and every call uses the
-- shared client from FMS.Modules.Requests.Monad.getTorrentClient).
-- Replaces the old Deluge HTTP layer (docs/libtorrent-integration.org,
-- phase 4). No module state of its own -- the session lives under
-- "torrent.client" in the typed state registry.
torrentsModule :: Module
torrentsModule = Module
  { moduleName   = "torrents"
  , moduleInit   = pure ()
  , moduleRoutes = torrentsRoutes
  }
