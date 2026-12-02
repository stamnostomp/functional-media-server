module FMS.Modules.Torrents
  ( torrentsModule
  , MonadTorrents (..)
  ) where

import FMS.Core.Module (Module (..))
import FMS.Modules.Torrents.Monad (MonadTorrents (..))
import FMS.Modules.Torrents.Routes (torrentsRoutes)

-- | The Torrents API module: FMS itself is the single owner of the Deluge
-- connection (the dashboard UI never talks to Deluge directly; it calls
-- these routes, and every call uses the effective request settings from
-- FMS.Modules.Requests.Monad). This fixes "fms and deluge can't see each
-- other": all Deluge traffic goes through FMS. No module state of its
-- own -- the effective settings live under "requests.settings".
torrentsModule :: Module
torrentsModule = Module
  { moduleName   = "torrents"
  , moduleInit   = pure ()
  , moduleRoutes = torrentsRoutes
  }
