module FMS.Modules.Torrents.Routes
  ( torrentsRoutes
  ) where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), eitherDecode, encode, object, withObject, (.:?), (.!=), (.=))
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Types (ResponseHeaders, status201, status204)
import Network.Wai (Response, queryString, responseLBS, strictRequestBody)
import qualified Network.Wai as Wai

import FMS.Core.Module (Route, Segment (..), delete, get, jsonResponse, post)
import FMS.Core.Monad (AppError (..), AppM)
import FMS.Core.Query (queryParams)
import FMS.Modules.Auth.Monad (requireAdmin)
import FMS.Modules.Torrents.Monad (MonadTorrents (..))
import FMS.Modules.Torrents.Types (ConnectionStatus (..), Torrent (..))

jsonCT :: ResponseHeaders
jsonCT = [("Content-Type", "application/json")]

-- | The Torrents API: FMS is the single owner of the Deluge connection
-- (the dashboard calls these routes, never Deluge directly). Literal
-- routes are registered BEFORE the :id capture (first-match-wins).
-- GET routes are open to any authenticated user (open mode: anyone); all
-- mutations require an admin (403 otherwise).
torrentsRoutes :: [Route]
torrentsRoutes =
  [ get    [Lit "Torrents"] listTorrentsHandler
  , get    [Lit "Torrents", Lit "Status"] statusHandler
  , get    [Lit "Torrents", Capture "id"] getTorrentHandler
  , post   [Lit "Torrents"] addTorrentHandler
  , post   [Lit "Torrents", Capture "id", Lit "Pause"] (actionHandler pauseTorrent)
  , post   [Lit "Torrents", Capture "id", Lit "Resume"] (actionHandler resumeTorrent)
  , post   [Lit "Torrents", Capture "id", Lit "Reannounce"] (actionHandler reannounceTorrent)
  , post   [Lit "Torrents", Capture "id", Lit "Remove"] removeHandler
  , delete [Lit "Torrents", Capture "id"] deleteTorrentHandler
  ]

-- | Body of @POST /Torrents@: either a magnet or a .torrent download URL
-- (with an optional file name), PascalCase.
data AddTorrentRequest = AddTorrentRequest
  { atrMagnet      :: Maybe Text
  , atrDownloadUrl :: Maybe Text
  , atrName        :: Maybe Text
  }

instance FromJSON AddTorrentRequest where
  parseJSON = withObject "AddTorrentRequest" $ \o ->
    AddTorrentRequest
      <$> o .:? "Magnet"
      <*> o .:? "DownloadUrl"
      <*> o .:? "Name"

-- | Optional body of @POST /Torrents/:id/Remove@: @{"RemoveData": bool}@.
data RemoveTorrentRequest = RemoveTorrentRequest
  { rtrRemoveData :: Bool
  }

instance FromJSON RemoveTorrentRequest where
  parseJSON = withObject "RemoveTorrentRequest" $ \o ->
    RemoveTorrentRequest <$> o .:? "RemoveData" .!= False

-- Handlers ------------------------------------------------------------------

-- | @GET /Torrents@ -> @{"Torrents": [...], "TotalRecordCount": n,
-- "DownloaderError": string|null}@. Graceful like @GET /Requests@: when
-- the downloader is unreachable the list is empty and DownloaderError
-- carries the message, still 200.
listTorrentsHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
listTorrentsHandler _captures _req = do
  est <- listTorrents
  let ts = either (const []) id est
  pure (jsonResponse (object
    [ "Torrents" .= ts
    , "TotalRecordCount" .= length ts
    , "DownloaderError" .= either Just (const Nothing) est
    ]))

-- | @GET /Torrents/Status@ -> @{"Ok": bool, "Connected": bool,
-- "Error": string|null, "Version": string|null}@. Always 200.
statusHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
statusHandler _captures _req = do
  ecs <- connectionStatus
  pure (jsonResponse (either
    (\err -> ConnectionStatus False False (Just (T.pack err)) Nothing)
    id ecs))

-- | @GET /Torrents/:id@ -> 200 Torrent, 404 unknown id or downloader error.
getTorrentHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
getTorrentHandler captures _req = do
  tid <- captureId captures
  e <- getTorrent tid
  case e of
    Left err -> throwError (NotFound (T.pack err))
    Right Nothing -> throwError (NotFound ("no torrent with id " <> tid))
    Right (Just t) -> pure (jsonResponse t)

-- | @POST /Torrents@ with @{"Magnet": ...}@ or
-- @{"DownloadUrl": ..., "Name": ...}@ -> 201 @{"Id": hash}@; 400 invalid
-- body; 503 when the downloader call fails.
addTorrentHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
addTorrentHandler _captures req = do
  _ <- requireAdmin req
  body <- liftIO (strictRequestBody req)
  atr <- case eitherDecode body of
    Left err -> throwError (BadRequest ("invalid JSON body: " <> T.pack err))
    Right v  -> pure v
  case (atrMagnet atr, atrDownloadUrl atr) of
    (Nothing, Nothing) ->
      throwError (BadRequest "body must carry Magnet or DownloadUrl")
    (Just magnet, _) -> do
      e <- addMagnet magnet
      case e of
        Right h  -> pure (responseLBS status201 jsonCT (encode (object ["Id" .= h])))
        Left err -> throwError (ServiceUnavailable (T.pack err))
    (Nothing, Just url) -> do
      e <- addFromUrl url (atrName atr)
      case e of
        Right h  -> pure (responseLBS status201 jsonCT (encode (object ["Id" .= h])))
        Left err -> throwError (ServiceUnavailable (T.pack err))

-- | Shared shape of @POST /Torrents/:id/Pause|Resume|Reannounce@ (admin
-- only): 200 @{"Ok": true}@; a downloader failure is 404 when the id is
-- absent from the torrent list, else 503.
actionHandler :: (Text -> AppM (Either String ())) -> [(Text, Text)] -> Wai.Request -> AppM Response
actionHandler op captures req = do
  _ <- requireAdmin req
  tid <- captureId captures
  opOrError op tid (pure (jsonResponse (object ["Ok" .= True])))

-- | @POST /Torrents/:id/Remove@ (admin only) with optional body
-- @{"RemoveData": bool}@ (default false) -> 200 @{"Ok": true}@.
removeHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
removeHandler captures req = do
  _ <- requireAdmin req
  tid <- captureId captures
  body <- liftIO (strictRequestBody req)
  removeData <- if LBS.null body
    then pure False
    else case eitherDecode body of
      Left err -> throwError (BadRequest ("invalid JSON body: " <> T.pack err))
      Right (r :: RemoveTorrentRequest) -> pure (rtrRemoveData r)
  opOrError (\i -> removeTorrent i removeData) tid (pure (jsonResponse (object ["Ok" .= True])))

-- | @DELETE /Torrents/:id?removeData=true@ (admin only) -> 204.
deleteTorrentHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
deleteTorrentHandler captures req = do
  _ <- requireAdmin req
  tid <- captureId captures
  let removeData = lookup "removedata" (queryParams (queryString req)) == Just "true"
  e <- removeTorrent tid removeData
  case e of
    Right () -> pure (responseLBS status204 [] "")
    Left err -> torrentError tid err

-- Internals -----------------------------------------------------------------

-- | Run a single-id mutation and map the failure: 404 when the torrent is
-- absent from the live list, 503 otherwise (downloader wedged etc.).
opOrError :: (Text -> AppM (Either String ())) -> Text -> AppM Response -> AppM Response
opOrError op tid okResp = do
  e <- op tid
  case e of
    Right () -> okResp
    Left err -> torrentError tid err

torrentError :: Text -> String -> AppM Response
torrentError tid err = do
  ls <- listTorrents
  if any (\t -> torrentId t == tid) (either (const []) id ls)
    then throwError (ServiceUnavailable (T.pack err))
    else throwError (NotFound ("no torrent with id " <> tid))

captureId :: [(Text, Text)] -> AppM Text
captureId captures =
  case lookup "id" captures of
    Just i  -> pure i
    Nothing -> throwError (BadRequest "missing id capture")
