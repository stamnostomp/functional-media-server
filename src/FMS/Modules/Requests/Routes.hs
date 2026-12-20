module FMS.Modules.Requests.Routes
  ( requestsRoutes
  , CreateRequest (..)
  , markImported
  , fetchTorrentStatuses
  , attachLiveProgress
  ) where

import Control.Applicative ((<|>))
import Control.Exception (SomeException, try)
import Data.List (isPrefixOf)
import Control.Monad (when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask, asks)
import Data.Aeson (FromJSON (..), eitherDecode, encode, object, withObject, (.:), (.:?), (.!=), (.=))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.HashMap.Strict as HM
import System.FilePath ((</>), replaceExtension, takeBaseName, takeDirectory)
import Data.Time.Clock (getCurrentTime)
import Network.HTTP.Types (ResponseHeaders, status201, status204)
import Network.Wai (Response, queryString, responseLBS, strictRequestBody)
import qualified Network.Wai as Wai


import FMS.Core.Module (Route, Segment (..), delete, get, jsonResponse, post)
import FMS.Core.Monad (AppError (..), AppM, MonadLog (..), envConfig, runApp)
import FMS.Modules.Indexers.Routes (fetchUrlBytes, resolveReleaseBytes)
import FMS.Core.Query (queryParams)
import FMS.Core.Types.Config (Config (..))
import FMS.Core.Types.MediaItem (MediaItem (..))
import FMS.Core.Types.User (User (..))
import FMS.Modules.Auth.Monad (currentUserFromReq, requireAdmin)
import FMS.Modules.Library.Monad (MonadLibrary (..))
import FMS.Modules.Library.Scan (scanDirectory)
import FMS.Modules.Metadata.Api.Tmdb (tmdbMovieByIdAt, tmdbMovieDetailsAt, tmdbSeasonAt, tmdbTvDetailsAt, tmdbTvDetailsKwAt, tmdbSearchMovieAt, tmdbSearchTvAt, TmdbEpisode (..), TmdbTvDetails(..))
import FMS.Modules.Metadata.Monad (MonadMetadata (..), fetchAndStoreTmdbImages, getMetadataSettings, tmdbResultToMetadata)
import FMS.Modules.Metadata.Types (MediaMetadata (..), MetadataSettings (..), msTmdbApiKey)
import FMS.Modules.Metadata.Nfo (episodeNfoXml, movieNfoXml, tvShowNfoXml)
import FMS.Modules.Metadata.Api.Types (TmdbResult (..), cleanTitleForProvider, pickTmdbResult, releaseYear)
import FMS.Modules.Requests.Monad (MonadRequests (..), getRequestSettings, getTorrentClient, newRequestId, updateRequestSettings)
import FMS.Modules.AnnounceTrackers (currentAnnounceTrackers)
import FMS.Modules.Requests.Push (autoApproveSize, importComplete, matchTorrentName, matchesDownloadAny, matchesRequestDownload, matchesTorrentTitle, parseProxiedPath, pushRequest, torrentStatuses, torrentStatusesRich)
import FMS.Modules.Requests.Types (Request (..), RequestSettings (..), RequestStatus (..), SettingsPatch (..), duplicateOf, effectiveAutoApproveGb, mergeSettings, settingsPublicJson)

jsonCT :: ResponseHeaders
jsonCT = [("Content-Type", "application/json")]

-- | The media-request queue API (m20a CRUD core; Radarr/Sonarr-style).
-- All routes go through the normal auth gate (any authenticated user in
-- strict mode); Approve/Reject are admin-only; reads are per-user unless
-- admin. Literal routes first, captures after (first-match-wins).
requestsRoutes :: [Route]
requestsRoutes =
  [ get    [Lit "Requests"] listRequestsHandler
  , post   [Lit "Requests"] createRequestHandler
    -- m27: settings routes are literals, registered BEFORE the id capture
    -- (first-match-wins, so /Requests/Settings is not swallowed by :id)
  , get    [Lit "Requests", Lit "Settings"] getSettingsHandler
  , post   [Lit "Requests", Lit "Settings"] postSettingsHandler
  , post   [Lit "Requests", Lit "Settings", Lit "Test"] testSettingsHandler
  , get    [Lit "Requests", Capture "id"] getRequestHandler
  , post   [Lit "Requests", Capture "id", Lit "Approve"] (transitionHandler Approved)
  , post   [Lit "Requests", Capture "id", Lit "Reject"] (transitionHandler Rejected)
  , delete [Lit "Requests", Capture "id"] deleteRequestHandler
  ]

-- | Body of @POST /Requests@ (PascalCase, Jellyfin-ish).
data CreateRequest = CreateRequest
  { crTitle    :: Text
  , crYear     :: Maybe Int
  , crTmdbId   :: Maybe Int      -- ^ m68: TMDB id from the Discover card
  , crSeason   :: Maybe Int      -- ^ m76: season of a tv request (episode or season pack)
  , crEpisode  :: Maybe Int      -- ^ m76: episode number when the request is a single episode
  , crType     :: Text
  , crQuery    :: Maybe Text
  , crSizeBytes :: Maybe Integer
  , crIndexer  :: Maybe Text
  , crRelease  :: Maybe Text
  , crSourceUrl :: Maybe Text
  , crTrackerId :: Maybe Text
  , crDownloadUrl :: Maybe Text
  , crMagnet   :: Maybe Text
  , crSeeders  :: Maybe Int      -- ^ seeders of the chosen release at request time; 0 is rejected (m99: a 0-seeder release can never download on this NAT)
  }

instance FromJSON CreateRequest where
  parseJSON = withObject "CreateRequest" $ \o ->
    CreateRequest
      <$> o .:  "Title"
      <*> o .:? "Year"
      <*> o .:? "TmdbId"
      <*> o .:? "Season"      -- m76
      <*> o .:? "Episode"     -- m76
      <*> o .:? "Type" .!= "movie"
      <*> o .:? "Query"
      <*> o .:? "SizeBytes"
      <*> o .:? "Indexer"
      <*> o .:? "Release"
      <*> o .:? "SourceUrl"
      <*> o .:? "TrackerId"
      <*> o .:? "DownloadUrl"
      <*> o .:? "Magnet"
      <*> o .:? "Seeders"

-- Handlers ------------------------------------------------------------------

-- | m80: the downloaded file is named after the live torrent, which
-- can differ from the request title/release (magnet pushes) -- also match
-- files against the matched torrent's name.
m80TorrentFileMatch
  :: [(Text, Text, Double, Double)]  -- ^ live torrent statuses
  -> Text -> Maybe Text -> [FilePath] -> Bool
m80TorrentFileMatch sts t rel fs =
  case matchTorrentName t rel sts of
    Nothing -> False
    Just tn -> matchesDownloadAny [tn] fs

-- | m20b: mark Downloading requests as Imported when a media file whose
-- (extension-stripped) name normalizes to the request title appears in
-- the download dir. Persists the status change. m30: the download dir is
-- walked RECURSIVELY (the torrent client saves into
-- <downloads>/<Torrent.Name>/...); 'scanDirectory' also filters isMediaFile
-- and returns [] for a missing dir.
markImported :: Bool -> [(Text, Text, Double, Double)] -> [Request] -> AppM ()
markImported statusQueryOk statuses reqs = do
  s <- getRequestSettings   -- m27: effective (saved) download dir
  let dir = T.unpack (rsDownloadDir s)
  efiles <- liftIO (try (scanDirectory False dir) :: IO (Either SomeException [FilePath]))
  let files = either (const []) id efiles
      toImport = [ r | r <- reqs, reqStatus r == Downloading
                     , matchesRequestDownload (reqTitle r) (reqSourceRelease r) files
                         || m80TorrentFileMatch statuses (reqTitle r) (reqSourceRelease r) files
                     , importComplete statusQueryOk statuses (reqTitle r) (reqSourceRelease r) ]  -- m38/m111: only when the torrent is complete (fail-closed when the client is unavailable)
  mapM_ markOne toImport
  -- A request import writes media / NFO sidecars into the download dir; scan
  -- once afterwards so the library sees them without waiting for the next
  -- filesystem-watch or manual rescan. No scan when nothing was imported.
  when (not (null toImport)) rescanLibrary
  where
    markOne r = do
      _ <- setRequestStatus (reqId r) Imported Nothing
      applyRequestTmdb statuses r   -- m68: resolve metadata from the request's TMDB id when present (m80: statuses for torrent-name file match)
      pure ()

-- | m68/m76: when a request carries a TMDB id (Discover card), the content
-- is known exactly -- at import time write the Kodi NFO sidecar(s) IN PLACE
-- next to the downloaded media (movie: @<file>.nfo@; tv: @tvshow.nfo@ in
-- the folder plus a per-episode @<file>.nfo@ with season/episode when the
-- request was a single episode), so the next library scan classifies the
-- file exactly (right show, Episode + S/E) even when the release file name
-- is garbage, and the TMDB tag is stored persistently in the NFO. Also set
-- the scanned item's metadata straight from the TMDB id (no name search).
applyRequestTmdb :: [(Text, Text, Double, Double)] -> Request -> AppM ()
applyRequestTmdb statuses r =
  case reqTmdbId r of
    Nothing -> pure ()
    Just tid -> do
      cfg <- asks envConfig
      ms <- getMetadataSettings
      if T.null (msTmdbApiKey ms)
        then pure ()
        else do
          s <- getRequestSettings
          let dir = T.unpack (rsDownloadDir s)
          efiles <- liftIO (try (scanDirectory False dir) :: IO (Either SomeException [FilePath]))
          let files = either (const []) id efiles
              cands = [ f | f <- files
                      , not (null dir)
                      , matchesRequestDownload (reqTitle r) (reqSourceRelease r) [f]
                          || m80TorrentFileMatch statuses (reqTitle r) (reqSourceRelease r) [f] ]
          case cands of
            [] -> pure ()
            (f : _) -> do
              let isTv = T.toLower (reqMediaType r) == "tv"
              if isTv
                then applyTvRequestTmdb cfg ms tid r f
                else applyMovieRequestTmdb cfg ms tid r f
              items <- listItems
              let icands = [ i | i <- items
                          , not (null dir)
                          , dir `isPrefixOf` itemPath i
                          , matchesRequestDownload (reqTitle r) (reqSourceRelease r) [itemPath i]
                              || m80TorrentFileMatch statuses (reqTitle r) (reqSourceRelease r) [itemPath i] ]
              mapM_ (setItemMetadataFromTmdb cfg ms tid isTv) icands

-- | m76: tv request — write @tvshow.nfo@ (series title + tmdb id) into the
-- download folder and, for a single-episode request, a per-episode
-- @<file>.nfo@ carrying season/episode/tmdb id.
applyTvRequestTmdb :: Config -> MetadataSettings -> Int -> Request -> FilePath -> AppM ()
applyTvRequestTmdb cfg ms tid r f = do
  dres <- liftIO (tmdbTvDetailsAt (configTmdbBaseUrl cfg) (msTmdbApiKey ms) tid)
  case dres of
    Left err ->
      logWarn ("requests: tmdb /tv/" <> T.pack (show tid) <> " failed: " <> T.pack err)
    Right d -> do
      s0 <- getRequestSettings
      let title = fromMaybe' (reqTitle r) (tdName d)
          inSubdir = takeDirectory f /= T.unpack (rsDownloadDir s0)
      -- m76b: only write tvshow.nfo when the torrent got its own subfolder;
      -- a single-file torrent lands in the SHARED download root, and a root
      -- tvshow.nfo would claim every other file there as an episode of this
      -- show. The per-episode nfo carries <showtitle> instead.
      when inSubdir $ do
        liftIO (TIO.writeFile (takeDirectory f </> "tvshow.nfo") (tvShowNfoXml title tid))
        logInfo ("requests: wrote tvshow.nfo (\"" <> title <> "\", tmdb " <> T.pack (show tid)
                 <> ") next to " <> T.pack f)
      case (reqSeason r, reqEpisode r) of
        (Just sn, Just ep) -> do
          -- m76: prefer the real episode title from TMDB
          -- (/tv/<id>/season/<s>) over the release file name
          esres <- liftIO (tmdbSeasonAt (configTmdbBaseUrl cfg) (msTmdbApiKey ms) tid sn)
          let epTitle = case esres of
                Right es -> case [ teName e | e <- es, teEpisodeNumber e == ep, Just _ <- [teName e] ] of
                  (Just t : _) -> t
                  _            -> T.pack (takeBaseName f)
                Left _ -> T.pack (takeBaseName f)
          liftIO (TIO.writeFile (replaceExtension f ".nfo")
                     (episodeNfoXml title epTitle sn ep tid))
          logInfo ("requests: wrote episode nfo S" <> T.pack (show sn) <> "E" <> T.pack (show ep)
                   <> " (\"" <> epTitle <> "\", tmdb " <> T.pack (show tid) <> ") for " <> T.pack f)
        _ -> pure ()

-- | m76: movie request — write @<file>.nfo@ (title + tmdb id) next to the
-- downloaded media.
applyMovieRequestTmdb :: Config -> MetadataSettings -> Int -> Request -> FilePath -> AppM ()
applyMovieRequestTmdb cfg ms tid r f = do
  eres <- liftIO (tmdbMovieByIdAt (configTmdbBaseUrl cfg) (msTmdbApiKey ms) tid)
  case eres of
    Left err ->
      logWarn ("requests: tmdb /movie/" <> T.pack (show tid) <> " failed: " <> T.pack err)
    Right top -> do
      let title = tmdbTitle top
          year = tmdbReleaseYear top
      liftIO (TIO.writeFile (replaceExtension f ".nfo") (movieNfoXml title tid year))
      logInfo ("requests: wrote movie nfo (\"" <> title <> "\", tmdb " <> T.pack (show tid)
               <> ") next to " <> T.pack f)

-- | Set the metadata of an already-scanned item from the request's TMDB id
-- (movie via /movie/:id, tv via /tv/:id), no name searching.
setItemMetadataFromTmdb :: Config -> MetadataSettings -> Int -> Bool -> MediaItem -> AppM ()
setItemMetadataFromTmdb cfg ms tid isTv i
  | isTv = do
      dres <- liftIO (tmdbTvDetailsAt (configTmdbBaseUrl cfg) (msTmdbApiKey ms) tid)
      kres <- liftIO (tmdbTvDetailsKwAt (configTmdbBaseUrl cfg) (msTmdbApiKey ms) tid)
      let (gs, kws) = either (const ([], [])) id kres
      case dres of
        Left _ -> pure ()
        Right d ->
          setMetadata (itemId i) MediaMetadata
            { metaTitle          = tdName d
            , metaOverview       = tdOverview d
            , metaGenres         = gs
            , metaStudios        = []
            , metaPersons        = []
            , metaTags           = []
            , metaYear           = tdFirstAirDate d >>= releaseYear
            , metaRating         = Nothing
            , metaOfficialRating = Nothing
            , metaRuntimeMinutes = Nothing
            , metaProviderIds    = HM.singleton "tmdb" (T.pack (show tid))
            , metaSource         = "tmdb"
            , metaKeywords       = kws
            , metaLockedFields   = []
            }
      fetchAndStoreTmdbImages cfg False (itemId i) (itemType i) tid  -- m88: artwork at import too
  | otherwise = do
      eres <- liftIO (tmdbMovieByIdAt (configTmdbBaseUrl cfg) (msTmdbApiKey ms) tid)
      case eres of
        Left err ->
          logWarn ("requests: tmdb /movie/" <> T.pack (show tid) <> " failed: " <> T.pack err)
        Right top -> do
          dres <- liftIO (tmdbMovieDetailsAt (configTmdbBaseUrl cfg) (msTmdbApiKey ms) tid)
          let (gs, kws) = either (const ([], [])) id dres
              fresh = (tmdbResultToMetadata top) { metaGenres = gs, metaKeywords = kws }
          setMetadata (itemId i) fresh
          fetchAndStoreTmdbImages cfg False (itemId i) (itemType i) tid  -- m88: artwork at import too
          logInfo ("requests: import metadata for \"" <> itemTitle i
                   <> "\" set from TMDB id " <> T.pack (show tid))

-- | 'fromMaybe' for Text (local helper to avoid an extra import clash).
fromMaybe' :: Text -> Maybe Text -> Text
fromMaybe' d Nothing  = d
fromMaybe' _ (Just x) = x

-- | m38: fetch live torrent statuses from the native libtorrent session
-- ONCE per read (shared by 'markImported' and 'attachLiveProgress');
-- graceful Left on any failure. Rich 8-tuples (name, state, progress,
-- rate, seeds, peers, copies, total_done) -- the 4-tuple consumers project
-- with 'basicStatuses'.
fetchTorrentStatuses :: AppM (Either String [(Text, Text, Double, Double, Int, Int, Double, Double)])
fetchTorrentStatuses = do
  ec <- getTorrentClient
  case ec of
    Left err -> do
      logWarn ("requests: torrent client unavailable: " <> err)
      pure (Left (T.unpack err))
    Right c -> do
      est <- liftIO (torrentStatusesRich c)
      case est of
        Left err -> do
          logWarn ("requests: torrent status query failed: " <> T.pack err)
          pure (Left err)
        Right sts -> pure (Right sts)

-- | Projection of the rich status list down to the 4-tuple
-- @(name, state, progress, rate)@ shape the file-matching / import-complete
-- consumers ('markImported', 'importComplete', 'matchTorrentName', ...) use.
basicStatuses :: [(Text, Text, Double, Double, Int, Int, Double, Double)] -> [(Text, Text, Double, Double)]
basicStatuses = map (\(n, s, p, r, _, _, _, _) -> (n, s, p, r))

-- | m37: fill live torrent progress/state/seeds/peers/copies onto requests
-- whose title/release matches a live torrent in the native libtorrent
-- session. m50: ANY request status is filled (not only Downloading), so an
-- Imported-but-still-seeding torrent keeps Progress 100 / TorrentState
-- Seeding. Failure-graceful: on any error the fields stay Nothing (null).
attachLiveProgress :: [(Text, Text, Double, Double, Int, Int, Double, Double)] -> [Request] -> [Request]
attachLiveProgress statuses reqs = map (fillOne statuses) reqs
  where
    fillOne sts r = case matchRich (reqTitle r) (reqSourceRelease r) sts of
      Just (_name, st, p, _rate, seeds, peers, copies, _done) ->
        r { reqProgress = Just p, reqTorrentState = Just st
          , reqSeeds = Just seeds, reqPeers = Just peers, reqRealCopies = Just copies }
      Nothing -> r
    -- same normalized equality/containment rule as the janitor's matchRich
    -- (Janitor is not imported here to avoid a module cycle; the rule lives
    -- in the exported 'matchesTorrentTitle')
    matchRich title mRelease torrents =
      case filter matchesOne torrents of
        (t : _) -> Just t
        []      -> Nothing
      where
        matchesOne (name, _, _, _, _, _, _, _) = matchesTorrentTitle title mRelease name

-- | @GET /Requests@ -> @{\"Requests\": [...], \"TotalRecordCount\": n}@.
-- Non-admins see only their own requests; admins see all. The optional
-- @userId@ filter is admin-only (403 otherwise). m20b: Downloading
-- requests are first checked against the download dir (auto-import).
listRequestsHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
listRequestsHandler _captures req = do
  mUser <- currentUserFromReq req
  all0 <- listRequests
  est <- fetchTorrentStatuses       -- m38: one status query per read
  let sts = either (const []) id est   -- m92: keep graceful-[] but remember the error
      statusOk = either (const False) (const True) est  -- m111: fail-closed import
  markImported statusOk (basicStatuses sts) all0
  all' <- listRequests
  let all'' = attachLiveProgress sts all'   -- m37: live progress/state/seeds/peers on rows
  let isAdminUser = maybe True isAdmin mUser  -- open mode (no user) sees all
      qparams = queryParams (queryString req)
  filtered <- case lookup "userid" qparams of
    Just uid
      | isAdminUser -> pure (filter (\r -> reqUserId r == uid) all'')
      | otherwise   -> throwError (Forbidden "userId filter is admin-only")
    Nothing
      | isAdminUser -> pure all''
      | otherwise   -> case mUser of
          Just u  -> pure (filter (\r -> reqUserId r == userId u) all'')
          Nothing -> pure []
  pure (jsonResponse (object
    [ "Requests" .= filtered
    , "TotalRecordCount" .= length filtered
    -- m92: when the downloader is unreachable/wedged, say so instead of
    -- silently showing stale Downloading rows with null progress
    , "DownloaderError" .= either Just (const Nothing) est
    ]))

-- | @GET /Requests/:id@ — owner or admin (403 otherwise), 404 unknown.
getRequestHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
getRequestHandler captures req = do
  rid <- captureId captures
  mUser <- currentUserFromReq req
  all0 <- listRequests
  est <- fetchTorrentStatuses       -- m38: one status query per read
  let sts = either (const []) id est
      statusOk = either (const False) (const True) est  -- m111: fail-closed import
  markImported statusOk (basicStatuses sts) all0
  m <- getRequest rid
  case m of
    Nothing -> throwError (NotFound ("no request with id " <> rid))
    Just r  -> do
      case mUser of
        Just u | not (isAdmin u) && userId u /= reqUserId r ->
          throwError (Forbidden "not your request")
        _ -> pure (jsonResponse (maybe r id (listToMaybe' (attachLiveProgress sts [r]))))
  where
    listToMaybe' [] = Nothing
    listToMaybe' (x : _) = Just x

-- | @POST /Requests@ — create a request for the current user (201 with the
-- created request). Title must be non-empty (400). Duplicate check across
-- ALL users: an active request with the same 'normalizeTitle' -> 409 with
-- the unified error body, naming the existing request id.
createRequestHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
createRequestHandler _captures req = do
  body <- liftIO (strictRequestBody req)
  cr <- case eitherDecode body of
    Left err -> throwError (BadRequest ("invalid JSON body: " <> T.pack err))
    Right v  -> pure v
  if T.strip (crTitle cr) == ""
    then throwError (BadRequest "Title must be non-empty")
    else pure ()
  -- m99: reject releases with 0 seeders (they stall forever on this NAT);
  -- unknown seeders (field absent) are allowed
  case crSeeders cr of
    Just s | s <= 0 -> throwError (BadRequest "release has 0 seeders - pick a different release")
    _ -> pure ()
  mUser <- currentUserFromReq req
  all' <- listRequests
  case duplicateOf (crTitle cr) all' of
    Just existing ->
      throwError (Conflict ("already in progress (request " <> reqId existing <> ")"))
    Nothing -> do
      now <- liftIO getCurrentTime
      rid <- liftIO newRequestId
      cfg <- asks envConfig
      s <- getRequestSettings   -- m27: effective settings (saved win over env)
      let (uid, uname) = case mUser of
            Just u  -> (userId u, userName u)
            Nothing -> ("", "")
          threshold = round (effectiveAutoApproveGb cfg s * 1024 * 1024 * 1024) :: Integer
          autoAppr = autoApproveSize (crSizeBytes cr) threshold
      -- m87: when the client did not send a TMDB id (plain torrent-list
      -- request), resolve one NOW from the cleaned query title + year, so
      -- the exact tag is stored on the request and the .nfo is written at
      -- import even if the release file name is garbage.
      ms <- getMetadataSettings
      mResolvedTmdb <- liftIO (resolveRequestTmdb cfg ms cr)
      let r0 = Request
            { reqId = rid
            , reqUserId = uid
            , reqUserName = uname
            , reqTitle = crTitle cr
            , reqYear = crYear cr
            , reqTmdbId = crTmdbId cr <|> mResolvedTmdb  -- m68 + m87
            , reqSeason = crSeason cr   -- m76
            , reqEpisode = crEpisode cr -- m76
            , reqMediaType = crType cr
            , reqQuery = maybe (crTitle cr) id (crQuery cr)
            , reqStatus = if autoAppr then Approved else Pending
            , reqSizeBytes = crSizeBytes cr
            , reqSourceIndexer = crIndexer cr <|> crTrackerId cr
            , reqSourceRelease = crRelease cr
            , reqSourceUrl = crSourceUrl cr
            , reqMagnet = crMagnet cr
            , reqDownloadUrl = crDownloadUrl cr <|> crSourceUrl cr
            , reqCreatedAt = now
            , reqUpdatedAt = now
            , reqApprovedBy = Nothing
            , reqError = Nothing
            , reqDownloadDir = Just (rsDownloadDir s)   -- m27: stamp the location
            , reqProgress = Nothing      -- m37: live-only, filled on read
            , reqTorrentState = Nothing  -- m37: live-only, filled on read
            , reqSeeds = Nothing         -- live-only, filled on read
            , reqPeers = Nothing         -- live-only, filled on read
            , reqRealCopies = Nothing    -- live-only, filled on read
            }
      _ <- insertRequest r0
      -- m20b: auto-approved requests are pushed immediately
      r1 <- if autoAppr then pushAndAdvance r0 else pure r0
      pure (responseLBS status201 jsonCT (encode r1))

-- | m87: resolve a TMDB id for a request that did not carry one: clean the
-- query/title with 'cleanTitleForProvider', search TMDB (movie or tv by the
-- request type) and pick the best hit for the year. 'Nothing' when there is
-- no API key, the search fails, or there are no results.
resolveRequestTmdb :: Config -> MetadataSettings -> CreateRequest -> IO (Maybe Int)
resolveRequestTmdb cfg ms cr
  | T.null (msTmdbApiKey ms) = pure Nothing
  | otherwise =
      let base = configTmdbBaseUrl cfg
          key = msTmdbApiKey ms
          rawQ = maybe (crTitle cr) id (crQuery cr)
          (cleanQ, parsedYear) = cleanTitleForProvider rawQ
          q = if T.null cleanQ then rawQ else cleanQ
          yr = parsedYear <|> crYear cr
          isTv = T.toLower (crType cr) == "tv"
          search = if isTv then tmdbSearchTvAt base key q else tmdbSearchMovieAt base key q
      in do
        eres <- search
        pure (case eres of
                Left _   -> Nothing
                Right rs -> tmdbId <$> pickTmdbResult yr rs)

-- | @POST /Requests/:id/Approve@ and @.../Reject@ (admin only): transition
-- from Pending to the given status (400 otherwise), bumping UpdatedAt;
-- Approve also records the approving admin. 200 with the updated request.
transitionHandler :: RequestStatus -> [(Text, Text)] -> Wai.Request -> AppM Response
transitionHandler target captures req = do
  _ <- requireAdmin req
  mAdmin <- currentUserFromReq req
  rid <- captureId captures
  m <- getRequest rid
  case m of
    Nothing -> throwError (NotFound ("no request with id " <> rid))
    Just r
      | reqStatus r /= Pending ->
          throwError (BadRequest "only pending requests can be approved/rejected")
      | otherwise -> do
          m' <- setRequestStatus rid target (userName <$> mAdmin)
          case m' of
            Just r' -> do
              -- m20b: an approved request with a download source is pushed
              r'' <- if target == Approved then pushAndAdvance r' else pure r'
              pure (jsonResponse r'')
            Nothing -> throwError (NotFound ("no request with id " <> rid))

-- | @DELETE /Requests/:id@ — owner or admin; works for requests in ANY
-- status (m101: leftovers like Failed can be cleaned up and re-requested —
-- duplicateOf only blocks ACTIVE duplicates). 204 on success, 403 owner/admin
-- check, 404 unknown.
deleteRequestHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
deleteRequestHandler captures req = do
  rid <- captureId captures
  mUser <- currentUserFromReq req
  m <- getRequest rid
  case m of
    Nothing -> throwError (NotFound ("no request with id " <> rid))
    Just r -> do
      case mUser of
        Just u | not (isAdmin u) && userId u /= reqUserId r ->
          throwError (Forbidden "not your request")
        _ -> pure ()
      _ <- deleteRequest rid
      pure (responseLBS status204 [] "")

-- Internals -----------------------------------------------------------------

-- | Push the request's release to the native libtorrent session (or the
-- download-dir fallback) and advance the status to Downloading, or Failed
-- with the error text.
pushAndAdvance :: Request -> AppM Request
pushAndAdvance r = do
  env <- ask
  s <- getRequestSettings   -- m27: effective (saved) download dir
  -- m21 fix: same-origin /Indexers/:id/Download?r=... URLs are resolved
  -- in-process (the HTTP route is auth-gated, so a loopback fetch would
  -- 401 under FMS_REQUIRE_AUTH=true); anything else is fetched directly
  -- via the Indexers module's HTTP helper (phase 3: no HTTP client code
  -- lives in the Requests module itself).
  let resolveDownload path = case parseProxiedPath path of
        Just (iid, rid) -> do
          ea <- runApp env (resolveReleaseBytes iid rid)
          pure (either (Left . show) (either Left (Right . snd)) ea)
        Nothing -> fetchUrlBytes [] 10000000 (T.unpack path)
  -- m62: attach the refreshed public announce-tracker list to the add
  trackers <- currentAnnounceTrackers
  ec <- getTorrentClient
  case ec of
    Left err -> failWith (T.unpack err)
    Right c -> do
      eres <- liftIO (pushRequest c (T.unpack (rsDownloadDir s))
                (reqMagnet r) (reqDownloadUrl r) (reqTitle r) trackers resolveDownload)
      case eres of
        Right () -> do
          m <- setRequestStatus (reqId r) Downloading Nothing
          pure (maybe r id m)
        Left err -> failWith err
  where
    failWith err = do
      m <- setRequestFailed (reqId r) (T.pack err)
      pure (maybe r id m)

-- m27: download-client settings ---------------------------------------------

-- | @GET /Requests/Settings@ — any authenticated user. Phase 3: only
-- DownloadDir/AutoApproveGb remain (the native torrent client is
-- in-process; there is no Deluge url/password to configure).
getSettingsHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
getSettingsHandler _captures req = do
  mUser <- currentUserFromReq req
  s <- getRequestSettings
  pure (jsonResponse (settingsPublicJson (maybe False isAdmin mUser) s))

-- | @POST /Requests/Settings@ — admin only (403 otherwise). Accepts any
-- subset of {DownloadDir, AutoApproveGb} (PascalCase or camelCase), merges
-- into the saved settings, persists, and returns the full settings object.
postSettingsHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
postSettingsHandler _captures req = do
  _ <- requireAdmin req
  body <- liftIO (strictRequestBody req)
  patch <- case eitherDecode body of
    Left err -> throwError (BadRequest ("invalid JSON body: " <> T.pack err))
    Right v  -> pure v
  -- validation: auto-approve must be >= 0
  case spAutoApproveGb patch of
    Just (Just gb) | gb < 0 -> throwError (BadRequest "AutoApproveGb must be >= 0")
    _ -> pure ()
  s <- updateRequestSettings (\old -> mergeSettings old patch)
  pure (jsonResponse (settingsPublicJson True s))

-- | @POST /Requests/Settings/Test@ — admin only. Phase 3: the native
-- libtorrent client is in-process, so \"test\" means the shared session
-- can be acquired and queried (a settings body is accepted for API
-- compatibility but not needed). Always 200 with {ok:true} or
-- {ok:false, error} — never 500.
testSettingsHandler :: [(Text, Text)] -> Wai.Request -> AppM Response
testSettingsHandler _captures req = do
  _ <- requireAdmin req
  _ <- liftIO (strictRequestBody req)
  ec <- getTorrentClient
  eres <- case ec of
    Left err -> pure (Left (T.unpack err))
    Right c  -> do
      est <- liftIO (torrentStatuses c)
      pure (either Left (const (Right ())) est)
  pure $ jsonResponse $ case eres of
    Right () -> object [ "Ok" .= True ]
    Left err -> object [ "Ok" .= False, "Error" .= T.pack err ]

captureId :: [(Text, Text)] -> AppM Text
captureId captures =
  case lookup "id" captures of
    Just i  -> pure i
    Nothing -> throwError (BadRequest "missing id capture")
