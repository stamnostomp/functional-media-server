module FMS.Core.Cli
  ( parseCliArgs
  , cliUsage
  ) where

import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as T

-- | Pure CLI argument parser (docs/todo.org section 1, milestone 1d).
-- Maps flags to @(key, value)@ pairs that app/Main.hs layers on top of
-- the env vars and config.json (precedence: CLI > env > config.json >
-- defaults). Both @--flag value@ and @--flag=value@ forms are accepted;
-- boolean flags (@--require-auth@, @--watch@, @--follow-symlinks@) take
-- an optional @=true|false@ (a bare flag means true).
--
-- An unknown option or a missing value is a 'Left' with an ASCII message.
parseCliArgs :: [String] -> Either Text [(String, String)]
parseCliArgs = go []
  where
    go acc [] = Right (reverse acc)
    go acc (a : rest)
      | a == "--help"    = Right (reverse (("help", "") : acc))
      | a == "--version" = Right (reverse (("version", "") : acc))
      | a == "--no-security-headers" = go (("security-headers", "false") : acc) rest
      | Just (flag, mval) <- splitFlag a =
          case lookup flag flagSpecs of
            Nothing ->
              Left ("unknown option: --" <> T.pack flag <> " (see --help)")
            Just (key, wantsValue) ->
              case mval of
                Just v -> go ((key, v) : acc) rest
                Nothing
                  | wantsValue ->
                      case rest of
                        (v : rest')
                          | not ("--" `isPrefixOf` v) -> go ((key, v) : acc) rest'
                        _ -> Left ("option --" <> T.pack flag <> " requires a value")
                  | otherwise -> go ((key, "true") : acc) rest  -- bare boolean flag
      | otherwise = Left ("unknown option: " <> T.pack a <> " (see --help)")

    splitFlag a = case break (== '=') a of
      (f, '=' : v) | Just f' <- stripDashes f -> Just (f', Just v)
      (f, [])      | Just f' <- stripDashes f -> Just (f', Nothing)
      _ -> Nothing

    stripDashes ('-' : '-' : f) = Just f
    stripDashes _ = Nothing

    -- flag name -> (canonical key, takes a mandatory value?)
    flagSpecs =
      [ ("port",                ("port", True))
      , ("library-path",        ("library-path", True))
      , ("state-dir",           ("state-dir", True))
      , ("require-auth",        ("require-auth", False))
      , ("server-name",         ("server-name", True))
      , ("tmdb-api-key",        ("tmdb-api-key", True))
      , ("rate-limit",          ("rate-limit", True))
      , ("log-level",           ("log-level", True))
      , ("cors-origins",        ("cors-origins", True))
      , ("password-min-length", ("password-min-length", True))
      , ("max-bitrate",         ("max-bitrate", True))
      , ("hwaccel",             ("hwaccel", True))
      , ("watch",               ("watch", False))
      , ("follow-symlinks",     ("follow-symlinks", False))
      , ("tls-cert",            ("tls-cert", True))
      , ("tls-key",             ("tls-key", True))
      , ("ui-dir",              ("ui-dir", True))
      , ("torrent-test",        ("torrent-test", True))
      ]

-- | ASCII usage text printed by @--help@.
cliUsage :: String
cliUsage = unlines
  [ "usage: fms [options]"
  , ""
  , "options:"
  , "  --port N                HTTP port (env MEDIA_SERVER_PORT)"
  , "  --library-path PATH     media library root (env MEDIA_LIBRARY_PATH)"
  , "  --state-dir PATH        state directory (env FMS_STATE_DIR, default ./var)"
  , "  --require-auth[=BOOL]   require auth token on all non-open paths (env FMS_REQUIRE_AUTH)"
  , "  --server-name NAME      display name (env FMS_SERVER_NAME)"
  , "  --tmdb-api-key KEY      TMDB API key (env MEDIA_TMDB_API_KEY)"
  , "  --rate-limit N          requests/min per IP (env FMS_RATE_LIMIT, 0 = off)"
  , "  (env FMS_RATE_LIMIT_AUTH  POST /AuthenticateByName requests/min per IP, default 10, 0 = off)"
  , "  (env FMS_SCAN_WORKERS     parallel scan stat workers, default 4, min 1 = sequential)"
  , "  (env FMS_MAX_BODY_BYTES   max request body bytes, 413 when exceeded; default 10485760, 0 = off)"
  , "  (env FMS_MEMORY_WARN_MB   RSS warn threshold in MB; default 1024)"
  , "  (env FMS_MEMORY_SAMPLE_SECS  RSS sample interval s; default 30, 0 = off)"
  , "  --log-level LEVEL       debug|info|warn|error (env FMS_LOG_LEVEL)"
  , "  --cors-origins LIST     comma-separated origins (env FMS_CORS_ORIGINS)"
  , "  --no-security-headers   disable X-Content-Type-Options etc. (env FMS_SECURITY_HEADERS)"
  , "  --password-min-length N minimum password length (env FMS_PASSWORD_MIN_LENGTH)"
  , "  --max-bitrate N         transcode bitrate cap in bps (env FMS_MAX_BITRATE)"
  , "  --hwaccel NAME          none|vaapi|nvenc|qsv|videotoolbox (env FMS_HWACCEL)"
  , "  --watch[=BOOL]          inotify auto-rescan (env FMS_WATCH, Linux only)"
  , "  --follow-symlinks[=BOOL] scanner symlink policy (env FMS_FOLLOW_SYMLINKS)"
  , "  --tls-cert PATH         TLS certificate PEM, enables HTTPS (env FMS_TLS_CERT)"
  , "  --tls-key PATH          TLS private key PEM (env FMS_TLS_KEY; both required)"
  , "  --ui-dir PATH           serve the stamno-media Elm UI from PATH (env FMS_UI_DIR, config.json \"uiDir\")"
  , "  --torrent-test MAGNET   libtorrent PoC: add magnet, poll status every 2s for 30s, exit"
  , "  (env FMS_TORRENT_DOWNLOAD_DIR  torrent-test save dir; default FMS_DOWNLOAD_DIR or ./downloads)"
  , "  (env FMS_TORRENT_LISTEN_PORT   torrent-test listen port; default 44668)"
  , "  (env FMS_TORRENT_FORWARDED_PORT_FILE  gluetun forwarded_port file for torrent-test; default ./var/gluetun/forwarded_port, overrides listen port when readable)"
  , "  (env FMS_JACKETT_URL / FMS_JACKETT_API_KEY   Jackett tracker to seed on first boot; m20b)"
  , "  (env FMS_DELUGE_URL / FMS_DELUGE_PASSWORD    Deluge web JSON-RPC push target; m20b)"
  , "  (env FMS_DOWNLOAD_DIR                        download dir, also a library folder; default <stateDir>/downloads)"
  , "  (env FMS_REQUEST_AUTO_APPROVE_GB             auto-approve+push requests up to this many GiB; default 5)"
  , "  (env FMS_INDEXER_URL / FMS_INDEXER_API_KEY / FMS_INDEXER_NAME   direct Torznab/Newznab indexer to seed on first boot; m21)"
  , "  (env FMS_TMDB_BACKDROP_SIZE                 TMDB image size for backdrops/logos; default original, m49/m57)"
  , "  (env FMS_SERIES_CACHE_TTL_SECONDS           TMDB series cache TTL seconds; default 86400, 0 = always refetch; m56)"
  , "  (env FMS_ANNOUNCE_LIST_URL                  announce-tracker list URL (default ngosang trackers_best.txt; m62)"
  , "  (env FMS_ANNOUNCE_LIST_REFRESH_SECS         announce-tracker list refresh interval; default 86400 = 24h, 0 disables; m62)"
  , "  --help                  show this help and exit"
  , "  --version               show name and version and exit"
  , ""
  , "precedence: CLI flags > environment variables > stateDir/config.json > defaults"
  ]
