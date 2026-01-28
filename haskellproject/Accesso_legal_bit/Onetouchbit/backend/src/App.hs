module App
  ( -- * Application
    runApp
  , mkAppEnv

    -- * Middleware
  , appMiddleware
  ) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Logger (runStdoutLoggingT)
import Data.Pool (Pool)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Persist.Sql (SqlBackend)
import Network.Wai (Application, Middleware)
import Network.Wai.Handler.Warp (run, Settings, defaultSettings, setPort, setHost)
import Network.Wai.Middleware.Cors (cors, simpleCorsResourcePolicy, CorsResourcePolicy(..))
import Network.Wai.Middleware.RequestLogger (logStdoutDev)
import Network.Wai.Application.Static (staticApp, defaultWebAppSettings)
import WaiAppStatic.Types (ssLookupFile, ssIndices)
import Servant (serve)

import Config (AppConfig(..), loadConfig, ServerConfig(..), CorsConfig(..), DatabaseConfig(..))
import Api.Routes (fullApi, fullServer, AppEnv(..))
import Database.Schema (initializeDatabase)

--------------------------------------------------------------------------------
-- Application Environment
--------------------------------------------------------------------------------

-- | Create application environment
mkAppEnv :: IO AppEnv
mkAppEnv = do
  config <- loadConfig

  -- Initialize database connection pool and run migrations
  putStrLn $ "Connecting to database: " <> T.unpack (dbConnectionString $ configDatabase config)
  pool <- initializeDatabase (configDatabase config)
  putStrLn "Database initialized and migrations complete."

  pure AppEnv
    { envConfig = config
    , envDbPool = pool
    }

--------------------------------------------------------------------------------
-- Application Runner
--------------------------------------------------------------------------------

-- | Run the application
runApp :: IO ()
runApp = do
  putStrLn "Starting One Touch Claims API..."

  -- Load environment
  env <- mkAppEnv
  let config = envConfig env

  -- Print startup info
  putStrLn $ "Server starting on "
    <> T.unpack (serverHost $ configServer config)
    <> ":"
    <> show (serverPort $ configServer config)

  -- Migrations already ran in mkAppEnv
  putStrLn "Database ready."

  -- Start server
  let settings = setPort (serverPort $ configServer config)
               $ setHost (fromString $ T.unpack $ serverHost $ configServer config)
               $ defaultSettings

  runSettings settings $ appMiddleware env $ app env

-- | Create WAI application
app :: AppEnv -> Application
app env = serve fullApi (fullServer env "static")

--------------------------------------------------------------------------------
-- Middleware Stack
--------------------------------------------------------------------------------

-- | Application middleware stack
-- Order matters: outermost middleware runs first
appMiddleware :: AppEnv -> Middleware
appMiddleware env =
    -- Request logging (development only, remove in production)
    logStdoutDev
    -- CORS handling
  . corsMiddleware (configCors $ envConfig env)
    -- Security headers
  . securityHeadersMiddleware
    -- Request ID injection
  . requestIdMiddleware
    -- Rate limiting
  -- . rateLimitMiddleware (configRateLimit $ envConfig env)

-- | CORS middleware configuration
corsMiddleware :: CorsConfig -> Middleware
corsMiddleware config = cors $ const $ Just CorsResourcePolicy
  { corsOrigins = Just (map encodeUtf8 $ corsAllowedOrigins config, True)
  , corsMethods = map encodeUtf8 $ corsAllowedMethods config
  , corsRequestHeaders = map (fromString . T.unpack) $ corsAllowedHeaders config
  , corsExposedHeaders = Just ["X-Request-ID"]
  , corsMaxAge = Just 86400  -- 24 hours
  , corsVaryOrigin = True
  , corsRequireOrigin = True
  , corsIgnoreFailures = False
  }

-- | Security headers middleware
securityHeadersMiddleware :: Middleware
securityHeadersMiddleware app req respond = app req $ \response ->
  respond $ mapResponseHeaders addSecurityHeaders response
  where
    addSecurityHeaders headers = headers ++
      [ ("Strict-Transport-Security", "max-age=31536000; includeSubDomains")
      , ("X-Content-Type-Options", "nosniff")
      , ("X-Frame-Options", "DENY")
      , ("X-XSS-Protection", "0")  -- Disabled, use CSP instead
      , ("Referrer-Policy", "strict-origin-when-cross-origin")
      , ("Cache-Control", "no-store, no-cache, must-revalidate")
      , ("Pragma", "no-cache")
      , ("Content-Security-Policy", cspHeader)
      ]

    cspHeader = mconcat
      [ "default-src 'self'; "
      , "script-src 'self'; "
      , "style-src 'self' 'unsafe-inline'; "
      , "img-src 'self' data:; "
      , "font-src 'self'; "
      , "connect-src 'self'; "
      , "frame-ancestors 'none'; "
      , "base-uri 'self'; "
      , "form-action 'self'"
      ]

-- | Request ID middleware for correlation
requestIdMiddleware :: Middleware
requestIdMiddleware app req respond = do
  -- Check for existing request ID or generate new one
  requestId <- case lookup "X-Request-ID" (requestHeaders req) of
    Just rid -> pure rid
    Nothing -> do
      uuid <- nextRandom
      pure $ encodeUtf8 $ T.pack $ show uuid

  -- Add request ID to request headers for downstream use
  let req' = req { requestHeaders = ("X-Request-ID", requestId) : requestHeaders req }

  app req' $ \response ->
    respond $ mapResponseHeaders (("X-Request-ID", requestId) :) response

--------------------------------------------------------------------------------
-- Imports
--------------------------------------------------------------------------------

import Data.ByteString (ByteString)
import Data.ByteString.Char8 (pack)
import Data.String (fromString)
import Data.Text.Encoding (encodeUtf8)
import Data.UUID.V4 (nextRandom)
import Network.HTTP.Types.Header (RequestHeaders)
import Network.Wai (requestHeaders, mapResponseHeaders)
import Network.Wai.Handler.Warp (runSettings)
