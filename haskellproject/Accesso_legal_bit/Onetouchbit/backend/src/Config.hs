{-# LANGUAGE DeriveAnyClass #-}

module Config
  ( AppConfig(..)
  , ServerConfig(..)
  , DatabaseConfig(..)
  , SessionConfig(..)
  , RateLimitConfig(..)
  , UploadConfig(..)
  , SecurityConfig(..)
  , AuditConfig(..)
  , CorsConfig(..)
  , loadConfig
  , defaultConfig
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import System.Environment (lookupEnv)
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)

-- | Main application configuration
data AppConfig = AppConfig
  { configServer   :: !ServerConfig
  , configDatabase :: !DatabaseConfig
  , configSession  :: !SessionConfig
  , configRateLimit :: !RateLimitConfig
  , configUploads  :: !UploadConfig
  , configSecurity :: !SecurityConfig
  , configAudit    :: !AuditConfig
  , configCors     :: !CorsConfig
  } deriving (Show, Generic, FromJSON, ToJSON)

-- | Server configuration
data ServerConfig = ServerConfig
  { serverHost :: !Text
  , serverPort :: !Int
  } deriving (Show, Generic, FromJSON, ToJSON)

-- | Database configuration
data DatabaseConfig = DatabaseConfig
  { dbType             :: !Text  -- "sqlite" or "postgresql"
  , dbConnectionString :: !Text
  , dbPoolSize         :: !Int
  } deriving (Show, Generic, FromJSON, ToJSON)

-- | Session configuration (HIPAA-compliant)
data SessionConfig = SessionConfig
  { sessionIdleTimeoutSeconds     :: !Int  -- 15 min for claimants
  , sessionAbsoluteTimeoutSeconds :: !Int  -- 8 hours max
  , sessionWarningBeforeSeconds   :: !Int  -- 2 min warning
  , sessionCookieName             :: !Text
  , sessionCookieSecure           :: !Bool
  , sessionCookieHttpOnly         :: !Bool
  , sessionCookieSameSite         :: !Text -- "strict"
  } deriving (Show, Generic, FromJSON, ToJSON)

-- | Rate limiting configuration
data RateLimitConfig = RateLimitConfig
  { rateLimitAuthenticatedRpm    :: !Int  -- 100 req/min
  , rateLimitAuthAttemptsPer15   :: !Int  -- 5 attempts/15min
  , rateLimitUploadsPerHour      :: !Int  -- 10/hour
  } deriving (Show, Generic, FromJSON, ToJSON)

-- | File upload configuration
data UploadConfig = UploadConfig
  { uploadMaxImageSizeBytes  :: !Int
  , uploadMaxVoiceSizeBytes  :: !Int
  , uploadMaxUploadsPerClaim :: !Int
  , uploadAllowedImageTypes  :: ![Text]
  , uploadAllowedVoiceTypes  :: ![Text]
  } deriving (Show, Generic, FromJSON, ToJSON)

-- | Security configuration
data SecurityConfig = SecurityConfig
  { secMinPasswordLength     :: !Int
  , secRequireUppercase      :: !Bool
  , secRequireLowercase      :: !Bool
  , secRequireNumbers        :: !Bool
  , secRequireSymbols        :: !Bool
  , secPasswordHistoryCount  :: !Int
  , secArgon2MemoryCost      :: !Int
  , secArgon2TimeCost        :: !Int
  , secArgon2Parallelism     :: !Int
  } deriving (Show, Generic, FromJSON, ToJSON)

-- | Audit logging configuration
data AuditConfig = AuditConfig
  { auditEnabled       :: !Bool
  , auditLogPhiAccess  :: !Bool
  , auditRetentionDays :: !Int  -- 6 years per HIPAA
  } deriving (Show, Generic, FromJSON, ToJSON)

-- | CORS configuration
data CorsConfig = CorsConfig
  { corsAllowedOrigins :: ![Text]
  , corsAllowedMethods :: ![Text]
  , corsAllowedHeaders :: ![Text]
  } deriving (Show, Generic, FromJSON, ToJSON)

-- | Load configuration from environment variables
-- Falls back to defaults if env vars not set
loadConfig :: IO AppConfig
loadConfig = do
  -- Server config
  host <- fromMaybe "0.0.0.0" <$> lookupEnv "SERVER_HOST"
  port <- maybe 8080 id . (>>= readMaybe) <$> lookupEnv "SERVER_PORT"

  -- Database config
  dbTypeEnv <- fromMaybe "sqlite" <$> lookupEnv "DB_TYPE"
  dbUrl <- fromMaybe "onetouch.db" <$> lookupEnv "DATABASE_URL"
  poolSize <- maybe 10 id . (>>= readMaybe) <$> lookupEnv "DB_POOL_SIZE"

  -- CORS - space-separated list of origins (not needed with HTMX, but keep for API)
  corsOriginsStr <- fromMaybe "http://localhost:8080" <$> lookupEnv "CORS_ORIGINS"
  let corsOrigins = map T.pack $ words corsOriginsStr

  pure defaultConfig
    { configServer = (configServer defaultConfig)
        { serverHost = T.pack host
        , serverPort = port
        }
    , configDatabase = (configDatabase defaultConfig)
        { dbType = T.pack dbTypeEnv
        , dbConnectionString = T.pack dbUrl
        , dbPoolSize = poolSize
        }
    , configCors = (configCors defaultConfig)
        { corsAllowedOrigins = corsOrigins
        }
    }

-- | Default configuration for development
defaultConfig :: AppConfig
defaultConfig = AppConfig
  { configServer = ServerConfig
      { serverHost = "0.0.0.0"  -- Bind to all interfaces (required for Docker)
      , serverPort = 8080
      }
  , configDatabase = DatabaseConfig
      { dbType = "sqlite"
      , dbConnectionString = "onetouch.db"
      , dbPoolSize = 10
      }
  , configSession = SessionConfig
      { sessionIdleTimeoutSeconds = 900      -- 15 minutes
      , sessionAbsoluteTimeoutSeconds = 28800 -- 8 hours
      , sessionWarningBeforeSeconds = 120     -- 2 minutes
      , sessionCookieName = "__Host-onetouch-session"
      , sessionCookieSecure = True
      , sessionCookieHttpOnly = True
      , sessionCookieSameSite = "strict"
      }
  , configRateLimit = RateLimitConfig
      { rateLimitAuthenticatedRpm = 100
      , rateLimitAuthAttemptsPer15 = 5
      , rateLimitUploadsPerHour = 10
      }
  , configUploads = UploadConfig
      { uploadMaxImageSizeBytes = 10485760   -- 10MB
      , uploadMaxVoiceSizeBytes = 52428800   -- 50MB
      , uploadMaxUploadsPerClaim = 20
      , uploadAllowedImageTypes = ["image/jpeg", "image/png", "image/webp"]
      , uploadAllowedVoiceTypes = ["audio/wav", "audio/mp3", "audio/mpeg", "audio/ogg"]
      }
  , configSecurity = SecurityConfig
      { secMinPasswordLength = 12
      , secRequireUppercase = True
      , secRequireLowercase = True
      , secRequireNumbers = True
      , secRequireSymbols = True
      , secPasswordHistoryCount = 12
      , secArgon2MemoryCost = 65536
      , secArgon2TimeCost = 3
      , secArgon2Parallelism = 4
      }
  , configAudit = AuditConfig
      { auditEnabled = True
      , auditLogPhiAccess = True
      , auditRetentionDays = 2190  -- 6 years
      }
  , configCors = CorsConfig
      { corsAllowedOrigins = ["http://localhost:5173", "http://localhost:3000"]
      , corsAllowedMethods = ["GET", "POST", "PUT", "DELETE", "OPTIONS"]
      , corsAllowedHeaders = ["Content-Type", "Authorization", "X-CSRF-Token", "X-Request-ID"]
      }
  }
