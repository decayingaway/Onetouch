module Api.Auth
  ( -- * Auth Handlers
    loginHandler
  , logoutHandler
  , verifyMfaHandler
  , getSessionHandler
  , keepAliveHandler
  , getCsrfHandler
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Servant

import Api.Types
import Auth.Session
import Auth.Password
import Audit.Log
import Config (AppConfig(..), SessionConfig(..))

--------------------------------------------------------------------------------
-- Auth Handlers
--------------------------------------------------------------------------------

-- | Handle login request
loginHandler
  :: AppConfig
  -> LoginRequest
  -> Handler (ApiResponse LoginResponse)
loginHandler config req = do
  let email = loginEmail req
      password = loginPassword req

  -- TODO: Look up user by email
  -- user <- runDB $ getBy (UniqueUserEmail email)

  -- TODO: Verify password
  -- valid <- verifyPassword (configSecurity config) password (userPasswordHash user)

  -- TODO: Check if account is locked
  -- TODO: Check if MFA is required

  -- For now, return placeholder
  liftIO $ do
    requestId <- generateRequestId

    -- Log login attempt
    logLogin "user-id" "session-id" "127.0.0.1" "User-Agent"

    pure ApiResponse
      { responseData = Just LoginResponse
          { loginUser = UserPublic
              { pubUserId = UserId (error "TODO: implement")
              , pubUserRole = RoleClaimant
              , pubMfaEnabled = False
              }
          , loginSessionId = "session-id"
          , loginRequiresMfa = False
          , loginCsrfToken = "csrf-token"
          }
      , responseSuccess = True
      , responseRequestId = requestId
      }

-- | Handle logout request
logoutHandler
  :: AppConfig
  -> Maybe Text  -- CSRF token
  -> LogoutRequest
  -> Handler (ApiResponse ())
logoutHandler config mCsrf req = do
  -- TODO: Validate CSRF token
  -- TODO: Get session from cookie
  -- TODO: Invalidate session(s)

  liftIO $ do
    requestId <- generateRequestId
    logLogout "user-id" "session-id" "127.0.0.1" "user_initiated"

    pure ApiResponse
      { responseData = Just ()
      , responseSuccess = True
      , responseRequestId = requestId
      }

-- | Handle MFA verification
verifyMfaHandler
  :: AppConfig
  -> MfaResponse
  -> Handler (ApiResponse LoginResponse)
verifyMfaHandler config mfaResp = do
  -- TODO: Validate MFA code
  -- TODO: Complete authentication
  -- TODO: Create session

  liftIO $ do
    requestId <- generateRequestId

    pure ApiResponse
      { responseData = Nothing
      , responseSuccess = False
      , responseRequestId = requestId
      }

-- | Get current session info
getSessionHandler
  :: AppConfig
  -> Maybe Text  -- CSRF token
  -> Handler (ApiResponse SessionInfo)
getSessionHandler config mCsrf = do
  -- TODO: Validate session cookie
  -- TODO: Return session info

  liftIO $ do
    requestId <- generateRequestId
    now <- getCurrentTime

    pure ApiResponse
      { responseData = Just SessionInfo
          { sessUserId = UserId (error "TODO: implement")
          , sessUserRole = RoleClaimant
          , sessCreatedAt = now
          , sessExpiresAt = now
          , sessIdleExpiresAt = now
          , sessIpAddress = "127.0.0.1"
          , sessUserAgent = "User-Agent"
          }
      , responseSuccess = True
      , responseRequestId = requestId
      }

-- | Keep session alive (reset idle timeout)
keepAliveHandler
  :: AppConfig
  -> Maybe Text  -- CSRF token
  -> Handler (ApiResponse SessionInfo)
keepAliveHandler config mCsrf = do
  -- TODO: Validate session
  -- TODO: Refresh idle timeout

  getSessionHandler config mCsrf

-- | Get CSRF token
getCsrfHandler
  :: AppConfig
  -> Handler (ApiResponse CsrfToken)
getCsrfHandler config = do
  liftIO $ do
    requestId <- generateRequestId
    csrf <- generateCsrfToken

    pure ApiResponse
      { responseData = Just (CsrfToken csrf)
      , responseSuccess = True
      , responseRequestId = requestId
      }

--------------------------------------------------------------------------------
-- Helper Types (local to this module)
--------------------------------------------------------------------------------

newtype CsrfToken = CsrfToken { csrfToken :: Text }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

--------------------------------------------------------------------------------
-- Imports
--------------------------------------------------------------------------------

import Data.Aeson (FromJSON, ToJSON)
import Data.UUID.V4 (nextRandom)
import qualified Data.Text as T
import GHC.Generics (Generic)

generateRequestId :: IO Text
generateRequestId = T.pack . show <$> nextRandom
