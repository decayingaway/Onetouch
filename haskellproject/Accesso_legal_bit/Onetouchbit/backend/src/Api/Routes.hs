{-# LANGUAGE TypeApplications #-}

module Api.Routes
  ( -- * API Types
    API
  , FullAPI
  , AuthAPI
  , ClaimsAPI
  , EvidenceAPI
  , AdminAPI
  , HealthAPI
  , PagesAPI
    -- * Servant
  , api
  , fullApi
  , server
  , fullServer
  , AppEnv(..)
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Data.Pool (Pool)
import Database.Persist.Sql (SqlBackend, runSqlPool)
import Database.Persist
import Lucid (Html, renderText)
import Network.HTTP.Media ((//), (/:))
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Types
import Auth.Password
import Auth.Session
import Config (AppConfig(..), SessionConfig(..), SecurityConfig(..))
import Views.Pages.Login (loginPage, loginError)
import Views.Pages.Dashboard (dashboardPage)
import Views.Pages.Claims (claimsListPage, newClaimPage, claimsTable, claimRow)

--------------------------------------------------------------------------------
-- Application Environment (imported here to avoid circular deps)
--------------------------------------------------------------------------------

-- | Application environment holding shared resources
data AppEnv = AppEnv
  { envConfig :: !AppConfig
  , envDbPool :: !(Pool SqlBackend)
  }

--------------------------------------------------------------------------------
-- Content Types
--------------------------------------------------------------------------------

-- | HTML content type for Lucid
data HTMLLucid

instance Accept HTMLLucid where
  contentType _ = "text" // "html" /: ("charset", "utf-8")

instance MimeRender HTMLLucid (Html ()) where
  mimeRender _ = TL.encodeUtf8 . renderText

--------------------------------------------------------------------------------
-- Full API (Pages + JSON API)
--------------------------------------------------------------------------------

-- | Full application API including HTML pages
type FullAPI =
       PagesAPI          -- HTML pages at root
  :<|> "static" :> Raw   -- Static files
  :<|> API               -- JSON API

-- | HTML page routes
type PagesAPI =
       Get '[HTMLLucid] (Html ())                    -- / -> Home/Login
  :<|> "login" :> Get '[HTMLLucid] (Html ())         -- /login
  :<|> "dashboard" :> Get '[HTMLLucid] (Html ())     -- /dashboard
  :<|> "claims" :> Get '[HTMLLucid] (Html ())        -- /claims
  :<|> "claims" :> "new" :> Get '[HTMLLucid] (Html ()) -- /claims/new
  :<|> "auth" :> "login"
       :> ReqBody '[FormUrlEncoded] LoginForm
       :> Post '[HTMLLucid] (Headers '[Header "HX-Redirect" Text, Header "Set-Cookie" Text] (Html ()))

-- | Login form data
data LoginForm = LoginForm
  { formEmail    :: Text
  , formPassword :: Text
  } deriving stock (Show, Generic)

instance FromForm LoginForm where
  fromForm f = LoginForm
    <$> parseUnique "email" f
    <*> parseUnique "password" f

--------------------------------------------------------------------------------
-- JSON API Type Definitions
--------------------------------------------------------------------------------

-- | JSON API type
type API = "api" :> "v1" :>
  (    HealthAPI
  :<|> AuthAPI
  :<|> ClaimsAPI
  :<|> EvidenceAPI
  :<|> AdminAPI
  )

-- | Health check endpoints (no auth required)
type HealthAPI = "health" :>
  (    Get '[JSON] HealthStatus
  :<|> "ready" :> Get '[JSON] HealthStatus
  )

-- | Authentication endpoints
type AuthAPI = "auth" :>
  (    "login"
       :> ReqBody '[JSON] LoginRequest
       :> Post '[JSON] (ApiResponse LoginResponse)

  :<|> "logout"
       :> Header "X-CSRF-Token" Text
       :> ReqBody '[JSON] LogoutRequest
       :> Post '[JSON] (ApiResponse ())

  :<|> "mfa" :> "verify"
       :> ReqBody '[JSON] MfaResponse
       :> Post '[JSON] (ApiResponse LoginResponse)

  :<|> "session"
       :> Header "X-CSRF-Token" Text
       :> Get '[JSON] (ApiResponse SessionInfo)

  :<|> "session" :> "keepalive"
       :> Header "X-CSRF-Token" Text
       :> Post '[JSON] (ApiResponse SessionInfo)

  :<|> "csrf"
       :> Get '[JSON] (ApiResponse CsrfToken)
  )

-- | Claims management endpoints
type ClaimsAPI = "claims" :>
  (    Header "X-CSRF-Token" Text
       :> Get '[JSON] (ApiResponse (PaginatedResponse ClaimSummary))

  :<|> Header "X-CSRF-Token" Text
       :> ReqBody '[JSON] CreateClaimRequest
       :> Post '[JSON] (ApiResponse ClaimResponse)

  :<|> Capture "claimId" Text
       :> Header "X-CSRF-Token" Text
       :> Get '[JSON] (ApiResponse ClaimResponse)

  :<|> Capture "claimId" Text
       :> Header "X-CSRF-Token" Text
       :> ReqBody '[JSON] UpdateClaimRequest
       :> Put '[JSON] (ApiResponse ClaimResponse)

  :<|> Capture "claimId" Text
       :> "submit"
       :> Header "X-CSRF-Token" Text
       :> Post '[JSON] (ApiResponse ClaimResponse)

  :<|> Capture "claimId" Text
       :> Header "X-CSRF-Token" Text
       :> Delete '[JSON] (ApiResponse ())
  )

-- | Evidence upload/download endpoints
type EvidenceAPI = "evidence" :>
  (    Capture "claimId" Text
       :> Header "X-CSRF-Token" Text
       :> Get '[JSON] (ApiResponse [Evidence])

  :<|> Capture "claimId" Text
       :> "upload"
       :> Header "X-CSRF-Token" Text
       :> Header "Content-Type" Text
       :> ReqBody '[OctetStream] FileContent
       :> Post '[JSON] (ApiResponse Evidence)

  :<|> Capture "evidenceId" Text
       :> Header "X-CSRF-Token" Text
       :> Get '[OctetStream] FileContent

  :<|> Capture "evidenceId" Text
       :> Header "X-CSRF-Token" Text
       :> Delete '[JSON] (ApiResponse ())
  )

-- | Admin endpoints (staff/admin only)
type AdminAPI = "admin" :>
  (    "users"
       :> Header "X-CSRF-Token" Text
       :> Get '[JSON] (ApiResponse (PaginatedResponse UserPublic))

  :<|> "users" :> Capture "userId" Text
       :> Header "X-CSRF-Token" Text
       :> Get '[JSON] (ApiResponse UserPublic)

  :<|> "claims" :> "pending"
       :> Header "X-CSRF-Token" Text
       :> Get '[JSON] (ApiResponse (PaginatedResponse ClaimSummary))

  :<|> "claims" :> Capture "claimId" Text :> "review"
       :> Header "X-CSRF-Token" Text
       :> ReqBody '[JSON] ReviewClaimRequest
       :> Post '[JSON] (ApiResponse Claim)

  :<|> "audit"
       :> Header "X-CSRF-Token" Text
       :> QueryParam "from" Text
       :> QueryParam "to" Text
       :> QueryParam "userId" Text
       :> QueryParam "action" Text
       :> Get '[JSON] (ApiResponse (PaginatedResponse AuditEntry))
  )

--------------------------------------------------------------------------------
-- Supporting Types
--------------------------------------------------------------------------------

-- | Health check response
data HealthStatus = HealthStatus
  { healthStatus  :: !Text
  , healthVersion :: !Text
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | CSRF token response
newtype CsrfToken = CsrfToken { csrfToken :: Text }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | File content wrapper
newtype FileContent = FileContent { unFileContent :: ByteString }
  deriving stock (Show, Eq)

instance MimeRender OctetStream FileContent where
  mimeRender _ = fromStrict . unFileContent

instance MimeUnrender OctetStream FileContent where
  mimeUnrender _ = Right . FileContent . toStrict

-- | Review claim request (staff/admin)
data ReviewClaimRequest = ReviewClaimRequest
  { reviewAction :: !ReviewAction
  , reviewNotes  :: !(Maybe Text)
  } deriving stock (Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data ReviewAction
  = ReviewApprove
  | ReviewDeny
  | ReviewRequestInfo
  deriving stock (Show, Eq, Generic, Enum, Bounded)
  deriving anyclass (FromJSON, ToJSON)

-- | Audit log entry (for admin view)
data AuditEntry = AuditEntry
  { auditTimestamp    :: !UTCTime
  , auditUserId       :: !(Maybe Text)
  , auditAction       :: !Text
  , auditResourceType :: !Text
  , auditResourceId   :: !(Maybe Text)
  , auditIpAddress    :: !Text
  , auditRequestId    :: !Text
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (FromJSON, ToJSON)

--------------------------------------------------------------------------------
-- Imports for instances
--------------------------------------------------------------------------------

import Data.Aeson (FromJSON, ToJSON)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (fromStrict, toStrict)
import Data.Time (UTCTime, getCurrentTime)
import Data.UUID.V4 (nextRandom)
import GHC.Generics (Generic)
import Web.FormUrlEncoded (FromForm, parseUnique)
import Control.Monad.IO.Class (liftIO)

--------------------------------------------------------------------------------
-- Server Implementation
--------------------------------------------------------------------------------

-- | API proxy
api :: Proxy API
api = Proxy

-- | Full API proxy
fullApi :: Proxy FullAPI
fullApi = Proxy

-- | JSON API server
server :: AppEnv -> Server API
server env =
       healthServer
  :<|> authServer env
  :<|> claimsServer env
  :<|> evidenceServer env
  :<|> adminServer env

-- | Full server with pages and static files
fullServer :: AppEnv -> FilePath -> Server FullAPI
fullServer env staticDir =
       pagesServer env
  :<|> serveDirectoryWebApp staticDir
  :<|> server env

--------------------------------------------------------------------------------
-- Page Handlers
--------------------------------------------------------------------------------

pagesServer :: AppEnv -> Server PagesAPI
pagesServer env =
       pure loginPage                        -- /
  :<|> pure loginPage                        -- /login
  :<|> dashboardHandler env                  -- /dashboard
  :<|> claimsListHandler env                 -- /claims
  :<|> newClaimHandler env                   -- /claims/new
  :<|> loginFormHandler env                  -- POST /auth/login

dashboardHandler :: AppEnv -> Handler (Html ())
dashboardHandler env = do
  -- TODO: Get user from session cookie
  pure $ dashboardPage "Demo User" 5 2 3

claimsListHandler :: AppEnv -> Handler (Html ())
claimsListHandler env = do
  -- TODO: Get claims from database for current user
  let rows = [ claimRow "abc123" "injury" "submitted" "2024-01-15"
             , claimRow "def456" "medical" "draft" "2024-01-14"
             ]
  pure $ claimsListPage "Demo User" (claimsTable rows)

newClaimHandler :: AppEnv -> Handler (Html ())
newClaimHandler env = pure $ newClaimPage "Demo User"

-- | Handle login form submission (HTMX)
loginFormHandler :: AppEnv -> LoginForm -> Handler (Headers '[Header "HX-Redirect" Text, Header "Set-Cookie" Text] (Html ()))
loginFormHandler env form = do
  let pool = envDbPool env
      config = envConfig env
      sessionConfig = configSession config
      email = formEmail form
      password = formPassword form

  -- Look up user by email
  mUser <- liftIO $ runSqlPool (getBy (UniqueUserEmail email)) pool

  case mUser of
    Nothing -> do
      -- User not found - return error without revealing which field is wrong
      throwError err401 { errBody = "Invalid email or password" }

    Just (Entity userId user) -> do
      -- Check if account is locked
      now <- liftIO getCurrentTime
      case userLockedUntil user of
        Just lockTime | lockTime > now ->
          throwError err401 { errBody = "Account is locked. Please try again later." }
        _ -> pure ()

      -- Check if account is active
      if not (userIsActive user)
        then throwError err401 { errBody = "Account is deactivated" }
        else do
          -- Verify password
          let pwHash = PasswordHash (userPasswordHash user)
          valid <- liftIO $ verifyPassword (configSecurity config) password pwHash

          if not valid
            then do
              -- Increment failed login attempts
              liftIO $ runSqlPool (update userId [UserFailedLoginAttempts +=. 1]) pool

              -- Lock account if too many attempts (5 attempts)
              let attempts = userFailedLoginAttempts user + 1
              if attempts >= 5
                then do
                  -- Lock for 15 minutes
                  let lockUntil = addUTCTime 900 now
                  liftIO $ runSqlPool (update userId [UserLockedUntil =. Just lockUntil]) pool
                  throwError err401 { errBody = "Account locked due to too many failed attempts" }
                else
                  throwError err401 { errBody = "Invalid email or password" }
            else do
              -- Login successful!

              -- Reset failed login attempts
              liftIO $ runSqlPool (update userId
                [ UserFailedLoginAttempts =. 0
                , UserLockedUntil =. Nothing
                , UserLastLoginAt =. Just now
                ]) pool

              -- Create session
              (sessionToken, _csrfToken) <- liftIO $
                createSession pool
                  sessionConfig
                  userId
                  (userRole user)
                  "127.0.0.1"  -- TODO: Get from request
                  "User-Agent" -- TODO: Get from request

              -- Build session cookie
              let cookieName = sessionCookieName sessionConfig
                  cookieValue = unSessionToken sessionToken
                  -- Build Set-Cookie header value
                  -- Format: name=value; HttpOnly; Secure; SameSite=Strict; Path=/; Max-Age=28800
                  cookieHeader = cookieName <> "=" <> cookieValue
                    <> "; HttpOnly"
                    <> (if sessionCookieSecure sessionConfig then "; Secure" else "")
                    <> "; SameSite=" <> sessionCookieSameSite sessionConfig
                    <> "; Path=/"
                    <> "; Max-Age=" <> T.pack (show (sessionAbsoluteTimeoutSeconds sessionConfig))

              -- Redirect to dashboard with session cookie
              pure $ addHeader "/dashboard" $ addHeader cookieHeader (pure () :: Html ())

  where
    addUTCTime :: NominalDiffTime -> UTCTime -> UTCTime
    addUTCTime = Data.Time.addUTCTime

--------------------------------------------------------------------------------
-- Health Server
--------------------------------------------------------------------------------

healthServer :: Server HealthAPI
healthServer = healthCheck :<|> readyCheck
  where
    healthCheck = pure $ HealthStatus "ok" "0.1.0"
    readyCheck = pure $ HealthStatus "ready" "0.1.0"

--------------------------------------------------------------------------------
-- Auth Server
--------------------------------------------------------------------------------

authServer :: AppEnv -> Server AuthAPI
authServer env =
       loginHandler env
  :<|> logoutHandler env
  :<|> mfaHandler env
  :<|> sessionHandler env
  :<|> keepaliveHandler env
  :<|> csrfHandler env

-- | JSON login handler
loginHandler :: AppEnv -> LoginRequest -> Handler (ApiResponse LoginResponse)
loginHandler env req = do
  let pool = envDbPool env
      config = envConfig env
      email = loginEmail req
      password = loginPassword req

  requestId <- liftIO generateRequestId

  -- Look up user by email
  mUser <- liftIO $ runSqlPool (getBy (UniqueUserEmail email)) pool

  case mUser of
    Nothing ->
      pure $ ApiResponse Nothing requestId False

    Just (Entity userId user) -> do
      now <- liftIO getCurrentTime

      -- Verify password
      let pwHash = PasswordHash (userPasswordHash user)
      valid <- liftIO $ verifyPassword (configSecurity config) password pwHash

      if not valid
        then pure $ ApiResponse Nothing requestId False
        else do
          -- Create session
          (sessionToken, csrf) <- liftIO $
            createSession pool
              (configSession config)
              userId
              (userRole user)
              "127.0.0.1"
              "User-Agent"

          pure $ ApiResponse
            (Just LoginResponse
              { loginUser = UserPublic
                  { pubUserId = userId
                  , pubUserRole = userRole user
                  , pubMfaEnabled = userMfaEnabled user
                  }
              , loginSessionId = unSessionToken sessionToken
              , loginRequiresMfa = userMfaEnabled user
              , loginCsrfToken = csrf
              })
            requestId
            True

logoutHandler :: AppEnv -> Maybe Text -> LogoutRequest -> Handler (ApiResponse ())
logoutHandler env mCsrf req = do
  -- TODO: Get session token from cookie
  -- TODO: Validate CSRF token
  -- invalidateSession pool sessionToken
  requestId <- liftIO generateRequestId
  pure $ ApiResponse (Just ()) requestId True

mfaHandler :: AppEnv -> MfaResponse -> Handler (ApiResponse LoginResponse)
mfaHandler env mfaResp = throwError err501

sessionHandler :: AppEnv -> Maybe Text -> Handler (ApiResponse SessionInfo)
sessionHandler env mCsrf = do
  -- TODO: Validate session from cookie and return info
  requestId <- liftIO generateRequestId
  -- For now, return placeholder - will implement cookie validation later
  throwError err401 { errBody = "Session validation not implemented" }

keepaliveHandler :: AppEnv -> Maybe Text -> Handler (ApiResponse SessionInfo)
keepaliveHandler env mCsrf = sessionHandler env mCsrf

csrfHandler :: AppEnv -> Handler (ApiResponse CsrfToken)
csrfHandler env = do
  requestId <- liftIO generateRequestId
  csrf <- liftIO generateCsrfToken
  pure $ ApiResponse (Just (CsrfToken csrf)) requestId True

--------------------------------------------------------------------------------
-- Claims Server
--------------------------------------------------------------------------------

claimsServer :: AppEnv -> Server ClaimsAPI
claimsServer env = listClaimsHandler env
              :<|> createClaimHandler env
              :<|> getClaimHandler env
              :<|> updateClaimHandler env
              :<|> submitClaimHandler env
              :<|> deleteClaimHandler env

-- | List claims for current user
listClaimsHandler :: AppEnv -> Maybe Text -> Handler (ApiResponse (PaginatedResponse ClaimSummary))
listClaimsHandler env _mCsrf = do
  let pool = envDbPool env
  requestId <- liftIO generateRequestId

  -- TODO: Get userId from session (for now, return placeholder)
  -- In production, extract session from cookie, validate, get userId

  -- For demo, list all claims (in production, filter by userId)
  claims <- liftIO $ runSqlPool (selectList [] [Desc ClaimCreatedAt, LimitTo 50]) pool

  -- Check if there's any evidence for each claim
  let summaries = map (\(Entity cId c) -> ClaimSummary
        { summaryId = cId
        , summaryStatus = claimStatus c
        , summaryCreatedAt = claimCreatedAt c
        , summaryUpdatedAt = claimUpdatedAt c
        , summaryHasEvidence = False  -- TODO: Check evidence table
        }) claims

  pure $ ApiResponse
    (Just PaginatedResponse
      { pageData = summaries
      , pageTotal = length summaries
      , pageNumber = 1
      , pageSize = 50
      , pageHasMore = False
      })
    requestId
    True

-- | Create a new claim
createClaimHandler :: AppEnv -> Maybe Text -> CreateClaimRequest -> Handler (ApiResponse ClaimResponse)
createClaimHandler env _mCsrf req = do
  let pool = envDbPool env
  requestId <- liftIO generateRequestId
  now <- liftIO getCurrentTime

  -- TODO: Get userId from session
  -- For demo, we'll use a placeholder userId (this will fail in real use)
  -- In production: validate session -> get userId

  -- For now, return error since we can't create without a real user
  throwError err401 { errBody = "Session validation required for claim creation" }

-- | Get a single claim by ID
getClaimHandler :: AppEnv -> Text -> Maybe Text -> Handler (ApiResponse ClaimResponse)
getClaimHandler env claimIdText _mCsrf = do
  let pool = envDbPool env
  requestId <- liftIO generateRequestId

  -- Parse claim ID
  case readMaybe (T.unpack claimIdText) of
    Nothing -> throwError err400 { errBody = "Invalid claim ID" }
    Just claimIdInt -> do
      let claimId = toSqlKey claimIdInt :: ClaimId

      -- Fetch claim from database
      mClaim <- liftIO $ runSqlPool (get claimId) pool

      case mClaim of
        Nothing -> throwError err404 { errBody = "Claim not found" }
        Just claim -> do
          -- TODO: Check ownership (claim.userId == session.userId)
          -- TODO: Decrypt PHI fields

          -- For now, return with placeholder decrypted values
          pure $ ApiResponse
            (Just ClaimResponse
              { claimRespId = claimId
              , claimRespUserId = claimUserId claim
              , claimRespStatus = claimStatus claim
              , claimRespDescription = "[Encrypted - decryption not implemented]"
              , claimRespLocation = Nothing
              , claimRespIncidentDate = claimIncidentDate claim
              , claimRespCreatedAt = claimCreatedAt claim
              , claimRespUpdatedAt = claimUpdatedAt claim
              , claimRespSubmittedAt = claimSubmittedAt claim
              })
            requestId
            True

-- | Update an existing claim
updateClaimHandler :: AppEnv -> Text -> Maybe Text -> UpdateClaimRequest -> Handler (ApiResponse ClaimResponse)
updateClaimHandler env claimIdText _mCsrf req = do
  requestId <- liftIO generateRequestId
  -- TODO: Implement update logic
  throwError err501 { errBody = "Update not implemented" }

-- | Submit a claim for review
submitClaimHandler :: AppEnv -> Text -> Maybe Text -> Handler (ApiResponse ClaimResponse)
submitClaimHandler env claimIdText _mCsrf = do
  let pool = envDbPool env
  requestId <- liftIO generateRequestId
  now <- liftIO getCurrentTime

  case readMaybe (T.unpack claimIdText) of
    Nothing -> throwError err400 { errBody = "Invalid claim ID" }
    Just claimIdInt -> do
      let claimId = toSqlKey claimIdInt :: ClaimId

      -- Update status to submitted
      liftIO $ runSqlPool (update claimId
        [ ClaimStatus =. StatusSubmitted
        , ClaimSubmittedAt =. Just now
        , ClaimUpdatedAt =. now
        ]) pool

      -- Fetch updated claim
      mClaim <- liftIO $ runSqlPool (get claimId) pool
      case mClaim of
        Nothing -> throwError err404 { errBody = "Claim not found" }
        Just claim ->
          pure $ ApiResponse
            (Just ClaimResponse
              { claimRespId = claimId
              , claimRespUserId = claimUserId claim
              , claimRespStatus = claimStatus claim
              , claimRespDescription = "[Encrypted]"
              , claimRespLocation = Nothing
              , claimRespIncidentDate = claimIncidentDate claim
              , claimRespCreatedAt = claimCreatedAt claim
              , claimRespUpdatedAt = claimUpdatedAt claim
              , claimRespSubmittedAt = claimSubmittedAt claim
              })
            requestId
            True

-- | Delete a draft claim
deleteClaimHandler :: AppEnv -> Text -> Maybe Text -> Handler (ApiResponse ())
deleteClaimHandler env claimIdText _mCsrf = do
  let pool = envDbPool env
  requestId <- liftIO generateRequestId

  case readMaybe (T.unpack claimIdText) of
    Nothing -> throwError err400 { errBody = "Invalid claim ID" }
    Just claimIdInt -> do
      let claimId = toSqlKey claimIdInt :: ClaimId

      -- Check if claim exists and is in draft status
      mClaim <- liftIO $ runSqlPool (get claimId) pool
      case mClaim of
        Nothing -> throwError err404 { errBody = "Claim not found" }
        Just claim ->
          if claimStatus claim /= StatusDraft
            then throwError err403 { errBody = "Can only delete draft claims" }
            else do
              -- Delete the claim
              liftIO $ runSqlPool (delete claimId) pool
              pure $ ApiResponse (Just ()) requestId True

evidenceServer :: AppEnv -> Server EvidenceAPI
evidenceServer env = listEvidence :<|> uploadEvidence :<|> downloadEvidence :<|> deleteEvidence
  where
    listEvidence _ _ = throwError err501
    uploadEvidence _ _ _ _ = throwError err501
    downloadEvidence _ _ = throwError err501
    deleteEvidence _ _ = throwError err501

adminServer :: AppEnv -> Server AdminAPI
adminServer env = listUsers :<|> getUser :<|> pendingClaims :<|> reviewClaim :<|> auditLog
  where
    listUsers _ = throwError err501
    getUser _ _ = throwError err501
    pendingClaims _ = throwError err501
    reviewClaim _ _ _ = throwError err501
    auditLog _ _ _ _ _ = throwError err501

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

generateRequestId :: IO Text
generateRequestId = T.pack . show <$> nextRandom

--------------------------------------------------------------------------------
-- Additional imports
--------------------------------------------------------------------------------

import Data.Time (NominalDiffTime)
import qualified Data.Time
