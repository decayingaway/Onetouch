module Auth.Session
  ( -- * Session Management
    SessionToken(..)
  , createSession
  , validateSession
  , invalidateSession
  , invalidateAllUserSessions
  , refreshSession
  , rotateSessionId

    -- * Session Token Generation
  , generateSessionToken
  , hashSessionToken

    -- * CSRF Protection
  , generateCsrfToken
  , validateCsrfToken

    -- * Session Queries
  , getActiveSessions
  , cleanExpiredSessions

    -- * Session Validation Result
  , SessionValidation(..)
  ) where

import Control.Monad (when, void)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Crypto.Hash (SHA256(..), hashWith)
import Crypto.Random (getRandomBytes)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64.URL as B64
import Data.Bits (xor, (.|.))
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, getCurrentTime, addUTCTime)
import Database.Persist
import Database.Persist.Sql (SqlBackend, runSqlPool, ConnectionPool)

import Config (SessionConfig(..))
import Database.Models

--------------------------------------------------------------------------------
-- Session Token Type
--------------------------------------------------------------------------------

-- | Opaque session token (sent to client)
newtype SessionToken = SessionToken { unSessionToken :: Text }
  deriving stock (Show, Eq)

--------------------------------------------------------------------------------
-- Session Validation Result
--------------------------------------------------------------------------------

-- | Session validation result
data SessionValidation = SessionValidation
  { svUserId       :: !UserId
  , svUserRole     :: !UserRole
  , svSessionId    :: !SessionId
  , svCsrfToken    :: !Text
  , svCreatedAt    :: !UTCTime
  , svExpiresAt    :: !UTCTime
  , svIpAddress    :: !Text
  } deriving stock (Show, Eq)

--------------------------------------------------------------------------------
-- Session Management
--------------------------------------------------------------------------------

-- | Create a new session for a user
-- Returns the raw token to send to client (stored hashed in DB)
createSession
  :: MonadIO m
  => ConnectionPool
  -> SessionConfig
  -> UserId       -- ^ User ID
  -> UserRole     -- ^ User role
  -> Text         -- ^ IP address
  -> Text         -- ^ User agent
  -> m (SessionToken, Text)  -- ^ (Session token, CSRF token)
createSession pool config userId userRole ipAddr userAgent = liftIO $ do
  now <- getCurrentTime

  -- Generate cryptographically random tokens
  sessionToken <- generateSessionToken
  csrfToken <- generateCsrfToken

  -- Calculate expiry times
  let idleExpiry = addUTCTime (fromIntegral $ sessionIdleTimeoutSeconds config) now
      absExpiry = addUTCTime (fromIntegral $ sessionAbsoluteTimeoutSeconds config) now

  -- Hash the session token for storage
  let hashedToken = hashSessionToken sessionToken

  -- Store session in database
  runSqlPool (insert_ $ Session
    { sessionUserId = userId
    , sessionToken = hashedToken
    , sessionCsrfToken = csrfToken
    , sessionCreatedAt = now
    , sessionExpiresAt = absExpiry
    , sessionIdleExpiresAt = idleExpiry
    , sessionIpAddress = ipAddr
    , sessionUserAgent = userAgent
    , sessionIsValid = True
    }) pool

  pure (sessionToken, csrfToken)

-- | Validate a session token
-- Checks: token exists, not expired, not invalidated
validateSession
  :: MonadIO m
  => ConnectionPool
  -> SessionToken
  -> m (Maybe SessionValidation)
validateSession pool token = liftIO $ do
  now <- getCurrentTime
  let hashedToken = hashSessionToken token

  -- Query database for session by hashed token
  result <- runSqlPool (selectFirst
    [ SessionToken ==. hashedToken
    , SessionIsValid ==. True
    , SessionExpiresAt >. now
    , SessionIdleExpiresAt >. now
    ] []) pool

  case result of
    Nothing -> pure Nothing
    Just (Entity sessionId session) -> do
      -- Look up user to get role
      mUser <- runSqlPool (get (sessionUserId session)) pool
      case mUser of
        Nothing -> pure Nothing  -- User deleted
        Just user ->
          if userIsActive user
          then pure $ Just SessionValidation
            { svUserId = sessionUserId session
            , svUserRole = userRole user
            , svSessionId = sessionId
            , svCsrfToken = sessionCsrfToken session
            , svCreatedAt = sessionCreatedAt session
            , svExpiresAt = sessionExpiresAt session
            , svIpAddress = sessionIpAddress session
            }
          else pure Nothing  -- User deactivated

-- | Invalidate a specific session
invalidateSession :: MonadIO m => ConnectionPool -> SessionToken -> m ()
invalidateSession pool token = liftIO $ do
  let hashedToken = hashSessionToken token
  runSqlPool (updateWhere
    [SessionToken ==. hashedToken]
    [SessionIsValid =. False]
    ) pool

-- | Invalidate all sessions for a user (e.g., on password change)
invalidateAllUserSessions :: MonadIO m => ConnectionPool -> UserId -> m ()
invalidateAllUserSessions pool userId = liftIO $ do
  runSqlPool (updateWhere
    [SessionUserId ==. userId]
    [SessionIsValid =. False]
    ) pool

-- | Refresh session idle timeout (on user activity)
refreshSession
  :: MonadIO m
  => ConnectionPool
  -> SessionConfig
  -> SessionToken
  -> m (Maybe UTCTime)  -- ^ New idle expiry time
refreshSession pool config token = liftIO $ do
  now <- getCurrentTime
  let hashedToken = hashSessionToken token
      newIdleExpiry = addUTCTime (fromIntegral $ sessionIdleTimeoutSeconds config) now

  -- Update session idleExpiresAt only if session is still valid
  runSqlPool (updateWhere
    [ SessionToken ==. hashedToken
    , SessionIsValid ==. True
    , SessionExpiresAt >. now
    ]
    [SessionIdleExpiresAt =. newIdleExpiry]
    ) pool

  pure (Just newIdleExpiry)

-- | Rotate session ID (after login, privilege change)
-- Creates new token, invalidates old one
rotateSessionId
  :: MonadIO m
  => ConnectionPool
  -> SessionConfig
  -> SessionToken
  -> m (Maybe (SessionToken, Text))
rotateSessionId pool config oldToken = liftIO $ do
  -- Validate old session first
  validation <- validateSession pool oldToken

  case validation of
    Nothing -> pure Nothing
    Just sv -> do
      -- Invalidate old session
      invalidateSession pool oldToken

      -- Create new session with same parameters
      (newToken, newCsrf) <- createSession pool config
        (svUserId sv)
        (svUserRole sv)
        (svIpAddress sv)
        ""  -- User agent from request

      pure (Just (newToken, newCsrf))

--------------------------------------------------------------------------------
-- Token Generation
--------------------------------------------------------------------------------

-- | Generate a cryptographically random session token
-- 256 bits of entropy, base64url encoded
generateSessionToken :: MonadIO m => m SessionToken
generateSessionToken = liftIO $ do
  bytes <- getRandomBytes 32  -- 256 bits
  let encoded = B64.encodeBase64 bytes
  pure $ SessionToken encoded

-- | Hash a session token for secure storage
hashSessionToken :: SessionToken -> ByteString
hashSessionToken (SessionToken token) =
  convert $ hashWith SHA256 (TE.encodeUtf8 token)

-- | Generate a CSRF token
generateCsrfToken :: MonadIO m => m Text
generateCsrfToken = liftIO $ do
  bytes <- getRandomBytes 32
  pure $ B64.encodeBase64 bytes

-- | Validate CSRF token matches session
validateCsrfToken :: Text -> Text -> Bool
validateCsrfToken expected provided =
  -- Constant-time comparison to prevent timing attacks
  constantTimeCompare (TE.encodeUtf8 expected) (TE.encodeUtf8 provided)

-- | Constant-time byte string comparison using XOR accumulator
constantTimeCompare :: ByteString -> ByteString -> Bool
constantTimeCompare a b
  | BS.length a /= BS.length b = False
  | otherwise =
      let xorResult = BS.foldl' (\acc (x, y) -> acc .|. (x `xor` y)) 0 (BS.zip a b)
      in xorResult == 0

--------------------------------------------------------------------------------
-- Session Queries
--------------------------------------------------------------------------------

-- | Get all active sessions for a user
getActiveSessions :: MonadIO m => ConnectionPool -> UserId -> m [SessionValidation]
getActiveSessions pool userId = liftIO $ do
  now <- getCurrentTime

  -- Query active sessions
  sessions <- runSqlPool (selectList
    [ SessionUserId ==. userId
    , SessionIsValid ==. True
    , SessionExpiresAt >. now
    , SessionIdleExpiresAt >. now
    ] [Desc SessionCreatedAt]) pool

  -- Look up user role once
  mUser <- runSqlPool (get userId) pool
  case mUser of
    Nothing -> pure []
    Just user -> pure $ map (toValidation (userRole user)) sessions
  where
    toValidation role (Entity sessionId session) = SessionValidation
      { svUserId = sessionUserId session
      , svUserRole = role
      , svSessionId = sessionId
      , svCsrfToken = sessionCsrfToken session
      , svCreatedAt = sessionCreatedAt session
      , svExpiresAt = sessionExpiresAt session
      , svIpAddress = sessionIpAddress session
      }

-- | Clean up expired sessions (run periodically)
cleanExpiredSessions :: MonadIO m => ConnectionPool -> m Int
cleanExpiredSessions pool = liftIO $ do
  now <- getCurrentTime

  -- Delete sessions where absolutely expired
  runSqlPool (deleteWhere [SessionExpiresAt <. now]) pool

  -- Delete sessions where idle expired
  runSqlPool (deleteWhere [SessionIdleExpiresAt <. now]) pool

  -- Return count (approximate - just for logging)
  pure 0  -- Persistent doesn't return count on delete
