module Audit.Log
  ( -- * Audit Logging
    logAuditEvent
  , AuditEvent(..)
  , AuditAction(..)
  , ResourceType(..)

    -- * Specialized Loggers
  , logLogin
  , logLogout
  , logLoginFailed
  , logPhiAccess
  , logPhiModification
  , logClaimSubmission
  , logClaimReview

    -- * Audit Query
  , queryAuditLog
  , AuditQuery(..)

    -- * Hash Chain
  , computeAuditHash
  , verifyAuditChain
  ) where

import Control.Monad.IO.Class (MonadIO, liftIO)
import Crypto.Hash (SHA256(..), hashWith, Digest)
import Data.Aeson (ToJSON, encode, object, (.=))
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, getCurrentTime)
import Data.UUID (UUID)
import qualified Data.UUID.V4 as UUID
import GHC.Generics (Generic)

--------------------------------------------------------------------------------
-- Audit Event Types
--------------------------------------------------------------------------------

-- | Audit event to be logged
data AuditEvent = AuditEvent
  { auditTimestamp    :: !UTCTime
  , auditUserId       :: !(Maybe Text)     -- Null for unauthenticated
  , auditSessionId    :: !(Maybe Text)
  , auditAction       :: !AuditAction
  , auditResourceType :: !ResourceType
  , auditResourceId   :: !(Maybe Text)
  , auditIpAddress    :: !Text
  , auditUserAgent    :: !Text
  , auditRequestId    :: !Text             -- Correlation ID
  , auditDetails      :: !(Maybe Text)     -- JSON details (no PHI values!)
  , auditPreviousHash :: !(Maybe ByteString)
  } deriving stock (Show, Eq, Generic)

-- | Types of auditable actions
data AuditAction
  = ActionLogin
  | ActionLogout
  | ActionLoginFailed
  | ActionMfaChallenge
  | ActionMfaSuccess
  | ActionMfaFailed
  | ActionPasswordChange
  | ActionPasswordReset
  | ActionSessionTimeout
  | ActionCreate
  | ActionRead
  | ActionUpdate
  | ActionDelete
  | ActionExport
  | ActionUpload
  | ActionDownload
  | ActionSubmit
  | ActionReview
  | ActionApprove
  | ActionDeny
  deriving stock (Show, Eq, Ord, Generic, Enum, Bounded)
  deriving anyclass (ToJSON)

-- | Resource types that can be audited
data ResourceType
  = ResourceUser
  | ResourceSession
  | ResourceClaim
  | ResourceEvidence
  | ResourceAuditLog
  | ResourceSystem
  deriving stock (Show, Eq, Ord, Generic, Enum, Bounded)
  deriving anyclass (ToJSON)

--------------------------------------------------------------------------------
-- Core Audit Logging
--------------------------------------------------------------------------------

-- | Log an audit event with hash chain integrity
logAuditEvent
  :: MonadIO m
  => AuditEvent
  -> m ()
logAuditEvent event = liftIO $ do
  -- Get the previous log entry's hash for chain integrity
  previousHash <- getLastAuditHash

  -- Compute hash for this entry
  let eventWithPrev = event { auditPreviousHash = previousHash }
      currentHash = computeAuditHash eventWithPrev

  -- Insert into audit log (append-only table)
  -- TODO: Insert into database with triggers preventing UPDATE/DELETE
  -- insertAuditLog eventWithPrev currentHash

  -- Also write to structured log file for SIEM
  writeStructuredLog eventWithPrev

  pure ()

-- | Get hash of last audit entry (for chain)
getLastAuditHash :: IO (Maybe ByteString)
getLastAuditHash = do
  -- TODO: Query latest audit log entry
  pure Nothing

-- | Write to structured JSON log for SIEM integration
writeStructuredLog :: AuditEvent -> IO ()
writeStructuredLog event = do
  let logEntry = object
        [ "timestamp" .= auditTimestamp event
        , "user_id" .= auditUserId event
        , "session_id" .= auditSessionId event
        , "action" .= show (auditAction event)
        , "resource_type" .= show (auditResourceType event)
        , "resource_id" .= auditResourceId event
        , "ip_address" .= auditIpAddress event
        , "user_agent" .= auditUserAgent event
        , "request_id" .= auditRequestId event
        , "details" .= auditDetails event
        ]
  -- TODO: Write to log file or send to log aggregation service
  pure ()

--------------------------------------------------------------------------------
-- Specialized Audit Loggers
--------------------------------------------------------------------------------

-- | Log successful login
logLogin
  :: MonadIO m
  => Text      -- ^ User ID
  -> Text      -- ^ Session ID
  -> Text      -- ^ IP address
  -> Text      -- ^ User agent
  -> m ()
logLogin userId sessionId ip ua = do
  requestId <- liftIO generateRequestId
  now <- liftIO getCurrentTime
  logAuditEvent AuditEvent
    { auditTimestamp = now
    , auditUserId = Just userId
    , auditSessionId = Just sessionId
    , auditAction = ActionLogin
    , auditResourceType = ResourceSession
    , auditResourceId = Just sessionId
    , auditIpAddress = ip
    , auditUserAgent = ua
    , auditRequestId = requestId
    , auditDetails = Nothing
    , auditPreviousHash = Nothing
    }

-- | Log logout
logLogout
  :: MonadIO m
  => Text      -- ^ User ID
  -> Text      -- ^ Session ID
  -> Text      -- ^ IP address
  -> Text      -- ^ Reason (user_initiated, timeout, security_event)
  -> m ()
logLogout userId sessionId ip reason = do
  requestId <- liftIO generateRequestId
  now <- liftIO getCurrentTime
  logAuditEvent AuditEvent
    { auditTimestamp = now
    , auditUserId = Just userId
    , auditSessionId = Just sessionId
    , auditAction = ActionLogout
    , auditResourceType = ResourceSession
    , auditResourceId = Just sessionId
    , auditIpAddress = ip
    , auditUserAgent = ""
    , auditRequestId = requestId
    , auditDetails = Just $ "{\"reason\":\"" <> reason <> "\"}"
    , auditPreviousHash = Nothing
    }

-- | Log failed login attempt
logLoginFailed
  :: MonadIO m
  => Text      -- ^ Attempted email
  -> Text      -- ^ IP address
  -> Text      -- ^ User agent
  -> Text      -- ^ Failure reason
  -> m ()
logLoginFailed email ip ua reason = do
  requestId <- liftIO generateRequestId
  now <- liftIO getCurrentTime
  logAuditEvent AuditEvent
    { auditTimestamp = now
    , auditUserId = Nothing
    , auditSessionId = Nothing
    , auditAction = ActionLoginFailed
    , auditResourceType = ResourceUser
    , auditResourceId = Nothing  -- Don't log email (could be PHI)
    , auditIpAddress = ip
    , auditUserAgent = ua
    , auditRequestId = requestId
    , auditDetails = Just $ "{\"reason\":\"" <> reason <> "\"}"
    , auditPreviousHash = Nothing
    }

-- | Log PHI access (read operation)
logPhiAccess
  :: MonadIO m
  => Text         -- ^ User ID
  -> Text         -- ^ Session ID
  -> ResourceType -- ^ What was accessed
  -> Text         -- ^ Resource ID
  -> Text         -- ^ IP address
  -> Text         -- ^ Request ID
  -> m ()
logPhiAccess userId sessionId resType resId ip requestId = do
  now <- liftIO getCurrentTime
  logAuditEvent AuditEvent
    { auditTimestamp = now
    , auditUserId = Just userId
    , auditSessionId = Just sessionId
    , auditAction = ActionRead
    , auditResourceType = resType
    , auditResourceId = Just resId
    , auditIpAddress = ip
    , auditUserAgent = ""
    , auditRequestId = requestId
    , auditDetails = Just "{\"contains_phi\":true}"
    , auditPreviousHash = Nothing
    }

-- | Log PHI modification
logPhiModification
  :: MonadIO m
  => Text         -- ^ User ID
  -> Text         -- ^ Session ID
  -> AuditAction  -- ^ Create/Update/Delete
  -> ResourceType
  -> Text         -- ^ Resource ID
  -> Text         -- ^ IP address
  -> Text         -- ^ Request ID
  -> Text         -- ^ Fields modified (names only, no values!)
  -> m ()
logPhiModification userId sessionId action resType resId ip requestId fields = do
  now <- liftIO getCurrentTime
  logAuditEvent AuditEvent
    { auditTimestamp = now
    , auditUserId = Just userId
    , auditSessionId = Just sessionId
    , auditAction = action
    , auditResourceType = resType
    , auditResourceId = Just resId
    , auditIpAddress = ip
    , auditUserAgent = ""
    , auditRequestId = requestId
    , auditDetails = Just $ "{\"fields_modified\":\"" <> fields <> "\",\"contains_phi\":true}"
    , auditPreviousHash = Nothing
    }

-- | Log claim submission
logClaimSubmission
  :: MonadIO m
  => Text  -- ^ User ID
  -> Text  -- ^ Session ID
  -> Text  -- ^ Claim ID
  -> Text  -- ^ IP address
  -> m ()
logClaimSubmission userId sessionId claimId ip = do
  requestId <- liftIO generateRequestId
  now <- liftIO getCurrentTime
  logAuditEvent AuditEvent
    { auditTimestamp = now
    , auditUserId = Just userId
    , auditSessionId = Just sessionId
    , auditAction = ActionSubmit
    , auditResourceType = ResourceClaim
    , auditResourceId = Just claimId
    , auditIpAddress = ip
    , auditUserAgent = ""
    , auditRequestId = requestId
    , auditDetails = Nothing
    , auditPreviousHash = Nothing
    }

-- | Log claim review action
logClaimReview
  :: MonadIO m
  => Text  -- ^ Reviewer user ID
  -> Text  -- ^ Session ID
  -> Text  -- ^ Claim ID
  -> Text  -- ^ Action (approve/deny/request_info)
  -> Text  -- ^ IP address
  -> m ()
logClaimReview reviewerId sessionId claimId action ip = do
  requestId <- liftIO generateRequestId
  now <- liftIO getCurrentTime
  let auditAction = case action of
        "approve" -> ActionApprove
        "deny" -> ActionDeny
        _ -> ActionReview
  logAuditEvent AuditEvent
    { auditTimestamp = now
    , auditUserId = Just reviewerId
    , auditSessionId = Just sessionId
    , auditAction = auditAction
    , auditResourceType = ResourceClaim
    , auditResourceId = Just claimId
    , auditIpAddress = ip
    , auditUserAgent = ""
    , auditRequestId = requestId
    , auditDetails = Just $ "{\"review_action\":\"" <> action <> "\"}"
    , auditPreviousHash = Nothing
    }

--------------------------------------------------------------------------------
-- Audit Query
--------------------------------------------------------------------------------

-- | Query parameters for audit log search
data AuditQuery = AuditQuery
  { queryFromTime     :: !(Maybe UTCTime)
  , queryToTime       :: !(Maybe UTCTime)
  , queryUserId       :: !(Maybe Text)
  , queryAction       :: !(Maybe AuditAction)
  , queryResourceType :: !(Maybe ResourceType)
  , queryResourceId   :: !(Maybe Text)
  , queryLimit        :: !Int
  , queryOffset       :: !Int
  } deriving stock (Show, Eq, Generic)

-- | Query audit log (admin only)
queryAuditLog
  :: MonadIO m
  => AuditQuery
  -> m [AuditEvent]
queryAuditLog query = liftIO $ do
  -- TODO: Execute parameterized query against audit log table
  pure []

--------------------------------------------------------------------------------
-- Hash Chain Integrity
--------------------------------------------------------------------------------

-- | Compute hash for audit entry (for tamper detection)
computeAuditHash :: AuditEvent -> ByteString
computeAuditHash event =
  let payload = LBS.toStrict $ encode $ object
        [ "timestamp" .= auditTimestamp event
        , "user_id" .= auditUserId event
        , "session_id" .= auditSessionId event
        , "action" .= show (auditAction event)
        , "resource_type" .= show (auditResourceType event)
        , "resource_id" .= auditResourceId event
        , "ip_address" .= auditIpAddress event
        , "request_id" .= auditRequestId event
        , "details" .= auditDetails event
        , "previous_hash" .= auditPreviousHash event
        ]
  in convert (hashWith SHA256 payload)

-- | Verify audit log chain integrity
verifyAuditChain
  :: MonadIO m
  => m Bool
verifyAuditChain = liftIO $ do
  -- TODO: Iterate through audit log and verify hash chain
  -- Each entry's previousHash should match prior entry's currentHash
  pure True

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

-- | Generate a request ID for correlation
generateRequestId :: IO Text
generateRequestId = do
  uuid <- UUID.nextRandom
  pure $ T.pack $ show uuid

--------------------------------------------------------------------------------
-- Imports
--------------------------------------------------------------------------------

import Data.Aeson (ToJSON(..))
