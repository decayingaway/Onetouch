{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE DeriveAnyClass #-}

module Database.Models
  ( -- * Entity IDs
    UserId
  , ClaimId
  , EvidenceId
  , SessionId
  , AuditLogId
  , PasswordHistoryId

    -- * Entities
  , User(..)
  , Claim(..)
  , Evidence(..)
  , Session(..)
  , AuditLog(..)
  , PasswordHistory(..)

    -- * Enums
  , UserRole(..)
  , ClaimStatus(..)
  , EvidenceType(..)
  , AuditAction(..)

    -- * Entity Definitions
  , EntityField(..)
  , Unique(..)
  , migrateAll
  ) where

import Data.Aeson (FromJSON(..), ToJSON(..), Value(..), withScientific)
import Data.ByteString (ByteString)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist (Key, toSqlKey, fromSqlKey)
import Database.Persist.TH
import GHC.Generics (Generic)

-- Share enum definitions for Persistent
share [mkPersist sqlSettings, mkMigrate "migrateAll"] [persistLowerCase|

-- User roles for RBAC
UserRole
  RoleClaimant
  RoleStaff
  RoleAdmin
  deriving Show Eq Ord Generic

-- Claim lifecycle status
ClaimStatus
  StatusDraft
  StatusSubmitted
  StatusUnderReview
  StatusApproved
  StatusDenied
  StatusPaid
  StatusClosed
  deriving Show Eq Ord Generic

-- Evidence types
EvidenceType
  EvidenceIdDocument
  EvidencePhoto
  EvidenceVoiceRecording
  EvidenceDocument
  deriving Show Eq Ord Generic

-- Audit action types
AuditAction
  ActionLogin
  ActionLogout
  ActionLoginFailed
  ActionMfaChallenge
  ActionMfaSuccess
  ActionMfaFailed
  ActionCreate
  ActionRead
  ActionUpdate
  ActionDelete
  ActionExport
  ActionUpload
  ActionDownload
  deriving Show Eq Ord Generic

-- Users table
User
  email Text
  passwordHash ByteString
  fullNameEncrypted ByteString      -- Encrypted PHI
  role UserRole
  mfaEnabled Bool default=False
  mfaSecret ByteString Maybe        -- Encrypted TOTP secret
  createdAt UTCTime
  lastLoginAt UTCTime Maybe
  isActive Bool default=True
  failedLoginAttempts Int default=0
  lockedUntil UTCTime Maybe
  UniqueUserEmail email
  deriving Show Eq Generic

-- Password history (prevent reuse)
PasswordHistory
  userId UserId
  passwordHash ByteString
  createdAt UTCTime
  deriving Show Eq Generic

-- Sessions table
Session
  userId UserId
  token ByteString                  -- Hashed session token
  csrfToken Text
  createdAt UTCTime
  expiresAt UTCTime
  idleExpiresAt UTCTime
  ipAddress Text
  userAgent Text
  isValid Bool default=True
  deriving Show Eq Generic

-- Claims table
Claim
  userId UserId
  status ClaimStatus
  descriptionEncrypted ByteString   -- Encrypted PHI
  locationEncrypted ByteString Maybe -- Encrypted PHI (geo coords)
  incidentDate UTCTime Maybe
  createdAt UTCTime
  updatedAt UTCTime
  submittedAt UTCTime Maybe
  reviewedBy UserId Maybe
  reviewedAt UTCTime Maybe
  reviewNotesEncrypted ByteString Maybe -- Encrypted
  encryptionKeyId Text               -- Key version for rotation
  deriving Show Eq Generic

-- Evidence/attachments table
Evidence
  claimId ClaimId
  evidenceType EvidenceType
  originalFilename Text             -- Sanitized original name
  storedFilename Text               -- Random UUID filename
  mimeType Text
  sizeBytes Int
  checksumSha256 ByteString
  uploadedAt UTCTime
  encryptionKeyId Text              -- Key version for file encryption
  isScanned Bool default=False      -- Virus scanned
  scanResult Text Maybe             -- Scan result if any
  deriving Show Eq Generic

-- Audit log table (append-only, immutable)
AuditLog
  timestamp UTCTime
  userId UserId Maybe               -- Null for unauthenticated actions
  sessionId SessionId Maybe
  action AuditAction
  resourceType Text                 -- "user", "claim", "evidence", etc.
  resourceId Text Maybe             -- ID of affected resource
  ipAddress Text
  userAgent Text
  requestId Text                    -- Correlation ID
  details Text Maybe                -- JSON details (no PHI values)
  previousHash ByteString Maybe     -- Hash chain for tamper detection
  currentHash ByteString            -- Hash of this entry
  deriving Show Eq Generic

|]

--------------------------------------------------------------------------------
-- JSON instances for enums (needed for API responses)
--------------------------------------------------------------------------------

instance FromJSON UserRole
instance ToJSON UserRole

instance FromJSON ClaimStatus
instance ToJSON ClaimStatus

instance FromJSON EvidenceType
instance ToJSON EvidenceType

instance FromJSON AuditAction
instance ToJSON AuditAction

--------------------------------------------------------------------------------
-- JSON instances for entity IDs (Persistent Key types)
-- These use the default Int64-based keys from SQLite/PostgreSQL
--------------------------------------------------------------------------------

-- Helper to make Key types JSON-serializable
-- They serialize as numbers (their Int64 ID value)

instance ToJSON (Key User) where
  toJSON = toJSON . fromSqlKey

instance FromJSON (Key User) where
  parseJSON = withScientific "UserId" $ \n ->
    case toBoundedInteger n of
      Just i -> pure (toSqlKey i)
      Nothing -> fail "Invalid UserId"

instance ToJSON (Key Claim) where
  toJSON = toJSON . fromSqlKey

instance FromJSON (Key Claim) where
  parseJSON = withScientific "ClaimId" $ \n ->
    case toBoundedInteger n of
      Just i -> pure (toSqlKey i)
      Nothing -> fail "Invalid ClaimId"

instance ToJSON (Key Evidence) where
  toJSON = toJSON . fromSqlKey

instance FromJSON (Key Evidence) where
  parseJSON = withScientific "EvidenceId" $ \n ->
    case toBoundedInteger n of
      Just i -> pure (toSqlKey i)
      Nothing -> fail "Invalid EvidenceId"

instance ToJSON (Key Session) where
  toJSON = toJSON . fromSqlKey

instance FromJSON (Key Session) where
  parseJSON = withScientific "SessionId" $ \n ->
    case toBoundedInteger n of
      Just i -> pure (toSqlKey i)
      Nothing -> fail "Invalid SessionId"

instance ToJSON (Key AuditLog) where
  toJSON = toJSON . fromSqlKey

instance FromJSON (Key AuditLog) where
  parseJSON = withScientific "AuditLogId" $ \n ->
    case toBoundedInteger n of
      Just i -> pure (toSqlKey i)
      Nothing -> fail "Invalid AuditLogId"

instance ToJSON (Key PasswordHistory) where
  toJSON = toJSON . fromSqlKey

instance FromJSON (Key PasswordHistory) where
  parseJSON = withScientific "PasswordHistoryId" $ \n ->
    case toBoundedInteger n of
      Just i -> pure (toSqlKey i)
      Nothing -> fail "Invalid PasswordHistoryId"
