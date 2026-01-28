{-# LANGUAGE DeriveAnyClass #-}

module Api.Types
  ( -- * Re-exports from Database.Models
    module Database.Models

    -- * Authentication Types
  , LoginRequest(..)
  , LoginResponse(..)
  , LogoutRequest(..)
  , MfaChallenge(..)
  , MfaResponse(..)
  , SessionInfo(..)

    -- * Claim Request/Response Types
  , ClaimResponse(..)
  , ClaimSummary(..)
  , CreateClaimRequest(..)
  , UpdateClaimRequest(..)

    -- * Evidence Request Types
  , UploadEvidenceRequest(..)

    -- * Location Types
  , GeoLocation(..)

    -- * Common Response Types
  , ApiResponse(..)
  , ApiError(..)
  , ErrorCode(..)
  , PaginatedResponse(..)

    -- * Public User Type
  , UserPublic(..)
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Generics (Generic)

-- Re-export all database models for convenience
import Database.Models

--------------------------------------------------------------------------------
-- Public User Type (safe to return in responses)
--------------------------------------------------------------------------------

-- | Public user representation (safe to return in responses)
data UserPublic = UserPublic
  { pubUserId    :: !UserId
  , pubUserRole  :: !UserRole
  , pubMfaEnabled :: !Bool
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (FromJSON, ToJSON)

--------------------------------------------------------------------------------
-- Authentication Types
--------------------------------------------------------------------------------

-- | Login request payload
data LoginRequest = LoginRequest
  { loginEmail    :: !Text
  , loginPassword :: !Text
  } deriving stock (Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Login response
data LoginResponse = LoginResponse
  { loginUser         :: !UserPublic
  , loginSessionId    :: !Text
  , loginRequiresMfa  :: !Bool
  , loginCsrfToken    :: !Text
  } deriving stock (Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Logout request
data LogoutRequest = LogoutRequest
  { logoutAllSessions :: !Bool  -- ^ Logout from all devices
  } deriving stock (Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | MFA challenge sent to user
data MfaChallenge = MfaChallenge
  { mfaChallengeId   :: !Text
  , mfaChallengeType :: !Text  -- "totp", "sms", "hardware"
  , mfaExpiresAt     :: !UTCTime
  } deriving stock (Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | MFA response from user
data MfaResponse = MfaResponse
  { mfaChallengeId :: !Text
  , mfaCode        :: !Text
  } deriving stock (Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Session information
data SessionInfo = SessionInfo
  { sessUserId        :: !UserId
  , sessUserRole      :: !UserRole
  , sessCreatedAt     :: !UTCTime
  , sessExpiresAt     :: !UTCTime
  , sessIdleExpiresAt :: !UTCTime
  , sessIpAddress     :: !Text
  , sessUserAgent     :: !Text
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (FromJSON, ToJSON)

--------------------------------------------------------------------------------
-- Claim Types
--------------------------------------------------------------------------------

-- | Full claim response (decrypted for API responses)
data ClaimResponse = ClaimResponse
  { claimRespId           :: !ClaimId
  , claimRespUserId       :: !UserId
  , claimRespStatus       :: !ClaimStatus
  , claimRespDescription  :: !Text            -- Decrypted PHI
  , claimRespLocation     :: !(Maybe GeoLocation)  -- Decrypted PHI
  , claimRespIncidentDate :: !(Maybe UTCTime)
  , claimRespCreatedAt    :: !UTCTime
  , claimRespUpdatedAt    :: !UTCTime
  , claimRespSubmittedAt  :: !(Maybe UTCTime)
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Claim summary for list views (minimal PHI)
data ClaimSummary = ClaimSummary
  { summaryId          :: !ClaimId
  , summaryStatus      :: !ClaimStatus
  , summaryCreatedAt   :: !UTCTime
  , summaryUpdatedAt   :: !UTCTime
  , summaryHasEvidence :: !Bool
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Request to create a new claim
data CreateClaimRequest = CreateClaimRequest
  { createClaimDescription  :: !Text
  , createClaimLocation     :: !(Maybe GeoLocation)
  , createClaimIncidentDate :: !(Maybe UTCTime)
  } deriving stock (Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Request to update a claim
data UpdateClaimRequest = UpdateClaimRequest
  { updateClaimDescription  :: !(Maybe Text)
  , updateClaimLocation     :: !(Maybe GeoLocation)
  , updateClaimIncidentDate :: !(Maybe UTCTime)
  , updateClaimStatus       :: !(Maybe ClaimStatus)
  , updateClaimReviewNotes  :: !(Maybe Text)
  } deriving stock (Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

--------------------------------------------------------------------------------
-- Evidence Types
--------------------------------------------------------------------------------

-- | Request to upload evidence
data UploadEvidenceRequest = UploadEvidenceRequest
  { uploadClaimId      :: !ClaimId
  , uploadEvidenceType :: !EvidenceType
  } deriving stock (Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

--------------------------------------------------------------------------------
-- Location Types
--------------------------------------------------------------------------------

-- | Geographic location (PHI when associated with a claim)
data GeoLocation = GeoLocation
  { geoLatitude  :: !Double
  , geoLongitude :: !Double
  , geoAccuracy  :: !(Maybe Double)  -- Accuracy in meters
  , geoAddress   :: !(Maybe Text)    -- Optional reverse-geocoded address
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (FromJSON, ToJSON)

--------------------------------------------------------------------------------
-- Common Response Types
--------------------------------------------------------------------------------

-- | Standard API response wrapper
data ApiResponse a = ApiResponse
  { responseData      :: !(Maybe a)
  , responseRequestId :: !Text  -- For correlation
  , responseSuccess   :: !Bool
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | API error response
data ApiError = ApiError
  { errorCode      :: !ErrorCode
  , errorMessage   :: !Text      -- User-safe message
  , errorRequestId :: !Text      -- For support correlation
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Error codes (user-facing, no internal details)
data ErrorCode
  = ErrUnauthorized
  | ErrForbidden
  | ErrNotFound
  | ErrValidation
  | ErrRateLimited
  | ErrFileTooLarge
  | ErrInvalidFileType
  | ErrSessionExpired
  | ErrMfaRequired
  | ErrMfaInvalid
  | ErrInternalError
  deriving stock (Show, Eq, Generic, Enum, Bounded)
  deriving anyclass (FromJSON, ToJSON)

-- | Paginated response for list endpoints
data PaginatedResponse a = PaginatedResponse
  { pageData       :: ![a]
  , pageTotal      :: !Int
  , pageNumber     :: !Int
  , pageSize       :: !Int
  , pageHasMore    :: !Bool
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (FromJSON, ToJSON)
