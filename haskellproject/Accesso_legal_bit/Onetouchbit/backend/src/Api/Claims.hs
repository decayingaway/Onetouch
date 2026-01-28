module Api.Claims
  ( -- * Claim Handlers
    listClaimsHandler
  , getClaimHandler
  , createClaimHandler
  , updateClaimHandler
  , submitClaimHandler
  , deleteClaimHandler
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Data.UUID.V4 (nextRandom)
import qualified Data.Text as T
import Servant

import Api.Types
import Audit.Log
import Config (AppConfig(..))

--------------------------------------------------------------------------------
-- Claim Handlers
--------------------------------------------------------------------------------

-- | List claims for current user
listClaimsHandler
  :: AppConfig
  -> Maybe Text  -- CSRF token
  -> Handler (ApiResponse (PaginatedResponse ClaimSummary))
listClaimsHandler config mCsrf = do
  -- TODO: Get user from session
  -- TODO: Query claims for user

  liftIO $ do
    requestId <- generateRequestId

    pure ApiResponse
      { responseData = Just PaginatedResponse
          { pageData = []
          , pageTotal = 0
          , pageNumber = 1
          , pageSize = 20
          , pageHasMore = False
          }
      , responseSuccess = True
      , responseRequestId = requestId
      }

-- | Get a specific claim
getClaimHandler
  :: AppConfig
  -> Text        -- Claim ID
  -> Maybe Text  -- CSRF token
  -> Handler (ApiResponse Claim)
getClaimHandler config claimId mCsrf = do
  -- TODO: Validate user owns claim or has permission
  -- TODO: Decrypt PHI fields
  -- TODO: Log PHI access

  liftIO $ do
    requestId <- generateRequestId
    now <- getCurrentTime

    -- Log PHI access
    logPhiAccess "user-id" "session-id" ResourceClaim claimId "127.0.0.1" requestId

    pure ApiResponse
      { responseData = Nothing  -- TODO: Return claim
      , responseSuccess = False
      , responseRequestId = requestId
      }

-- | Create a new claim
createClaimHandler
  :: AppConfig
  -> Maybe Text  -- CSRF token
  -> CreateClaimRequest
  -> Handler (ApiResponse Claim)
createClaimHandler config mCsrf req = do
  -- TODO: Validate CSRF
  -- TODO: Get user from session
  -- TODO: Encrypt PHI fields
  -- TODO: Insert claim
  -- TODO: Log creation

  liftIO $ do
    requestId <- generateRequestId
    now <- getCurrentTime
    claimUuid <- nextRandom

    let claimId = T.pack $ show claimUuid

    -- Log creation
    logPhiModification "user-id" "session-id" ActionCreate ResourceClaim claimId "127.0.0.1" requestId "description,location,incidentDate"

    pure ApiResponse
      { responseData = Nothing  -- TODO: Return created claim
      , responseSuccess = False
      , responseRequestId = requestId
      }

-- | Update an existing claim
updateClaimHandler
  :: AppConfig
  -> Text        -- Claim ID
  -> Maybe Text  -- CSRF token
  -> UpdateClaimRequest
  -> Handler (ApiResponse Claim)
updateClaimHandler config claimId mCsrf req = do
  -- TODO: Validate CSRF
  -- TODO: Validate ownership
  -- TODO: Validate claim is in editable state
  -- TODO: Encrypt updated PHI fields
  -- TODO: Update claim
  -- TODO: Log update

  liftIO $ do
    requestId <- generateRequestId

    pure ApiResponse
      { responseData = Nothing
      , responseSuccess = False
      , responseRequestId = requestId
      }

-- | Submit a claim for review
submitClaimHandler
  :: AppConfig
  -> Text        -- Claim ID
  -> Maybe Text  -- CSRF token
  -> Handler (ApiResponse Claim)
submitClaimHandler config claimId mCsrf = do
  -- TODO: Validate CSRF
  -- TODO: Validate ownership
  -- TODO: Validate claim is in draft state
  -- TODO: Validate all required fields present
  -- TODO: Update status to submitted
  -- TODO: Log submission

  liftIO $ do
    requestId <- generateRequestId

    logClaimSubmission "user-id" "session-id" claimId "127.0.0.1"

    pure ApiResponse
      { responseData = Nothing
      , responseSuccess = False
      , responseRequestId = requestId
      }

-- | Delete a draft claim
deleteClaimHandler
  :: AppConfig
  -> Text        -- Claim ID
  -> Maybe Text  -- CSRF token
  -> Handler (ApiResponse ())
deleteClaimHandler config claimId mCsrf = do
  -- TODO: Validate CSRF
  -- TODO: Validate ownership
  -- TODO: Validate claim is in draft state
  -- TODO: Delete claim and associated evidence
  -- TODO: Log deletion

  liftIO $ do
    requestId <- generateRequestId

    logPhiModification "user-id" "session-id" ActionDelete ResourceClaim claimId "127.0.0.1" requestId "claim"

    pure ApiResponse
      { responseData = Just ()
      , responseSuccess = True
      , responseRequestId = requestId
      }

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

generateRequestId :: IO Text
generateRequestId = T.pack . show <$> nextRandom
