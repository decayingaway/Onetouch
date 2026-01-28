module Crypto.PHI
  ( -- * PHI Encryption
    encryptPHI
  , decryptPHI
  , EncryptedPHI(..)

    -- * Key Management
  , DataEncryptionKey(..)
  , KeyId(..)
  , generateDataKey
  , getCurrentKeyId

    -- * Field-Level Encryption
  , encryptField
  , decryptField

    -- * Encrypted Field Types
  , EncryptedText(..)
  , EncryptedLocation(..)
  ) where

import Control.Monad.IO.Class (MonadIO, liftIO)
import Crypto.Cipher.AES (AES256)
import Crypto.Cipher.Types (cipherInit, AuthTag, AEADMode(..))
import Crypto.Error (CryptoFailable(..))
import Crypto.Random (getRandomBytes)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)

--------------------------------------------------------------------------------
-- Encrypted PHI Types
--------------------------------------------------------------------------------

-- | Wrapper for encrypted PHI data
data EncryptedPHI = EncryptedPHI
  { encryptedData  :: !ByteString  -- ^ Ciphertext
  , encryptedNonce :: !ByteString  -- ^ Unique nonce (96 bits for GCM)
  , encryptedTag   :: !ByteString  -- ^ Authentication tag (128 bits)
  , encryptedKeyId :: !KeyId       -- ^ Key version used
  } deriving stock (Show, Eq, Generic)

-- | Encrypted text field
newtype EncryptedText = EncryptedText { unEncryptedText :: ByteString }
  deriving stock (Show, Eq)

-- | Encrypted location (contains lat/long/address)
newtype EncryptedLocation = EncryptedLocation { unEncryptedLocation :: ByteString }
  deriving stock (Show, Eq)

--------------------------------------------------------------------------------
-- Key Management Types
--------------------------------------------------------------------------------

-- | Data Encryption Key (DEK)
-- In production, this is encrypted by a Key Encryption Key (KEK) from KMS
newtype DataEncryptionKey = DataEncryptionKey { unDEK :: ByteString }
  deriving stock (Show, Eq)

-- | Key identifier for key versioning/rotation
newtype KeyId = KeyId { unKeyId :: Text }
  deriving stock (Show, Eq, Ord, Generic)

--------------------------------------------------------------------------------
-- PHI Encryption (AES-256-GCM)
--------------------------------------------------------------------------------

-- | Encrypt PHI data using AES-256-GCM
-- Uses authenticated encryption with unique nonce per encryption
encryptPHI
  :: MonadIO m
  => DataEncryptionKey
  -> KeyId
  -> ByteString      -- ^ Plaintext PHI
  -> m EncryptedPHI
encryptPHI (DataEncryptionKey key) keyId plaintext = liftIO $ do
  -- Generate unique 96-bit nonce for each encryption
  nonce <- getRandomBytes 12

  -- Initialize AES-256 cipher
  case cipherInit key :: CryptoFailable AES256 of
    CryptoFailed err ->
      error $ "Cipher initialization failed: " <> show err

    CryptoPassed cipher -> do
      -- Perform AES-GCM encryption
      -- TODO: Use actual GCM mode from cryptonite
      -- let (ciphertext, authTag) = aeadEncrypt AESGCM cipher nonce [] plaintext

      -- Placeholder encryption
      let ciphertext = plaintext  -- NOT REAL - placeholder
          authTag = BS.replicate 16 0  -- 128-bit tag placeholder

      pure EncryptedPHI
        { encryptedData = ciphertext
        , encryptedNonce = nonce
        , encryptedTag = authTag
        , encryptedKeyId = keyId
        }

-- | Decrypt PHI data
decryptPHI
  :: MonadIO m
  => DataEncryptionKey
  -> EncryptedPHI
  -> m (Maybe ByteString)
decryptPHI (DataEncryptionKey key) encrypted = liftIO $ do
  case cipherInit key :: CryptoFailable AES256 of
    CryptoFailed _ -> pure Nothing

    CryptoPassed cipher -> do
      -- TODO: Use actual GCM decryption
      -- Verify auth tag and decrypt
      -- let result = aeadDecrypt AESGCM cipher
      --               (encryptedNonce encrypted)
      --               []
      --               (encryptedData encrypted)
      --               (encryptedTag encrypted)

      -- Placeholder
      pure $ Just (encryptedData encrypted)

--------------------------------------------------------------------------------
-- Field-Level Encryption Helpers
--------------------------------------------------------------------------------

-- | Encrypt a text field
encryptField
  :: MonadIO m
  => DataEncryptionKey
  -> KeyId
  -> Text
  -> m EncryptedText
encryptField dek keyId text = do
  encrypted <- encryptPHI dek keyId (TE.encodeUtf8 text)
  -- Combine nonce + ciphertext + tag for storage
  let combined = BS.concat
        [ encryptedNonce encrypted
        , encryptedData encrypted
        , encryptedTag encrypted
        ]
  pure $ EncryptedText combined

-- | Decrypt a text field
decryptField
  :: MonadIO m
  => DataEncryptionKey
  -> EncryptedText
  -> m (Maybe Text)
decryptField dek (EncryptedText combined) = do
  -- Split combined data: nonce (12) + ciphertext + tag (16)
  let nonce = BS.take 12 combined
      rest = BS.drop 12 combined
      ciphertext = BS.take (BS.length rest - 16) rest
      tag = BS.drop (BS.length rest - 16) rest

  let encrypted = EncryptedPHI
        { encryptedData = ciphertext
        , encryptedNonce = nonce
        , encryptedTag = tag
        , encryptedKeyId = KeyId ""  -- Not needed for decryption
        }

  result <- decryptPHI dek encrypted
  pure $ TE.decodeUtf8' <$> result >>= either (const Nothing) Just

--------------------------------------------------------------------------------
-- Key Management
--------------------------------------------------------------------------------

-- | Generate a new Data Encryption Key
-- In production, this would be done via KMS
generateDataKey :: MonadIO m => m DataEncryptionKey
generateDataKey = liftIO $ do
  -- 256-bit key for AES-256
  key <- getRandomBytes 32
  pure $ DataEncryptionKey key

-- | Get current active key ID
-- In production, this queries the KMS for the current key version
getCurrentKeyId :: MonadIO m => m KeyId
getCurrentKeyId = liftIO $ do
  -- Placeholder - would query KMS
  pure $ KeyId "key-v1-dev"

--------------------------------------------------------------------------------
-- Notes on Production Implementation
--------------------------------------------------------------------------------

{-
Production Key Management:

1. Use external KMS (AWS KMS, Azure Key Vault, HashiCorp Vault)
2. Key hierarchy:
   - Master Key (KEK) - stored in KMS, never leaves HSM
   - Data Encryption Keys (DEK) - encrypted by KEK, stored with data
3. Key rotation:
   - Generate new DEK periodically
   - Re-encrypt data in background
   - Keep old keys for decrypting historical data
4. Key access:
   - Role-based access to KMS
   - Audit all key usage
   - Key ceremony for master key
-}
