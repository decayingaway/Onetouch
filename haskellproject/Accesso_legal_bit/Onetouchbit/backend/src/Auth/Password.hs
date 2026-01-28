module Auth.Password
  ( -- * Password Hashing
    hashPassword
  , verifyPassword
  , PasswordHash(..)

    -- * Password Validation
  , validatePasswordStrength
  , PasswordStrengthError(..)

    -- * Password History
  , checkPasswordHistory
  , addToPasswordHistory
  ) where

import Control.Monad (when, unless)
import Data.Bits (xor, (.|.))
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import Data.Char (isUpper, isLower, isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Crypto.KDF.Argon2 (Options(..), Variant(..), Version(..), hash)
import Crypto.Random (getRandomBytes)
import Crypto.Error (CryptoFailable(..))

import Config (SecurityConfig(..))

--------------------------------------------------------------------------------
-- Password Hash Type
--------------------------------------------------------------------------------

-- | Opaque password hash (Argon2id output)
newtype PasswordHash = PasswordHash { unPasswordHash :: ByteString }
  deriving stock (Show, Eq)

--------------------------------------------------------------------------------
-- Password Hashing (Argon2id)
--------------------------------------------------------------------------------

-- | Hash a password using Argon2id
-- Uses parameters from SecurityConfig
-- Returns base64-encoded: salt$hash
hashPassword
  :: MonadIO m
  => SecurityConfig
  -> Text           -- ^ Plain text password
  -> m PasswordHash
hashPassword config password = liftIO $ do
  -- Generate random salt (16 bytes = 128 bits)
  salt <- generateSalt

  -- Argon2id parameters from config
  let opts = Options
        { iterations = secArgon2TimeCost config        -- 3 iterations
        , memory = secArgon2MemoryCost config          -- 64 MiB
        , parallelism = secArgon2Parallelism config    -- 4 threads
        , variant = Argon2id                           -- Most secure variant
        , version = Version13                          -- Latest version
        }
      hashLen = 32  -- 256 bits output
      passwordBytes = TE.encodeUtf8 password

  -- Compute Argon2id hash
  case hash opts passwordBytes salt hashLen of
    CryptoPassed hashBytes -> do
      -- Store as: base64(salt)$base64(hash)
      let saltB64 = B64.encode salt
          hashB64 = B64.encode hashBytes
          combined = saltB64 <> "$" <> hashB64
      pure $ PasswordHash combined
    CryptoFailed err ->
      -- Should never happen with valid parameters
      error $ "Argon2 hashing failed: " <> show err

-- | Verify a password against a stored hash
-- Uses constant-time comparison to prevent timing attacks
verifyPassword
  :: MonadIO m
  => SecurityConfig
  -> Text           -- ^ Plain text password
  -> PasswordHash   -- ^ Stored hash (format: base64(salt)$base64(hash))
  -> m Bool
verifyPassword config password storedHash = liftIO $ do
  -- Parse stored hash: salt$hash
  case BS.split (fromIntegral $ fromEnum '$') (unPasswordHash storedHash) of
    [saltB64, expectedHashB64] -> do
      case (B64.decode saltB64, B64.decode expectedHashB64) of
        (Right salt, Right expectedHash) -> do
          -- Recompute hash with same salt
          let opts = Options
                { iterations = secArgon2TimeCost config
                , memory = secArgon2MemoryCost config
                , parallelism = secArgon2Parallelism config
                , variant = Argon2id
                , version = Version13
                }
              hashLen = BS.length expectedHash
              passwordBytes = TE.encodeUtf8 password

          case hash opts passwordBytes salt hashLen of
            CryptoPassed computedHash ->
              -- Constant-time comparison
              pure $ constantTimeCompare computedHash expectedHash
            CryptoFailed _ ->
              pure False
        _ -> pure False  -- Invalid base64
    _ -> pure False  -- Invalid format

-- | Constant-time byte comparison to prevent timing attacks
-- Uses XOR accumulator to avoid short-circuit evaluation
constantTimeCompare :: ByteString -> ByteString -> Bool
constantTimeCompare a b
  | BS.length a /= BS.length b = False
  | otherwise =
      let xorResult = BS.foldl' (\acc (x, y) -> acc .|. (x `xor` y)) 0 (BS.zip a b)
      in xorResult == 0


--------------------------------------------------------------------------------
-- Password Strength Validation
--------------------------------------------------------------------------------

-- | Password validation errors
data PasswordStrengthError
  = PasswordTooShort !Int !Int        -- ^ (actual, required)
  | PasswordNoUppercase
  | PasswordNoLowercase
  | PasswordNoDigit
  | PasswordNoSymbol
  | PasswordCommonPattern !Text       -- ^ Detected common pattern
  | PasswordContainsUsername
  | PasswordPreviouslyUsed
  | PasswordCompromised               -- ^ Found in breach database
  deriving stock (Show, Eq)

-- | Validate password meets strength requirements
validatePasswordStrength
  :: SecurityConfig
  -> Text           -- ^ Password
  -> Maybe Text     -- ^ Username/email to check against
  -> Either [PasswordStrengthError] ()
validatePasswordStrength config password mUsername =
  let errors = concat
        [ checkLength
        , checkUppercase
        , checkLowercase
        , checkDigit
        , checkSymbol
        , checkUsername
        , checkCommonPatterns
        ]
  in if null errors
     then Right ()
     else Left errors
  where
    checkLength
      | T.length password < secMinPasswordLength config =
          [PasswordTooShort (T.length password) (secMinPasswordLength config)]
      | otherwise = []

    checkUppercase
      | secRequireUppercase config && not (T.any isUpper password) =
          [PasswordNoUppercase]
      | otherwise = []

    checkLowercase
      | secRequireLowercase config && not (T.any isLower password) =
          [PasswordNoLowercase]
      | otherwise = []

    checkDigit
      | secRequireNumbers config && not (T.any isDigit password) =
          [PasswordNoDigit]
      | otherwise = []

    checkSymbol
      | secRequireSymbols config && not (T.any isSymbol password) =
          [PasswordNoSymbol]
      | otherwise = []

    checkUsername = case mUsername of
      Nothing -> []
      Just username
        | T.toLower username `T.isInfixOf` T.toLower password ->
            [PasswordContainsUsername]
        | otherwise -> []

    checkCommonPatterns =
      let lowerPw = T.toLower password
          patterns = ["password", "123456", "qwerty", "letmein", "admin"]
      in [PasswordCommonPattern p | p <- patterns, p `T.isInfixOf` lowerPw]

    isSymbol c = c `elem` ("!@#$%^&*()_+-=[]{}|;':\",./<>?" :: String)

--------------------------------------------------------------------------------
-- Password History
--------------------------------------------------------------------------------

-- | Check if password was used before (prevent reuse)
checkPasswordHistory
  :: MonadIO m
  => SecurityConfig
  -> Text           -- ^ User ID
  -> Text           -- ^ New password
  -> m Bool         -- ^ True if password is OK (not in history)
checkPasswordHistory config userId password = liftIO $ do
  -- TODO: Query last N password hashes for user
  -- let historyCount = secPasswordHistoryCount config
  -- hashes <- getPasswordHistory userId historyCount
  -- Check if new password matches any historical hash
  pure True  -- Placeholder

-- | Add password hash to history
addToPasswordHistory
  :: MonadIO m
  => Text           -- ^ User ID
  -> PasswordHash   -- ^ New password hash
  -> m ()
addToPasswordHistory userId hash = liftIO $ do
  -- TODO: Insert into password history table
  pure ()

-- | Generate random salt for password hashing
generateSalt :: IO ByteString
generateSalt = getRandomBytes 16  -- 16 bytes (128 bits)
