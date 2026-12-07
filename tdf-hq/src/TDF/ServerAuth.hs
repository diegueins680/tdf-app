{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

module TDF.ServerAuth
  ( sessionServer
  , login
  , googleLogin
  , appleLogin
  , completeGoogleLogin
  , completeAppleLogin
  , completeProviderLogin
  , ProviderLoginSpec(..)
  , ProviderProfile(..)
  , googleLoginSpec
  , appleLoginSpec
  , resolveGoogleCredential
  , underLoginAttemptLimit
  , providerLoginUnderAttemptLimit
  , providerLinkRefusedMessage
  , signup
  , runAccountCreationTx, runSignupDb, SignupDbError(SignupEmailExists)
  , changePassword
  , passwordReset
  , passwordResetConfirm
  , authV1Server
  , GoogleIdTokenInfo(..)
  , GoogleProfile(..)
  , AppleProfile(..)
  , appleProfileFromIdentity
  , appleDisplayName
  , PasswordResetError
  , SessionTokenTtl(..)
  , sessionTokenTtlFromConfig
  , findReusableActiveToken
  , normalizeAuthEmailAddress
  , parsePasswordChangeAuthToken
  , resolvePasswordResetDelivery
  , recoveryWindowValid
  , runPasswordResetConfirm
  , selectUniqueGoogleLoginCredential
  , selectUniqueLoginEmailCredential
  , selectUniquePasswordResetCredential
  , signupEmailExists
  , validateLoginRequest
  , validatePasswordChangeUsernameInput
  , validateGoogleIdTokenInput
  , validateGoogleIdTokenInfo
  , validateGoogleTokenExpiry
  , validateAuthPassword
  , validateCurrentPasswordInput
  , validatePasswordResetToken
  , validateSignupDisplayName
  , validateSignupGoogleIdToken
  , validateGoogleAccountCreationTerms
  , validateAppleAccountCreationTerms
  , validateProviderAccountCreationTerms
  , providerAccountEmailInUseError
  , validateAppleIdentityTokenInput
  , validateAppleNonceInput
  , validateAppleFullName
  , validateSignupTermsAcceptance
  , validateOptionalSignupClaimArtistId
  , validateOptionalSignupPhone
  , validateSignupFanArtistIds
  , validateSignupFanArtistTargets
  , validateOnboardingIntent
  , validateOnboardingFirstValue
  , validateArtistInvitation
  , artistInvitationTokenHash
  , validateArtistInvitationLinkCreate
  , artistInvitationStatus
  , artistInvitationsServer
  , isOnboardingEligible
  ) where

import System.IO.Error (tryIOError)
import qualified Data.ByteString as StrictBytes
import Control.Applicative ((<|>))
import TDF.Auth.AccountName (initialAccountName)
import qualified TDF.Auth.Throttle as Throttle
import qualified TDF.Auth.ClientAddress as ClientAddress
import Control.Exception.Safe (SomeException, try)
import TDF.App.FailureBoundary (bestEffortActivity)
import Control.Monad (forM, forM_, guard, join, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask, asks)
import qualified Crypto.Hash as CryptoHash
import Crypto.BCrypt (hashPasswordUsingPolicy, slowerBcryptHashingPolicy, validatePassword)
import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict', eitherDecode, object, withObject, (.:), (.:?), (.=))
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char
  ( GeneralCategory (Format, LineSeparator, ParagraphSeparator)
  , generalCategory
  , isAlphaNum
  , isAscii
  , isAsciiLower
  , isControl
  , isDigit
  , isSpace
  )
import Data.Foldable (for_)
import Data.Int (Int64)
import GHC.Generics (Generic)
import TDF.Auth.EmailVerification (recordVerifiedEmail)
import Data.List (nub)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Read (readMaybe)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import Data.UUID (UUID, fromText, toText)
import Data.UUID.V4 (nextRandom)
import Database.Persist (Entity (..), SelectOpt (Asc), get, getBy, getEntity, insert, insert_, insertBy, insertUnique, selectFirst, selectList, toPersistValue, update, upsert, upsertBy, (=.), (==.), (<=.), (>=.), (<-.))
import Database.Persist.Sql (IsolationLevel (ReadCommitted), Single (..), fromSqlKey, rawExecute, rawSql, runSqlPool, runSqlPoolWithIsolation, toSqlKey, transactionUndo, updateWhereCount, SqlPersistT)
import Database.Persist.Types (PersistValue (PersistBool, PersistText, PersistInt64))
import Database.Persist.SqlBackend (getRDBMS)
import Network.HTTP.Client (Manager, Response, httpLbs, parseRequest, responseBody, responseStatus)
import Network.HTTP.Types.Status (statusCode)
import Network.HTTP.Types.URI (urlEncode)
import Network.Socket (SockAddr)
import Servant
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

import qualified TDF.API as Api
import TDF.AppleSignIn
  ( AppleIdentity (..)
  , AppleKeyCache
  , AppleVerification (..)
  , appleIssuer
  , describeAppleTokenError
  , fetchAppleJwks
  , newAppleKeyCache
  , verifyAppleIdentityToken
  )
import TDF.Auth (
    withCurrentAuthSession,
    isInteractiveSessionLabel,
    AuthedUser (..),
    ModuleAccess (ModuleAdmin),
    hasStrictAdminAccess,
    validateModuleAccess,
    clearSessionCookieHeader,
    extractTokenFromHeaders,
    loadAuthedUser,
    lockCredentialForSession,
    revokeInteractiveSessions,
    lookupUsernameFromToken,
    moduleName,
    parseBearerAuthorizationHeader,
    resolveUsernameFromLabel,
    sessionCookieHeader,
  )
import TDF.Config (AppConfig (..))
import qualified TDF.Catalog.Models as Catalog
import TDF.Catalog.Security (applySecurityRoleAssignmentPolicy)
import TDF.DB (ConnectionPool, Env (..), sharedTlsManager)
import TDF.DTO
import TDF.Internationalization
  ( normalizeCurrencyCode
  , normalizeTimeZone
  )
import qualified TDF.Email.Service as EmailSvc
import qualified TDF.LogBuffer as LogBuf
import TDF.Models
import qualified TDF.Models as M
import qualified TDF.ModelsExtra as ME
import TDF.UserActivity (recordUserActivity)

type AppM = ReaderT Env Handler

data GoogleIdTokenInfo = GoogleIdTokenInfo
  { gitAud :: Text
  , gitEmail :: Text
  , gitEmailVerified :: Bool
  , gitName :: Maybe Text
  , gitPicture :: Maybe Text
  , gitSub :: Text
  , gitIss :: Maybe Text
  , gitExp :: Integer
  } deriving (Show, Generic)

instance FromJSON GoogleIdTokenInfo where
  parseJSON = withObject "GoogleIdTokenInfo" $ \o -> do
    gitAud <- o .: "aud"
    gitEmail <- o .: "email"
    gitSub <- o .: "sub"
    gitName <- o .:? "name"
    gitPicture <- o .:? "picture"
    gitIss <- o .:? "iss"
    gitEmailVerified <- parseEmailVerified o
    expiryValue <- o .: "exp"
    gitExp <- case expiryValue of
      String value -> maybe (fail "exp must be an integer") pure (readMaybe (T.unpack value))
      value -> parseJSON value
    pure GoogleIdTokenInfo{..}
    where
      parseEmailVerified obj = do
        val <- obj .: "email_verified"
        case val of
          Bool b -> pure b
          String t ->
            case T.toLower (T.strip t) of
              "true" -> pure True
              "1" -> pure True
              "false" -> pure False
              "0" -> pure False
              _ -> fail "email_verified must be a boolean or one of true, false, 1, 0"
          _ -> fail "email_verified must be a boolean or one of true, false, 1, 0"

data GoogleProfile = GoogleProfile
  { gpIssuer :: Text
  , gpSubject :: Text
  , gpEmail :: Text
  , gpName :: Maybe Text
  , gpPicture :: Maybe Text
  } deriving (Show)

-- | Verified Sign in with Apple identity. Apple may omit the email (and only
-- sends the name on the first authorization), so both are optional here.
data AppleProfile = AppleProfile
  { apIssuer :: Text
  , apSubject :: Text
  , apEmail :: Maybe Text
  , apName :: Maybe Text
  } deriving (Eq, Show)

-- | Provider-neutral view of a verified external identity used by the shared
-- login/link/create flow.
data ProviderProfile = ProviderProfile
  { ppIssuer :: Text
  , ppSubject :: Text
  , ppEmail :: Maybe Text
  , ppDisplayName :: Text
  } deriving (Eq, Show)

-- | Per-provider naming for the shared external-identity login flow. Every
-- provider shares the same binding table, lock, consent and creation rules.
data ProviderLoginSpec = ProviderLoginSpec
  { plsProviderLabel :: Text
  , plsPolicyCode :: Text
  , plsSourcePlatform :: Text
  , plsCorrelationPrefix :: Text
  , plsUsernamePrefix :: Text
  , plsSessionLabelPrefix :: Text
  , plsSignupMethod :: Text
  , plsMissingEmailError :: Text
  }

googleLoginSpec :: ProviderLoginSpec
googleLoginSpec = ProviderLoginSpec
  { plsProviderLabel = "Google"
  , plsPolicyCode = "account.google.customer"
  , plsSourcePlatform = "google-auth"
  , plsCorrelationPrefix = "google-account:"
  , plsUsernamePrefix = "google:"
  , plsSessionLabelPrefix = "google-login:"
  , plsSignupMethod = "google"
  , plsMissingEmailError = "El token de Google no contiene un correo válido."
  }

appleLoginSpec :: ProviderLoginSpec
appleLoginSpec = ProviderLoginSpec
  { plsProviderLabel = "Apple"
  , plsPolicyCode = "account.apple.customer"
  , plsSourcePlatform = "apple-auth"
  , plsCorrelationPrefix = "apple-account:"
  , plsUsernamePrefix = "apple:"
  , plsSessionLabelPrefix = "apple-login:"
  , plsSignupMethod = "apple"
  , plsMissingEmailError =
      "Apple no compartió un correo para esta cuenta. Vuelve a iniciar sesión con Apple compartiendo tu correo o crea la cuenta con correo y contraseña."
  }

data SignupDbError
  = SignupEmailExists
  | SignupProfileError
  | SignupArtistUnavailable
  | SignupSecurityPolicyError Text
  deriving (Eq, Show)

data PasswordChangeError
  = PasswordInvalid
  | PasswordAccountDisabled
  | PasswordProfileError
  deriving (Eq, Show)

data PasswordResetError
  = PasswordResetInvalidToken
  | PasswordResetAccountDisabled
  | PasswordResetProfileError
  deriving (Eq, Show)

validateOptionalSignupClaimArtistId :: Maybe Int64 -> Either ServerError (Maybe Int64)
validateOptionalSignupClaimArtistId Nothing = Right Nothing
validateOptionalSignupClaimArtistId (Just rawArtistId)
  | rawArtistId <= 0 = Left err400 { errBody = "claimArtistId must be a positive integer" }
  | otherwise = Left err403
      { errBody = "Signup cannot claim an existing artist. Create your own account and submit a reviewed profile claim." }

validateSignupFanArtistIds :: Maybe [Int64] -> Either ServerError [Int64]
validateSignupFanArtistIds Nothing = Right []
validateSignupFanArtistIds (Just rawArtistIds)
  | length rawArtistIds > maxSignupFanArtistIds =
      Left err400
        { errBody =
            BL.fromStrict
              ( TE.encodeUtf8
                  ( "fanArtistIds must include "
                      <> T.pack (show maxSignupFanArtistIds)
                      <> " artists or fewer"
                  )
              )
        }
  | otherwise = do
      artistIds <- traverse validateArtistId rawArtistIds
      if length (nub artistIds) == length artistIds
        then Right artistIds
        else
          Left err400
            { errBody =
                BL.fromStrict
                  (TE.encodeUtf8 "fanArtistIds must not contain duplicate artist ids")
            }
  where
    validateArtistId artistId
      | artistId > 0 = Right artistId
      | otherwise =
          Left err400
            { errBody =
                BL.fromStrict
                  (TE.encodeUtf8 "fanArtistIds must contain only positive integers")
            }

maxSignupFanArtistIds :: Int
maxSignupFanArtistIds = 50

validateSignupFanArtistTargets :: [Int64] -> SqlPersistT IO (Either ServerError [Int64])
validateSignupFanArtistTargets artistIds =
  if null artistIds
    then pure (Right [])
    else do
      let artistKeys = map (toSqlKey . fromIntegral) artistIds :: [Key Party]
      profiles <- selectList [ArtistProfileArtistPartyId <-. artistKeys] []
      let knownArtistIds =
            Set.fromList
              (map (fromSqlKey . artistProfileArtistPartyId . entityVal) profiles)
          missingArtistIds =
            filter (`Set.notMember` knownArtistIds) artistIds
      if null missingArtistIds
        then pure (Right artistIds)
        else do
          let missingList =
                T.intercalate ", " (map (T.pack . show) missingArtistIds)
              msg =
                "fanArtistIds reference unavailable artist profiles: "
                  <> missingList
          pure
            ( Left
                err422
                  { errBody = BL.fromStrict (TE.encodeUtf8 msg)
                  }
            )

validateAuthPassword :: Text -> Text -> Either ServerError Text
validateAuthPassword fieldLabel rawPassword
  | T.null passwordClean =
      Left (passwordError (fieldLabel <> " is required"))
  | T.length passwordClean < 8 =
      Left (passwordError (fieldLabel <> " must be at least 8 characters"))
  | BS8.length (TE.encodeUtf8 passwordClean) > maxBcryptPasswordBytes =
      Left (passwordError (fieldLabel <> " must be 72 bytes or fewer"))
  | T.any isControl passwordClean =
      Left (passwordError (fieldLabel <> " must not contain control characters"))
  | T.any isHiddenPasswordFormattingChar passwordClean =
      Left (passwordError (fieldLabel <> " must not contain hidden formatting characters"))
  | otherwise =
      Right passwordClean
  where
    passwordClean = T.strip rawPassword
    passwordError msg = err400 { errBody = BL.fromStrict (TE.encodeUtf8 msg) }

maxBcryptPasswordBytes :: Int
maxBcryptPasswordBytes = 72

isHiddenPasswordFormattingChar :: Char -> Bool
isHiddenPasswordFormattingChar ch =
  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

validateCurrentPasswordInput :: Text -> Either ServerError Text
validateCurrentPasswordInput rawPassword
  | T.null passwordClean =
      Left (passwordError "Current password is required")
  | BS8.length (TE.encodeUtf8 passwordClean) > maxBcryptPasswordBytes =
      Left (passwordError "Current password must be 72 bytes or fewer")
  | T.any isControl passwordClean =
      Left (passwordError "Current password must not contain control characters")
  | T.any isHiddenPasswordFormattingChar passwordClean =
      Left (passwordError "Current password must not contain hidden formatting characters")
  | otherwise =
      Right passwordClean
  where
    passwordClean = T.strip rawPassword
    passwordError msg = err400 { errBody = BL.fromStrict (TE.encodeUtf8 msg) }

validatePasswordChangeUsernameInput :: Text -> Either ServerError Text
validatePasswordChangeUsernameInput rawUsername
  | T.null usernameClean =
      Left err400 { errBody = "Username is required" }
  | T.length usernameClean > maxLoginIdentifierChars =
      Left err400 { errBody = "Username must be 254 characters or fewer" }
  | T.any invalidLoginIdentifierChar usernameClean =
      Left err400 { errBody = loginIdentifierError }
  | otherwise =
      Right usernameClean
  where
    usernameClean = T.strip rawUsername

validateSignupDisplayName :: Text -> Text -> Either ServerError Text
validateSignupDisplayName rawFirst rawLast
  | T.null firstClean && T.null lastClean =
      Left (signupNameError "First or last name is required")
  | T.any isUnsafeSignupNameChar firstClean =
      Left
        ( signupNameError
            "firstName must not contain control or hidden formatting characters"
        )
  | T.any isUnsafeSignupNameChar lastClean =
      Left
        ( signupNameError
            "lastName must not contain control or hidden formatting characters"
        )
  | not (hasMeaningfulDisplayNameChar displayNameText) =
      Left (signupNameError "displayName must include at least one letter or digit")
  | T.length firstClean > maxSignupNamePartChars =
      Left (signupNameError "firstName must be 80 characters or fewer")
  | T.length lastClean > maxSignupNamePartChars =
      Left (signupNameError "lastName must be 80 characters or fewer")
  | T.length displayNameText > maxSignupDisplayNameChars =
      Left (signupNameError "displayName must be 160 characters or fewer")
  | otherwise =
      Right displayNameText
  where
    firstClean = T.strip rawFirst
    lastClean = T.strip rawLast
    displayNameText = T.unwords (filter (not . T.null) [firstClean, lastClean])
    signupNameError msg = err400 { errBody = BL.fromStrict (TE.encodeUtf8 msg) }

maxSignupNamePartChars :: Int
maxSignupNamePartChars = 80

maxSignupDisplayNameChars :: Int
maxSignupDisplayNameChars = 160

isUnsafeSignupNameChar :: Char -> Bool
isUnsafeSignupNameChar ch =
  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

hasMeaningfulDisplayNameChar :: Text -> Bool
hasMeaningfulDisplayNameChar =
  T.any isAlphaNum

validateOptionalSignupPhone :: Maybe Text -> Either ServerError (Maybe Text)
validateOptionalSignupPhone Nothing = Right Nothing
validateOptionalSignupPhone (Just rawPhone) =
  case cleanOptional (Just rawPhone) of
    Nothing -> Right Nothing
    Just _ ->
      case normalizeAuthPhoneNumber rawPhone of
        Just phoneVal -> Right (Just phoneVal)
        Nothing ->
          Left err400
            { errBody =
                BL.fromStrict
                  (TE.encodeUtf8 "phone must be a valid phone number")
            }

validateSignupGoogleIdToken :: Maybe Text -> Either ServerError ()
validateSignupGoogleIdToken Nothing = Right ()
validateSignupGoogleIdToken (Just rawToken)
  | T.null (T.strip rawToken) = Right ()
  | otherwise =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "googleIdToken is not supported on password signup; use Google login")
        }

validateSignupTermsAcceptance :: Maybe Bool -> Maybe Text -> Either ServerError (Maybe Text)
validateSignupTermsAcceptance Nothing Nothing = Right Nothing
validateSignupTermsAcceptance (Just True) (Just rawVersion)
  | let version = T.strip rawVersion
  , version == supportedAccountTermsVersion = Right (Just version)
validateSignupTermsAcceptance _ _ =
  Left err400
    { errBody = "Terms acceptance must reference the supported termsVersion"
    }

supportedAccountTermsVersion :: Text
supportedAccountTermsVersion = "tdf-account-terms-v1"

validateGoogleAccountCreationTerms :: Maybe Bool -> Maybe Text -> Either Text ()
validateGoogleAccountCreationTerms = validateProviderAccountCreationTerms "Google"

validateAppleAccountCreationTerms :: Maybe Bool -> Maybe Text -> Either Text ()
validateAppleAccountCreationTerms = validateProviderAccountCreationTerms "Apple"

validateProviderAccountCreationTerms :: Text -> Maybe Bool -> Maybe Text -> Either Text ()
validateProviderAccountCreationTerms _ (Just True) (Just version)
  | version == supportedAccountTermsVersion = Right ()
validateProviderAccountCreationTerms providerLabel _ _ =
  Left ("Accept the terms and privacy policy through the signup flow before creating a " <> providerLabel <> " account")

-- | Refusal shown when an unbound provider identity carries the email of an
-- existing TDF account. Clients match this exact text to offer password
-- linking instead of account creation.
providerAccountEmailInUseError :: Text -> Text
providerAccountEmailInUseError providerLabel =
  "Ya existe una cuenta TDF con este correo. Inicia sesión con tu contraseña para conectar "
    <> providerLabel <> "."

normalizeAuthPhoneNumber :: Text -> Maybe Text
normalizeAuthPhoneNumber raw =
  let trimmed = T.strip raw
      onlyDigits = T.filter isAsciiPhoneDigit trimmed
      digitCount = T.length onlyDigits
      plusCount = T.count "+" trimmed
      plusIndex = T.findIndex (== '+') trimmed
      firstDigitIndex = T.findIndex isAsciiPhoneDigit trimmed
      allowedPhoneChar ch =
        isAsciiPhoneDigit ch || ch == ' ' || ch `elem` ("+-()." :: String)
      hasUnsafeChars = T.any isUnsafeAuthPhoneChar trimmed
      hasInvalidChars = T.any (not . allowedPhoneChar) trimmed
      plusIsValid =
        case plusIndex of
          Nothing -> True
          Just idx ->
            case firstDigitIndex of
              Nothing -> False
              Just digitIdx -> plusCount == 1 && idx < digitIdx
      hasInternationalPrefix =
        T.isPrefixOf "+" trimmed
          && maybe False (/= '0') (T.find isAsciiPhoneDigit trimmed)
   in
    if T.null onlyDigits
         || digitCount < 8
         || digitCount > 15
         || hasUnsafeChars
         || hasInvalidChars
         || not plusIsValid
         || not hasInternationalPrefix
      then Nothing
      else Just ("+" <> onlyDigits)

isAsciiPhoneDigit :: Char -> Bool
isAsciiPhoneDigit ch =
  ch >= '0' && ch <= '9'

isUnsafeAuthPhoneChar :: Char -> Bool
isUnsafeAuthPhoneChar ch =
  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

sessionServer :: ServerT Api.SessionAPI AppM
sessionServer =
       currentSessionMaybe
  :<|> currentPrivateReport
  :<|> logoutSession
  :<|> currentLocalePreferences
  :<|> updateLocalePreferences
  :<|> recordCurrencyConversion
  :<|> currentOnboardingProgress
  :<|> updateOnboardingIntent
  :<|> completeOnboarding
  :<|> reconcileOnboarding
  :<|> redeemArtistInvitation
  :<|> currentExperimentAssignment
  :<|> recordExperimentExposure

-- Provisioned on the private uploads volume, outside the static assets root.
-- Both reader IDs and the report travel together when the operator updates it.
data PrivateAccountReport = PrivateAccountReport (Int64, Int64) Value

instance FromJSON PrivateAccountReport where
  parseJSON = withObject "PrivateAccountReport" $ \doc ->
    PrivateAccountReport <$> doc .: "readers" <*> doc .: "report"

currentPrivateReport
  :: Maybe Text -> Maybe Text -> AppM (Headers '[Header "Cache-Control" Text] Value)
currentPrivateReport authorization cookie = do
  Env pool cfg <- ask
  user <- requireSessionUser cfg pool authorization cookie
  let noStore err = err { errHeaders = [("Cache-Control", "private, no-store")] }
      unavailable = noStore err503
      readReport = do
        loaded <- tryIOError (StrictBytes.readFile "uploads/private-reports/esteban-munoz.json")
        pure $ case loaded of
          Right bytes | Right (PrivateAccountReport (first, second) payload) <- eitherDecodeStrict' bytes
            , first > 0 && second > 0 && first /= second ->
                if fromSqlKey (auPartyId user) `elem` [first, second]
                  then Right payload else Left (noStore err404)
          _ -> Left unavailable
  result <- liftIO $ flip runSqlPool pool $ withCurrentAuthSession user $ do
    token <- maybe (pure Nothing) get (auApiTokenId user)
    if maybe False (isInteractiveSessionLabel . apiTokenLabel) token
      then liftIO readReport
      else pure (Left (noStore err404))
  either throwError (pure . addHeader ("private, no-store" :: Text))
    (fromMaybe (Left (noStore err401)) result)

onboardingIntentValues :: Set.Set Text
onboardingIntentValues = Set.fromList
  [ "events"
  , "follow_artists"
  , "artist_profile"
  , "internships"
  , "learning"
  , "professional_tools"
  ]

defaultArtistInvitationCampaign :: Text
defaultArtistInvitationCampaign = "tu_escena_conectada_piloto"

defaultArtistInvitationExpiryDays :: Int
defaultArtistInvitationExpiryDays = 30

maxArtistInvitationExpiryDays :: Int
maxArtistInvitationExpiryDays = 90

onboardingFirstValueValues :: Set.Set Text
onboardingFirstValueValues = Set.fromList onboardingFirstValuePriority

-- This order resolves the extremely rare case where two authoritative actions
-- have the same server timestamp. It is contract stability only: intent never
-- influences the choice and none of these values grants a role or permission.
onboardingFirstValuePriority :: [Text]
onboardingFirstValuePriority =
  [ "artist_followed"
  , "access_requested"
  , "event_saved"
  , "moment_reaction"
  ]

validateOnboardingIntent :: Text -> Either ServerError Text
validateOnboardingIntent raw =
  validateOnboardingValue "onboardingIntent" onboardingIntentValues raw

validateOnboardingFirstValue :: Text -> Either ServerError Text
validateOnboardingFirstValue raw =
  validateOnboardingValue "firstValue" onboardingFirstValueValues raw

-- An invitation is a personal, staff-issued link token (a random UUID). Public
-- campaign names are never accepted: anyone can read them from a shared URL.
validateArtistInvitation :: Text -> Either ServerError Text
validateArtistInvitation raw =
  case fromText (T.strip raw) of
    Just parsed
      | toText parsed /= "00000000-0000-0000-0000-000000000000" -> Right (toText parsed)
    _ ->
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "artistInvitation must be a personal invitation link token")
        }

-- Only this digest is stored, so a database read cannot recover a usable link.
artistInvitationTokenHash :: Text -> Text
artistInvitationTokenHash token =
  T.pack (show (CryptoHash.hash (TE.encodeUtf8 token) :: CryptoHash.Digest CryptoHash.SHA256))

validateArtistInvitationLinkCreate
  :: ArtistInvitationLinkCreate
  -> Either ServerError (Text, Text, Int)
validateArtistInvitationLinkCreate ArtistInvitationLinkCreate{..} = do
  let label = T.strip ailcInviteeLabel
      campaign = maybe defaultArtistInvitationCampaign (T.toLower . T.strip) ailcCampaign
      days = fromMaybe defaultArtistInvitationExpiryDays ailcExpiresInDays
      reject message = Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 message) }
  when (T.null label || T.length label > 120 || T.any isControl label) $
    reject "inviteeLabel must be 1 to 120 characters without control characters"
  when (T.null campaign || T.length campaign > 80 || T.any (not . campaignChar) campaign) $
    reject "campaign must be 1 to 80 lowercase letters, digits or underscores"
  when (days < 1 || days > maxArtistInvitationExpiryDays) $
    reject "expiresInDays must be between 1 and 90"
  pure (label, campaign, days)
  where
    campaignChar c = isAsciiLower c || isDigit c || c == '_'

artistInvitationStatus :: UTCTime -> UTCTime -> Maybe UTCTime -> Maybe UTCTime -> Text
artistInvitationStatus now expiresAt redeemedAt revokedAt
  | isJust redeemedAt = "redeemed"
  | isJust revokedAt = "revoked"
  | expiresAt <= now = "expired"
  | otherwise = "active"

validateOnboardingValue :: Text -> Set.Set Text -> Text -> Either ServerError Text
validateOnboardingValue fieldName allowed raw =
  let normalized = T.toLower (T.strip raw)
  in if normalized `Set.member` allowed
       then Right normalized
       else Left err400
         { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " is unsupported"))
         }

newUserOnboardingWindow :: NominalDiffTime
newUserOnboardingWindow = 24 * 60 * 60

singleFeatureOnboardingExperimentId :: Text
singleFeatureOnboardingExperimentId = "single-feature-onboarding-v1"

singleFeatureOnboardingExperimentVersion :: Int
singleFeatureOnboardingExperimentVersion = 1

experimentVariantForParty :: PartyId -> Text
experimentVariantForParty partyIdValue =
  if fromSqlKey partyIdValue `mod` 2 == 0
    then "treatment_singlefeature"
    else "control"

isOnboardingEligible :: UTCTime -> Maybe UTCTime -> Maybe UTCTime -> Bool
isOnboardingEligible now mSignupAt mCompletedAt =
  isNothing mCompletedAt
    && maybe False (\signupAt -> signupAt <= now && now <= addUTCTime newUserOnboardingWindow signupAt) mSignupAt

onboardingProgressToDTO
  :: UTCTime
  -> Maybe (Entity UserOnboardingProgress)
  -> OnboardingProgressDTO
onboardingProgressToDTO now mProgress =
  case entityVal <$> mProgress of
    Nothing -> OnboardingProgressDTO
      { eligible = False
      , signupCompletedAt = Nothing
      , onboardingIntent = Nothing
      , completedAt = Nothing
      , firstValue = Nothing
      , firstValueCompletedAt = Nothing
      , updatedAt = Nothing
      }
    Just stored -> OnboardingProgressDTO
      { eligible = isOnboardingEligible
          now
          (userOnboardingProgressSignupCompletedAt stored)
          (userOnboardingProgressCompletedAt stored)
      , signupCompletedAt = userOnboardingProgressSignupCompletedAt stored
      , onboardingIntent = userOnboardingProgressIntent stored
      , completedAt = userOnboardingProgressCompletedAt stored
      , firstValue = userOnboardingProgressFirstValue stored
      , firstValueCompletedAt = userOnboardingProgressFirstValueCompletedAt stored
      , updatedAt = Just (userOnboardingProgressUpdatedAt stored)
      }

pausedExperimentAssignment :: Bool -> ExperimentAssignmentDTO
pausedExperimentAssignment enabledValue =
  ExperimentAssignmentDTO
    { experimentId = singleFeatureOnboardingExperimentId
    , experimentVersion = singleFeatureOnboardingExperimentVersion
    , experimentEnabled = enabledValue
    , experimentEligible = False
    , variant = "control"
    , assignedAt = Nothing
    , eligibleUntil = Nothing
    , exposedAt = Nothing
    , newlyAssigned = False
    }

experimentAssignmentToDTO
  :: Bool
  -> Bool
  -> Bool
  -> UserExperimentAssignment
  -> ExperimentAssignmentDTO
experimentAssignmentToDTO enabledValue eligibleValue newlyAssignedValue stored =
  ExperimentAssignmentDTO
    { experimentId = userExperimentAssignmentExperimentId stored
    , experimentVersion = userExperimentAssignmentExperimentVersion stored
    , experimentEnabled = enabledValue
    , experimentEligible = eligibleValue
    , variant = userExperimentAssignmentVariant stored
    , assignedAt = Just (userExperimentAssignmentAssignedAt stored)
    , eligibleUntil = Just (userExperimentAssignmentEligibleUntil stored)
    , exposedAt = userExperimentAssignmentExposedAt stored
    , newlyAssigned = newlyAssignedValue
    }

resolveExperimentAssignment
  :: Bool
  -> PartyId
  -> UTCTime
  -> SqlPersistT IO ExperimentAssignmentDTO
resolveExperimentAssignment enabledValue partyIdValue now
  | not enabledValue = pure (pausedExperimentAssignment False)
  | otherwise = do
      mProgress <- getBy (UniqueUserOnboardingProgress partyIdValue)
      let progressEligible = case entityVal <$> mProgress of
            Just progress ->
              isOnboardingEligible
                now
                (userOnboardingProgressSignupCompletedAt progress)
                (userOnboardingProgressCompletedAt progress)
            Nothing -> False
          mSignupAt = mProgress >>= userOnboardingProgressSignupCompletedAt . entityVal
      existing <- getBy
        ( UniqueUserExperimentAssignment
            partyIdValue
            singleFeatureOnboardingExperimentId
            singleFeatureOnboardingExperimentVersion
        )
      case (existing, mSignupAt, progressEligible) of
        (Just (Entity _ stored), _, _) ->
          pure $ experimentAssignmentToDTO
            True
            (progressEligible && now <= userExperimentAssignmentEligibleUntil stored)
            False
            stored
        (Nothing, Just signupAt, True) -> do
          let eligibleUntilValue = addUTCTime newUserOnboardingWindow signupAt
              assignmentValue =
                UserExperimentAssignment
                  { userExperimentAssignmentPartyId = partyIdValue
                  , userExperimentAssignmentExperimentId = singleFeatureOnboardingExperimentId
                  , userExperimentAssignmentExperimentVersion = singleFeatureOnboardingExperimentVersion
                  , userExperimentAssignmentVariant = experimentVariantForParty partyIdValue
                  , userExperimentAssignmentAssignedAt = now
                  , userExperimentAssignmentEligibleUntil = eligibleUntilValue
                  , userExperimentAssignmentExposedAt = Nothing
                  }
          inserted <- insertUnique assignmentValue
          stored <- getBy
            ( UniqueUserExperimentAssignment
                partyIdValue
                singleFeatureOnboardingExperimentId
                singleFeatureOnboardingExperimentVersion
            )
          pure $ case stored of
            Just (Entity _ value) ->
              experimentAssignmentToDTO True True (isJust inserted) value
            Nothing -> pausedExperimentAssignment True
        _ -> pure (pausedExperimentAssignment True)

-- Serialize assignment/exposure with completion on the same persisted progress row.
-- The no-op update is portable to PostgreSQL and SQLite and acquires the write lock
-- without overwriting signup, completion, intent, or timestamps. Paused requests
-- perform no writes. Read the clock after waiting for the lock so expired cohorts
-- cannot be admitted using a timestamp captured before contention.
withExperimentProgress
  :: Bool
  -> PartyId
  -> (UTCTime -> SqlPersistT IO a)
  -> SqlPersistT IO a
withExperimentProgress enabledValue partyIdValue action = do
  when enabledValue $
    rawExecute
      "UPDATE user_onboarding_progress SET party_id = party_id WHERE party_id = ?"
      [toPersistValue partyIdValue]
  now <- liftIO getCurrentTime
  action now

requireSupportedExperiment :: Text -> AppM ()
requireSupportedExperiment rawExperimentId =
  unless (T.strip rawExperimentId == singleFeatureOnboardingExperimentId) $
    throwError err404 {errBody = "Experiment not found"}

currentExperimentAssignment
  :: Maybe Text
  -> Maybe Text
  -> Text
  -> AppM ExperimentAssignmentDTO
currentExperimentAssignment mAuthorizationHeader mCookieHeader rawExperimentId = do
  requireSupportedExperiment rawExperimentId
  Env pool cfg <- ask
  user <- requireSessionUser cfg pool mAuthorizationHeader mCookieHeader
  let enabled = singleFeatureOnboardingExperimentEnabled cfg
  liftIO $ flip runSqlPool pool $
    withExperimentProgress enabled (auPartyId user) $
      resolveExperimentAssignment enabled (auPartyId user)

recordExperimentExposure
  :: Maybe Text
  -> Maybe Text
  -> Text
  -> AppM ExperimentExposureResult
recordExperimentExposure mAuthorizationHeader mCookieHeader rawExperimentId = do
  requireSupportedExperiment rawExperimentId
  Env pool cfg <- ask
  user <- requireSessionUser cfg pool mAuthorizationHeader mCookieHeader
  (assignmentValue, newlyExposedValue) <- liftIO $ flip runSqlPool pool $
   withExperimentProgress (singleFeatureOnboardingExperimentEnabled cfg) (auPartyId user) $ \now -> do
    resolved <- resolveExperimentAssignment
      (singleFeatureOnboardingExperimentEnabled cfg)
      (auPartyId user)
      now
    if not (experimentEnabled resolved && experimentEligible resolved)
      then pure (resolved, False)
      else do
        changed <- updateWhereCount
          [ UserExperimentAssignmentPartyId ==. auPartyId user
          , UserExperimentAssignmentExperimentId ==. singleFeatureOnboardingExperimentId
          , UserExperimentAssignmentExperimentVersion ==. singleFeatureOnboardingExperimentVersion
          , UserExperimentAssignmentExposedAt ==. Nothing
          , UserExperimentAssignmentEligibleUntil >=. now
          ]
          [UserExperimentAssignmentExposedAt =. Just now]
        refreshed <- getBy
          ( UniqueUserExperimentAssignment
              (auPartyId user)
              singleFeatureOnboardingExperimentId
              singleFeatureOnboardingExperimentVersion
          )
        pure
          ( maybe resolved
              (\(Entity _ stored) -> experimentAssignmentToDTO True True False stored)
              refreshed
          , changed == 1
          )
  pure ExperimentExposureResult
    { assignment = assignmentValue
    , newlyExposed = newlyExposedValue
    }

initialOnboardingProgress
  :: PartyId
  -> Maybe UTCTime
  -> Maybe Text
  -> UTCTime
  -> UserOnboardingProgress
initialOnboardingProgress partyIdValue mSignupAt mIntent now = UserOnboardingProgress
  { userOnboardingProgressPartyId = partyIdValue
  , userOnboardingProgressSignupCompletedAt = mSignupAt
  , userOnboardingProgressIntent = mIntent
  , userOnboardingProgressCompletedAt = Nothing
  , userOnboardingProgressFirstValue = Nothing
  , userOnboardingProgressFirstValueCompletedAt = Nothing
  , userOnboardingProgressUpdatedAt = now
  }

storeOnboardingIntent
  :: PartyId
  -> Text
  -> UTCTime
  -> SqlPersistT IO (Entity UserOnboardingProgress)
storeOnboardingIntent partyIdValue intentValue now =
  upsertBy
    (UniqueUserOnboardingProgress partyIdValue)
    (initialOnboardingProgress partyIdValue Nothing (Just intentValue) now)
    [ UserOnboardingProgressIntent =. Just intentValue
    , UserOnboardingProgressUpdatedAt =. now
    ]

initializeSignupOnboarding
  :: PartyId
  -> Maybe Text
  -> UTCTime
  -> SqlPersistT IO ()
initializeSignupOnboarding partyIdValue intentValue now = do
  void $ upsertBy
    (UniqueUserOnboardingProgress partyIdValue)
    (initialOnboardingProgress partyIdValue (Just now) intentValue now)
    [ UserOnboardingProgressSignupCompletedAt =. Just now
    , UserOnboardingProgressIntent =. intentValue
    , UserOnboardingProgressCompletedAt =. Nothing
    , UserOnboardingProgressFirstValue =. Nothing
    , UserOnboardingProgressFirstValueCompletedAt =. Nothing
    , UserOnboardingProgressUpdatedAt =. now
    ]

currentOnboardingProgress :: Maybe Text -> Maybe Text -> AppM OnboardingProgressDTO
currentOnboardingProgress mAuthorizationHeader mCookieHeader = do
  Env pool cfg <- ask
  user <- requireSessionUser cfg pool mAuthorizationHeader mCookieHeader
  now <- liftIO getCurrentTime
  mProgress <- liftIO $ flip runSqlPool pool $
    getBy (UniqueUserOnboardingProgress (auPartyId user))
  pure (onboardingProgressToDTO now mProgress)

updateOnboardingIntent
  :: Maybe Text
  -> Maybe Text
  -> OnboardingIntentUpdate
  -> AppM OnboardingProgressDTO
updateOnboardingIntent mAuthorizationHeader mCookieHeader OnboardingIntentUpdate{onboardingIntent = rawIntent} = do
  intentValue <- either throwError pure (validateOnboardingIntent rawIntent)
  Env pool cfg <- ask
  user <- requireSessionUser cfg pool mAuthorizationHeader mCookieHeader
  now <- liftIO getCurrentTime
  progressEntity <- liftIO $ flip runSqlPool pool $
    storeOnboardingIntent (auPartyId user) intentValue now
  pure (onboardingProgressToDTO now (Just progressEntity))

redeemArtistInvitation
  :: Maybe Text
  -> Maybe Text
  -> ArtistInvitationRedeemRequest
  -> AppM SessionResponse
redeemArtistInvitation
  mAuthorizationHeader
  mCookieHeader
  ArtistInvitationRedeemRequest{artistInvitation = rawInvitation}
  = do
      invitationToken <- either throwError pure (validateArtistInvitation rawInvitation)
      Env pool cfg <- ask
      user <- requireSessionUser cfg pool mAuthorizationHeader mCookieHeader
      token <-
        either
          (\message -> throwError err401 { errBody = BL.fromStrict (TE.encodeUtf8 message) })
          pure
          (extractTokenFromHeaders cfg mAuthorizationHeader mCookieHeader)
      now <- liftIO getCurrentTime
      let partyKey = fromSqlKey (auPartyId user)
      result <- liftIO $ flip runSqlPool pool $ do
        -- Claim atomically: a link binds to the first account that redeems it.
        -- Re-redeeming by that same account is idempotent; anyone else is refused.
        claimed <- rawSql
          "UPDATE artist_invitation_link \
          \SET redeemed_by_party_id = ?, redeemed_at = COALESCE(redeemed_at, ?) \
          \WHERE token_sha256 = ? AND revoked_at IS NULL AND expires_at > ? \
          \AND (redeemed_by_party_id IS NULL OR redeemed_by_party_id = ?) \
          \RETURNING id"
          [ toPersistValue partyKey
          , toPersistValue now
          , PersistText (artistInvitationTokenHash invitationToken)
          , toPersistValue now
          , toPersistValue partyKey
          ]
        case claimed of
          [] -> pure (Left err404
            { errBody = "This invitation link is invalid, expired, revoked or already used" })
          (Single (invitationId :: Int64) : _) -> do
            roleResult <- applySecurityRoleAssignmentPolicy
              "artist.invitation.artist"
              (auPartyId user)
              False
              (Just (auPartyId user))
              "artist-invitation-link"
              ( "artist-invitation:"
                  <> T.pack (show invitationId)
                  <> ":"
                  <> T.pack (show partyKey)
              )
              now
            case roleResult of
              Left policyError -> do
                transactionUndo
                pure (Left err503 { errBody = BL.fromStrict (TE.encodeUtf8 policyError) })
              Right _ -> do
                void (storeOnboardingIntent (auPartyId user) "artist_profile" now)
                mRefreshedUser <- loadAuthedUser token
                case mRefreshedUser of
                  Nothing -> do
                    transactionUndo
                    pure (Left err503 { errBody = "Failed to reload the invited artist session" })
                  Just refreshedUser -> do
                    mUsername <- lookupUsernameFromToken token
                    Right <$> buildSessionResponse cfg mUsername refreshedUser
      either throwError pure result

artistInvitationsServer :: AuthedUser -> ServerT Api.ArtistInvitationsAPI AppM
artistInvitationsServer user =
       listInvitations
  :<|> createInvitation
  :<|> revokeInvitation
  where
    -- Strict admins only: ModuleAdmin alone is also granted to Studio Manager
    -- and Webmaster roles, and a redeemed link assigns the Artist role.
    requireIssuer = do
      either throwError pure (validateModuleAccess ModuleAdmin user)
      unless (hasStrictAdminAccess user) $
        throwError err403 { errBody = "Only administrators can manage artist invitation links" }

    listInvitations = do
      requireIssuer
      Env pool _ <- ask
      now <- liftIO getCurrentTime
      liftIO $ flip runSqlPool pool $ loadArtistInvitationLinks now Nothing

    createInvitation payload = do
      requireIssuer
      (label, campaign, days) <- either throwError pure (validateArtistInvitationLinkCreate payload)
      Env pool _ <- ask
      now <- liftIO getCurrentTime
      invitationToken <- liftIO (toText <$> nextRandom)
      let expiresAt = addUTCTime (fromIntegral (days * 86400)) now
      rows <- liftIO $ flip runSqlPool pool $ do
        inserted <- rawSql
          "INSERT INTO artist_invitation_link \
          \(token_sha256, campaign, invitee_label, created_by_party_id, created_at, expires_at) \
          \VALUES (?, ?, ?, ?, ?, ?) RETURNING id"
          [ PersistText (artistInvitationTokenHash invitationToken)
          , PersistText campaign
          , PersistText label
          , toPersistValue (fromSqlKey (auPartyId user))
          , toPersistValue now
          , toPersistValue expiresAt
          ]
        case inserted of
          (Single (invitationId :: Int64) : _) -> loadArtistInvitationLinks now (Just invitationId)
          [] -> pure []
      case rows of
        (invitation : _) -> pure ArtistInvitationLinkIssued
          { ailiInvitation = invitation
          , ailiToken = invitationToken
          }
        [] -> throwError err503 { errBody = "Failed to issue the invitation link" }

    revokeInvitation invitationId = do
      requireIssuer
      Env pool _ <- ask
      now <- liftIO getCurrentTime
      rows <- liftIO $ flip runSqlPool pool $ do
        _ <- rawExecute
          "UPDATE artist_invitation_link SET revoked_at = COALESCE(revoked_at, ?) \
          \WHERE id = ? AND redeemed_at IS NULL"
          [toPersistValue now, toPersistValue invitationId]
        loadArtistInvitationLinks now (Just invitationId)
      case rows of
        (invitation : _)
          | ailStatus invitation == "redeemed" ->
              throwError err409 { errBody = "A redeemed invitation link cannot be revoked" }
          | otherwise -> pure invitation
        [] -> throwError err404 { errBody = "Invitation link not found" }

loadArtistInvitationLinks :: UTCTime -> Maybe Int64 -> SqlPersistT IO [ArtistInvitationLinkDTO]
loadArtistInvitationLinks now mInvitationId = do
  rows <- rawSql
    ( "SELECT l.id, l.invitee_label, l.campaign, l.created_at, l.expires_at, \
      \l.redeemed_at, l.redeemed_by_party_id, p.display_name, l.revoked_at \
      \FROM artist_invitation_link l \
      \LEFT JOIN party p ON p.id = l.redeemed_by_party_id "
        <> maybe "ORDER BY l.created_at DESC, l.id DESC LIMIT 200" (const "WHERE l.id = ?") mInvitationId
    )
    (maybe [] (\invitationId -> [toPersistValue invitationId]) mInvitationId)
  pure (map toDTO rows)
  where
    toDTO
      ( (Single invitationId, Single label, Single campaign)
      , (Single createdAt, Single expiresAt, Single redeemedAt)
      , (Single redeemedBy, Single redeemedByName, Single revokedAt)
      ) =
        ArtistInvitationLinkDTO
          { ailId = invitationId
          , ailInviteeLabel = label
          , ailCampaign = campaign
          , ailStatus = artistInvitationStatus now expiresAt redeemedAt revokedAt
          , ailCreatedAt = createdAt
          , ailExpiresAt = expiresAt
          , ailRedeemedAt = redeemedAt
          , ailRedeemedByPartyId = redeemedBy
          , ailRedeemedByName = redeemedByName
          , ailRevokedAt = revokedAt
          }

completeOnboarding
  :: Maybe Text
  -> Maybe Text
  -> OnboardingCompletionRequest
  -> AppM OnboardingCompletionResult
completeOnboarding mAuthorizationHeader mCookieHeader OnboardingCompletionRequest{firstValue = rawFirstValue} = do
  firstValueValue <- traverse (either throwError pure . validateOnboardingFirstValue) rawFirstValue
  Env pool cfg <- ask
  user <- requireSessionUser cfg pool mAuthorizationHeader mCookieHeader
  now <- liftIO getCurrentTime
  (mProgress, newlyCompletedValue) <- liftIO $ flip runSqlPool pool $ do
    existing <- getBy (UniqueUserOnboardingProgress (auPartyId user))
    case existing of
      Nothing -> pure (Nothing, False)
      Just entity@(Entity _ stored)
        | isJust (userOnboardingProgressCompletedAt stored) ->
              pure (Just entity, False)
        | otherwise -> do
            inferred <- inferOnboardingFirstValueEvidence
              (auPartyId user)
              (userOnboardingProgressSignupCompletedAt stored)
              now
            case inferred of
              Just evidence -> finishOnboardingProgress now entity (Just evidence)
              Nothing
                | isNothing firstValueValue
                  && isOnboardingEligible now
                    (userOnboardingProgressSignupCompletedAt stored)
                    Nothing ->
                      finishOnboardingProgress now entity Nothing
                | otherwise -> pure (Just entity, False)
  pure OnboardingCompletionResult
    { progress = onboardingProgressToDTO now mProgress
    , newlyCompleted = newlyCompletedValue
    }

reconcileOnboarding
  :: Maybe Text
  -> Maybe Text
  -> AppM OnboardingCompletionResult
reconcileOnboarding mAuthorizationHeader mCookieHeader = do
  Env pool cfg <- ask
  user <- requireSessionUser cfg pool mAuthorizationHeader mCookieHeader
  now <- liftIO getCurrentTime
  (mProgress, newlyCompletedValue) <- liftIO $ flip runSqlPool pool $ do
    existing <- getBy (UniqueUserOnboardingProgress (auPartyId user))
    case existing of
      Nothing -> pure (Nothing, False)
      Just entity@(Entity _ stored)
        | isJust (userOnboardingProgressCompletedAt stored) ->
            pure (Just entity, False)
        | otherwise -> do
            inferred <- inferOnboardingFirstValueEvidence
              (auPartyId user)
              (userOnboardingProgressSignupCompletedAt stored)
              now
            case inferred of
              Nothing -> pure (Just entity, False)
              Just evidence -> finishOnboardingProgress now entity (Just evidence)
  pure OnboardingCompletionResult
    { progress = onboardingProgressToDTO now mProgress
    , newlyCompleted = newlyCompletedValue
    }

finishOnboardingProgress
  :: UTCTime
  -> Entity UserOnboardingProgress
  -> Maybe (Text, UTCTime)
  -> SqlPersistT IO (Maybe (Entity UserOnboardingProgress), Bool)
finishOnboardingProgress now (Entity progressId _) mFirstValueEvidence = do
  changed <- updateWhereCount
    [ UserOnboardingProgressId ==. progressId
    , UserOnboardingProgressCompletedAt ==. Nothing
    ]
    [ UserOnboardingProgressCompletedAt =. Just now
    , UserOnboardingProgressFirstValue =. (fst <$> mFirstValueEvidence)
    , UserOnboardingProgressFirstValueCompletedAt =. (snd <$> mFirstValueEvidence)
    , UserOnboardingProgressUpdatedAt =. now
    ]
  refreshed <- get progressId
  pure (Entity progressId <$> refreshed, changed == 1)

inferOnboardingFirstValueEvidence
  :: PartyId
  -> Maybe UTCTime
  -> UTCTime
  -> SqlPersistT IO (Maybe (Text, UTCTime))
inferOnboardingFirstValueEvidence partyIdValue mSignupAt now = do
  candidates <- forM (zip [0 :: Int ..] onboardingFirstValuePriority) $
    \(priority, value) -> do
      occurredAt <- onboardingFirstValueEvidenceAt
        partyIdValue
        mSignupAt
        (Just value)
        now
      pure ((\timestamp -> (timestamp, priority, value)) <$> occurredAt)
  pure $ case catMaybes candidates of
    [] -> Nothing
    found ->
      let (occurredAt, _, value) = minimum found
      in Just (value, occurredAt)

-- Keep the client completion handshake so existing web/mobile analytics only emit
-- for the request that wins the transition. The supplied value is a validated
-- observation, not authority: all evidence is scanned so the earliest server value
-- wins races and takes precedence over an explicit exit. Delivery remains at-most-
-- once when a successful response is lost; a durable receipt is a separate contract.
onboardingFirstValueEvidenceAt
  :: PartyId
  -> Maybe UTCTime
  -> Maybe Text
  -> UTCTime
  -> SqlPersistT IO (Maybe UTCTime)
onboardingFirstValueEvidenceAt partyIdValue mSignupAt firstValueValue now =
  case (firstValueValue, mSignupAt) of
    (Just "artist_followed", Just signupAt) -> do
      let evidenceDeadline = min now (addUTCTime newUserOnboardingWindow signupAt)
      result <- selectFirst
        [ EngagementEventActorPartyId ==. Just partyIdValue
        , EngagementEventEntityType ==. "artist"
        , EngagementEventEventType ==. "follow"
        , EngagementEventCreatedAt >=. signupAt
        , EngagementEventCreatedAt <=. evidenceDeadline
        ]
        [Asc EngagementEventCreatedAt]
      pure (engagementEventCreatedAt . entityVal <$> result)
    (Just "artist_followed", Nothing) -> pure Nothing
    (Just "access_requested", Just signupAt) -> do
      let evidenceDeadline = min now (addUTCTime newUserOnboardingWindow signupAt)
      result <- selectFirst
        [ ME.FeatureAccessRequestRequesterPartyId ==. partyIdValue
        , ME.FeatureAccessRequestRequestedAt >=. signupAt
        , ME.FeatureAccessRequestRequestedAt <=. evidenceDeadline
        ]
        [Asc ME.FeatureAccessRequestRequestedAt]
      pure (ME.featureAccessRequestRequestedAt . entityVal <$> result)
    (Just "access_requested", Nothing) -> pure Nothing
    (Just "event_saved", Just signupAt) -> do
      let evidenceDeadline = min now (addUTCTime newUserOnboardingWindow signupAt)
      -- Decode before comparing: SQLite fixtures can contain both
      -- CURRENT_TIMESTAMP and Persistent UTCTime text encodings, while the
      -- production table is PostgreSQL. UTCTime comparison keeps one rule
      -- across both backends instead of relying on textual SQL ordering.
      evidence <- rawSql
        "SELECT audit.created_at FROM directory_audit_event audit WHERE audit.actor_party_id=? AND audit.action='favorite.saved' AND audit.entity_kind='event'"
        [toPersistValue partyIdValue]
        :: SqlPersistT IO [Single UTCTime]
      let inWindowTimes =
            [ occurredAt
            | Single occurredAt <- evidence
            , occurredAt >= signupAt
            , occurredAt <= evidenceDeadline
            ]
      pure $ case inWindowTimes of
        [] -> Nothing
        timestamps -> Just (minimum timestamps)
    (Just "event_saved", Nothing) -> pure Nothing
    (Just "moment_reaction", Just signupAt) -> do
      let evidenceDeadline = min now (addUTCTime newUserOnboardingWindow signupAt)
      result <- selectFirst
        [ EngagementEventActorPartyId ==. Just partyIdValue
        , EngagementEventEntityType ==. "event_moment"
        , EngagementEventEventType ==. "reaction_added"
        , EngagementEventCreatedAt >=. signupAt
        , EngagementEventCreatedAt <=. evidenceDeadline
        ]
        [Asc EngagementEventCreatedAt]
      pure (engagementEventCreatedAt . entityVal <$> result)
    (Just "moment_reaction", Nothing) -> pure Nothing
    (Nothing, _) -> pure (Just now)
    _ -> pure Nothing

authV1Server :: ServerT Api.AuthV1API AppM
authV1Server = signup :<|> passwordReset :<|> passwordResetConfirm :<|> changePassword

buildSessionResponse :: AppConfig -> Maybe Text -> AuthedUser -> SqlPersistT IO SessionResponse
buildSessionResponse cfg mResolvedUsername AuthedUser{..} = do
  mParty <- get auPartyId
  preferences <- loadLocalePreferences cfg auPartyId
  let fallbackUsername = "party-" <> T.pack (show (fromSqlKey auPartyId))
      usernameText = fromMaybe fallbackUsername (cleanOptional mResolvedUsername)
      displayNameText = fromMaybe usernameText (cleanOptional (M.partyDisplayName <$> mParty))
  pure SessionResponse
    { sessionUsername = usernameText
    , sessionDisplayName = displayNameText
    , sessionPartyId = fromSqlKey auPartyId
    , sessionRoles = auRoles
    , sessionModules = map moduleName (Set.toList auModules)
    , sessionFeatureFlags =
        [ "CONTEXTUAL_REPUTATION_ENABLED" | contextualReputationEnabled cfg ]
          <> ["EVENT_DISCOVERY_ENABLED" | eventDiscoveryEnabled cfg]
    , sessionPreferences = preferences
    }

currentSessionMaybe :: Maybe Text -> Maybe Text -> AppM (Maybe SessionResponse)
currentSessionMaybe mAuthorizationHeader mCookieHeader = do
  Env pool cfg <- ask
  case extractTokenFromHeaders cfg mAuthorizationHeader mCookieHeader of
    Left _ -> pure Nothing
    Right token ->
      liftIO $
        flip runSqlPool pool $ do
          mUser <- loadAuthedUser token
          case mUser of
            Nothing -> pure Nothing
            Just user -> do
              mUsername <- lookupUsernameFromToken token
              Just <$> buildSessionResponse cfg mUsername user

currentLocalePreferences :: Maybe Text -> Maybe Text -> AppM LocalePreferencesDTO
currentLocalePreferences mAuthorizationHeader mCookieHeader = do
  Env pool cfg <- ask
  user <- requireSessionUser cfg pool mAuthorizationHeader mCookieHeader
  liftIO $ flip runSqlPool pool $ loadLocalePreferences cfg (auPartyId user)

updateLocalePreferences
  :: Maybe Text
  -> Maybe Text
  -> LocalePreferencesUpdate
  -> AppM LocalePreferencesDTO
updateLocalePreferences mAuthorizationHeader mCookieHeader LocalePreferencesUpdate{..} = do
  Env pool cfg <- ask
  user <- requireSessionUser cfg pool mAuthorizationHeader mCookieHeader
  timezoneValue <- either throwError pure (validateConfiguredTimezone lpuTimezone)
  regionalValidation <- liftIO $ flip runSqlPool pool $ do
    localeResult <- validateActivePreferenceLocale lpuLocaleId
    currencyResult <- validateActivePreferenceCurrency lpuCurrencyId
    countryResult <- validateActivePreferenceCountry lpuCountryId
    pure $ (,,) <$> localeResult <*> currencyResult <*> countryResult
  ((localeIdValue, _), (currencyIdValue, _), countryValue) <- either throwError pure regionalValidation
  now <- liftIO getCurrentTime
  liftIO $ flip runSqlPool pool $ do
    mExistingPreferences <- getBy (UniqueUserLocalePreference (auPartyId user))
    let showEventRsvpsOnProfile =
          fromMaybe
            (maybe True (userLocalePreferenceShowEventRsvpsOnProfile . entityVal) mExistingPreferences)
            lpuShowEventRsvpsOnProfile
    _ <- upsert
      UserLocalePreference
        { userLocalePreferenceUserId = auPartyId user
        , userLocalePreferenceLocale = Nothing
        , userLocalePreferenceCurrency = Nothing
        , userLocalePreferenceTimezone = timezoneValue
        , userLocalePreferenceCountryCode = Nothing
        , userLocalePreferenceLocaleId = Just localeIdValue
        , userLocalePreferenceCurrencyId = Just currencyIdValue
        , userLocalePreferenceCountryId = countryValue
        , userLocalePreferenceShowEventRsvpsOnProfile = showEventRsvpsOnProfile
        , userLocalePreferenceUpdatedAt = now
        }
      [ UserLocalePreferenceLocale =. Nothing
      , UserLocalePreferenceCurrency =. Nothing
      , UserLocalePreferenceTimezone =. timezoneValue
      , UserLocalePreferenceCountryCode =. Nothing
      , UserLocalePreferenceLocaleId =. Just localeIdValue
      , UserLocalePreferenceCurrencyId =. Just currencyIdValue
      , UserLocalePreferenceCountryId =. countryValue
      , UserLocalePreferenceShowEventRsvpsOnProfile =. showEventRsvpsOnProfile
      , UserLocalePreferenceUpdatedAt =. now
      ]
    loadLocalePreferences cfg (auPartyId user)

recordCurrencyConversion
  :: Maybe Text
  -> Maybe Text
  -> CurrencyConversionAuditCreate
  -> AppM NoContent
recordCurrencyConversion mAuthorizationHeader mCookieHeader CurrencyConversionAuditCreate{..} = do
  Env pool cfg <- ask
  user <- requireSessionUser cfg pool mAuthorizationHeader mCookieHeader
  sourceCurrency <- either throwError pure (validateConfiguredCurrency (supportedCurrencies cfg) ccaSourceCurrency)
  targetCurrency <- either throwError pure (validateConfiguredCurrency (supportedCurrencies cfg) ccaTargetCurrency)
  let sourceLabel = T.strip ccaRateSource
  when (isNaN ccaExchangeRate || isInfinite ccaExchangeRate || ccaExchangeRate <= 0 || ccaExchangeRate > 1000000000) $
    throwError err400 { errBody = "exchangeRate must be finite and positive" }
  unless (not (T.null sourceLabel) && T.length sourceLabel <= 80) $
    throwError err400 { errBody = "rateSource is required and must be 80 characters or fewer" }
  now <- liftIO getCurrentTime
  liftIO $ flip runSqlPool pool $ insert_ CurrencyConversionAudit
    { currencyConversionAuditUserId = Just (auPartyId user)
    , currencyConversionAuditSourceCurrency = sourceCurrency
    , currencyConversionAuditTargetCurrency = targetCurrency
    , currencyConversionAuditSourceMinorUnits = ccaSourceMinorUnits
    , currencyConversionAuditTargetMinorUnits = ccaTargetMinorUnits
    , currencyConversionAuditExchangeRate = ccaExchangeRate
    , currencyConversionAuditRateSource = sourceLabel
    , currencyConversionAuditRateObservedAt = now
    , currencyConversionAuditCreatedAt = now
    }
  pure NoContent

requireSessionUser
  :: AppConfig
  -> ConnectionPool
  -> Maybe Text
  -> Maybe Text
  -> AppM AuthedUser
requireSessionUser cfg pool mAuthorizationHeader mCookieHeader = do
  token <-
    either
      (\message -> throwError err401 { errBody = BL.fromStrict (TE.encodeUtf8 message) })
      pure
      (extractTokenFromHeaders cfg mAuthorizationHeader mCookieHeader)
  mUser <- liftIO $ flip runSqlPool pool (loadAuthedUser token)
  maybe (throwError err401 { errBody = "Invalid or inactive session token" }) pure mUser

loadLocalePreferences :: AppConfig -> PartyId -> SqlPersistT IO LocalePreferencesDTO
loadLocalePreferences cfg partyIdValue = do
  mStored <- getBy (UniqueUserLocalePreference partyIdValue)
  case mStored of
    Nothing -> localePreferencesFromConfig cfg
    Just (Entity _ stored) -> do
      (localeIdValue, localeCode) <- resolveStoredLocale stored
      (currencyIdValue, currencyCode) <- resolveStoredCurrency stored
      mCountry <- traverse (get . Catalog.CountryReferenceKey) (userLocalePreferenceCountryId stored)
      let canonicalCountryCode = Catalog.countryReferenceAlpha2 <$> join mCountry
      pure LocalePreferencesDTO
        { lpLocaleId = localeIdValue
        , lpLocale = localeCode
        , lpCurrencyId = currencyIdValue
        , lpCurrency = currencyCode
        , lpTimezone = userLocalePreferenceTimezone stored
        , lpCountryId = userLocalePreferenceCountryId stored
        , lpCountryCode = canonicalCountryCode <|> userLocalePreferenceCountryCode stored
        , lpShowEventRsvpsOnProfile = userLocalePreferenceShowEventRsvpsOnProfile stored
        }
  where
    resolveStoredLocale stored =
      case userLocalePreferenceLocaleId stored of
        Nothing -> invalidStored "localeId"
        Just identifier -> do
          mItem <- get (Catalog.LocaleReferenceKey identifier)
          maybe (invalidStored "localeId") (\item -> pure (identifier, Catalog.localeReferenceCode item)) mItem
    resolveStoredCurrency stored =
      case userLocalePreferenceCurrencyId stored of
        Nothing -> invalidStored "currencyId"
        Just identifier -> do
          mItem <- get (Catalog.CurrencyReferenceKey identifier)
          maybe (invalidStored "currencyId") (\item -> pure (identifier, Catalog.currencyReferenceCode item)) mItem
    invalidStored fieldName =
      liftIO . ioError . userError $
        "Stored user locale preference is missing canonical " <> fieldName

localePreferencesFromConfig :: AppConfig -> SqlPersistT IO LocalePreferencesDTO
localePreferencesFromConfig cfg = do
  localeResult <- resolveConfiguredDefaultLocale (defaultLocale cfg)
  currencyResult <- resolveConfiguredDefaultCurrency (defaultCurrency cfg)
  (localeIdValue, localeCode) <- either (const (invalidDefault "locale")) pure localeResult
  (currencyIdValue, currencyCode) <- either (const (invalidDefault "currency")) pure currencyResult
  pure LocalePreferencesDTO
    { lpLocaleId = localeIdValue
    , lpLocale = localeCode
    , lpCurrencyId = currencyIdValue
    , lpCurrency = currencyCode
    , lpTimezone = defaultTimezone cfg
    , lpCountryId = Nothing
    , lpCountryCode = Nothing
    , lpShowEventRsvpsOnProfile = True
    }
  where
    invalidDefault kind = liftIO . ioError . userError $
      "Configured default " <> kind <> " is not an active deployment-enabled persisted reference"

validateConfiguredCurrency :: [Text] -> Text -> Either ServerError Text
validateConfiguredCurrency supported raw =
  case normalizeCurrencyCode raw of
    Just currency | currency `elem` supported -> Right currency
    _ -> Left err400
      { errBody = BL.fromStrict $ TE.encodeUtf8 $
          "Unsupported currency. Supported currencies: " <> T.intercalate ", " supported
      }

validateActivePreferenceLocale
  :: UUID
  -> SqlPersistT IO (Either ServerError (UUID, Text))
validateActivePreferenceLocale localeId = do
  mLocale <- get (Catalog.LocaleReferenceKey localeId)
  mEnablement <- getBy (Catalog.UniqueDeploymentLocale "default" (Catalog.LocaleReferenceKey localeId))
  pure $ case (mLocale, mEnablement) of
    (Just locale, Just (Entity _ enablement))
      | Catalog.localeReferenceActive locale
      , isNothing (Catalog.localeReferenceDeprecatedAt locale)
      , Catalog.deploymentLocaleEnablementEnabled enablement ->
          Right (localeId, Catalog.localeReferenceCode locale)
    _ -> Left err400 { errBody = "localeId must reference an active deployment-enabled locale" }

validateActivePreferenceCurrency
  :: UUID
  -> SqlPersistT IO (Either ServerError (UUID, Text))
validateActivePreferenceCurrency currencyId = do
  mCurrency <- get (Catalog.CurrencyReferenceKey currencyId)
  mEnablement <- getBy (Catalog.UniqueDeploymentCurrency "default" (Catalog.CurrencyReferenceKey currencyId))
  pure $ case (mCurrency, mEnablement) of
    (Just currency, Just (Entity _ enablement))
      | Catalog.currencyReferenceActive currency
      , isNothing (Catalog.currencyReferenceDeprecatedAt currency)
      , Catalog.deploymentCurrencyEnablementEnabled enablement ->
          Right (currencyId, Catalog.currencyReferenceCode currency)
    _ -> Left err400 { errBody = "currencyId must reference an active deployment-enabled currency" }

resolveConfiguredDefaultLocale
  :: Text
  -> SqlPersistT IO (Either ServerError (UUID, Text))
resolveConfiguredDefaultLocale code = do
  mLocale <- getBy (Catalog.UniqueLocaleReferenceCode code)
  case mLocale of
    Nothing -> pure (Left err500)
    Just (Entity (Catalog.LocaleReferenceKey localeId) _) -> validateActivePreferenceLocale localeId

resolveConfiguredDefaultCurrency
  :: Text
  -> SqlPersistT IO (Either ServerError (UUID, Text))
resolveConfiguredDefaultCurrency code = do
  mCurrency <- getBy (Catalog.UniqueCurrencyReferenceCode code)
  case mCurrency of
    Nothing -> pure (Left err500)
    Just (Entity (Catalog.CurrencyReferenceKey currencyId) _) -> validateActivePreferenceCurrency currencyId

validateConfiguredTimezone :: Text -> Either ServerError Text
validateConfiguredTimezone raw =
  maybe
    (Left err400 { errBody = "timezone must be UTC or a valid IANA area/location name" })
    Right
    (normalizeTimeZone raw)

validateActivePreferenceCountry
  :: Maybe UUID
  -> SqlPersistT IO (Either ServerError (Maybe UUID))
validateActivePreferenceCountry Nothing = pure (Right Nothing)
validateActivePreferenceCountry requested@(Just countryId) = do
  mCountry <- get (Catalog.CountryReferenceKey countryId)
  pure $ case mCountry of
    Just country
      | Catalog.countryReferenceActive country
      , isNothing (Catalog.countryReferenceDeprecatedAt country) -> Right requested
    _ -> Left err400 { errBody = "countryId must reference an active country" }

logoutSession :: Maybe Text -> Maybe Text -> AppM (Api.SessionCookieHeaders NoContent)
logoutSession mAuthorizationHeader mCookieHeader = do
  Env pool cfg <- ask
  let presentedTokens =
        nub . mapMaybe (either (const Nothing) Just) $
          [ extractTokenFromHeaders cfg mAuthorizationHeader Nothing
          , extractTokenFromHeaders cfg Nothing mCookieHeader
          ]
  unless (null presentedTokens) . liftIO . flip runSqlPool pool $
    forM_ presentedTokens $ \tokenValue -> do
      mToken <- getBy (UniqueApiToken tokenValue)
      for_ mToken $ \(Entity tokenId storedToken) ->
        when (apiTokenActive storedToken) $
          update tokenId [ApiTokenActive =. False]
  pure (addHeader (clearSessionCookieHeader cfg) NoContent)

withSessionCookie :: LoginResponse -> AppM (Api.SessionCookieHeaders LoginResponse)
withSessionCookie response@LoginResponse{token = sessionToken} = do
  cfg <- asks envConfig
  pure (addHeader (sessionCookieHeader cfg sessionToken) response)

recordAuthActivity :: Text -> LoginResponse -> Maybe Text -> Maybe Bool -> AppM ()
recordAuthActivity actionName LoginResponse{partyId = responsePartyId} acceptedTermsVersion marketingConsent = do
  Env pool _ <- ask
  let actorId = toSqlKey responsePartyId :: PartyId
      entityId = T.pack (show responsePartyId)
  liftIO $ bestEffortActivity (LogBuf.addLog LogBuf.LogWarning) $
    flip runSqlPool pool $
      recordUserActivity
        (Just actorId)
        "auth"
        entityId
        actionName
        (Just (object
          [ "partyId" .= responsePartyId
          , "termsVersion" .= acceptedTermsVersion
          , "marketingOptIn" .= marketingConsent
          ]))

recordAccountCreationConsent :: PartyId -> Text -> Text -> Maybe Bool -> SqlPersistT IO ()
recordAccountCreationConsent actorId signupMethod acceptedTermsVersion marketingConsent = do
  let partyIdValue = fromSqlKey actorId :: Int64
  recordUserActivity
    (Just actorId)
    "auth"
    (T.pack (show partyIdValue))
    "account_consent_recorded"
    (Just (object
      [ "partyId" .= partyIdValue
      , "signupMethod" .= signupMethod
      , "termsVersion" .= acceptedTermsVersion
      , "marketingOptIn" .= marketingConsent
      ]))

login :: Maybe Text -> SockAddr -> LoginRequest -> AppM (Api.SessionCookieHeaders LoginResponse)
login forwardedFor peer rawRequest = do
  LoginRequest{..} <- either throwError pure (validateLoginRequest rawRequest)
  Env pool cfg <- ask
  address <- liftIO (ClientAddress.clientAddressKey peer forwardedFor)
  attemptedAt <- liftIO getCurrentTime
  outcome <- liftIO $ flip runSqlPool pool $
    underLoginAttemptLimit username address attemptedAt (either (== loginInvalidMessage) (const False))
      (runLogin (sessionTokenTtlFromConfig cfg) username password)
  result <- maybe (throwError (authThrottleRefusal Throttle.ThrottleLoginFailure attemptedAt)) pure outcome
  case result of
    Left msg ->
      throwError err401 { errBody = BL.fromStrict (TE.encodeUtf8 msg) }
    Right res -> do
      recordAuthActivity "login_password" res Nothing Nothing
      withSessionCookie res

-- | Run a password check under the login attempt limit.
--
-- Temporary lockout: once the failures recorded on any of the three counters
-- (identifier at this address, this address, identifier) use up the window's
-- limit, nothing is checked until the window ends and the answer is 'Nothing'.
-- The count check, the password check and the failure count run in the
-- caller's transaction under the three counters' advisory locks, taken in a
-- fixed order and before any other lock, so concurrent attempts cannot all
-- pass a count read before any of them recorded its failure.
underLoginAttemptLimit
  :: Text -> Text -> UTCTime -> (a -> Bool) -> SqlPersistT IO a -> SqlPersistT IO (Maybe a)
underLoginAttemptLimit identifier address attemptedAt passwordRefused check = do
  let counters = [minBound .. maxBound] :: [Throttle.LoginCounter]
  mapM_ (\counter -> Throttle.lockLoginCounter counter identifier address) counters
  recordedFailures <- mapM
    (\counter -> (,) counter <$> Throttle.readLoginCounter counter identifier address attemptedAt)
    counters
  if Throttle.loginCountersLockedOut recordedFailures
    then pure Nothing
    else do
      attempt <- check
      when (passwordRefused attempt) $
        mapM_ (\counter -> void (Throttle.consumeLoginCounter counter identifier address attemptedAt)) counters
      pure (Just attempt)

-- | A provider sign-in that carries an account password (@linkAccount@) is a
-- password check like any other and runs under the same limit and the same
-- counters as password login; without one it checks no password and is not
-- limited. A refused link counts as a failed attempt for the named account.
providerLoginUnderAttemptLimit
  :: Text -> UTCTime -> Maybe LoginRequest -> SqlPersistT IO (Either Text a) -> SqlPersistT IO (Maybe (Either Text a))
providerLoginUnderAttemptLimit address attemptedAt linkProof complete =
  case linkProof of
    Nothing -> Just <$> complete
    Just LoginRequest{username = accountName} ->
      underLoginAttemptLimit accountName address attemptedAt (either (== providerLinkRefusedMessage) (const False)) complete

providerLinkRefusedMessage :: Text
providerLinkRefusedMessage = "Unable to connect this account"

-- | 429 with the seconds left in the current window.
authThrottleRefusal :: Throttle.AuthThrottleScope -> UTCTime -> ServerError
authThrottleRefusal scope now =
  err429
    { errBody = "Too many attempts; try again later"
    , errHeaders =
        [ ("Retry-After", BS8.pack (show (Throttle.authThrottleRetryAfterSeconds scope now)))
        , ("Cache-Control", "no-store")
        ]
    }

googleLogin :: Maybe Text -> SockAddr -> GoogleLoginRequest -> AppM (Api.SessionCookieHeaders LoginResponse)
googleLogin forwardedFor peer GoogleLoginRequest{..} = do
  tokenClean <- either throwError pure (validateGoogleIdTokenInput idToken)
  acceptedTermsVersion <- either throwError pure (validateSignupTermsAcceptance termsAccepted termsVersion)
  onboardingIntentClean <- traverse (either throwError pure . validateOnboardingIntent) onboardingIntent
  linkAccountClean <- traverse (either throwError pure . validateLoginRequest) linkAccount
  Env pool cfg <- ask
  let mClientId = googleClientId cfg
  when (isNothing mClientId) $
    throwError err500 { errBody = BL.fromStrict (TE.encodeUtf8 "Google Sign-In is not configured") }
  manager <- pure sharedTlsManager
  verification <- liftIO $ verifyGoogleIdToken manager tokenClean mClientId
  case verification of
    Left msg -> throwError err401 { errBody = BL.fromStrict (TE.encodeUtf8 msg) }
    Right profile -> do
      address <- liftIO (ClientAddress.clientAddressKey peer forwardedFor)
      attemptedAt <- liftIO getCurrentTime
      outcome <- liftIO $ runAccountCreationTx pool $
        providerLoginUnderAttemptLimit address attemptedAt linkAccountClean
          (completeGoogleLogin (sessionTokenTtlFromConfig cfg) createNewAccount acceptedTermsVersion marketingOptIn onboardingIntentClean linkAccountClean profile)
      result <- maybe (throwError (authThrottleRefusal Throttle.ThrottleLoginFailure attemptedAt)) pure outcome
      case result of
        Left err -> throwError err401 { errBody = BL.fromStrict (TE.encodeUtf8 err) }
        Right resp -> do
          recordAuthActivity "login_google" resp acceptedTermsVersion marketingOptIn
          withSessionCookie resp

-- | Apple's signing keys are cached for the lifetime of the process and
-- refetched when a token names a key id the cache does not hold.
sharedAppleKeyCache :: AppleKeyCache
sharedAppleKeyCache = unsafePerformIO newAppleKeyCache
{-# NOINLINE sharedAppleKeyCache #-}

appleLogin :: Maybe Text -> SockAddr -> AppleLoginRequest -> AppM (Api.SessionCookieHeaders LoginResponse)
appleLogin forwardedFor peer AppleLoginRequest{..} = do
  tokenClean <- either throwError pure (validateAppleIdentityTokenInput identityToken)
  nonceClean <- traverse (either throwError pure . validateAppleNonceInput) nonce
  fullNameClean <- either throwError pure (validateAppleFullName fullName)
  acceptedTermsVersion <- either throwError pure (validateSignupTermsAcceptance termsAccepted termsVersion)
  onboardingIntentClean <- traverse (either throwError pure . validateOnboardingIntent) onboardingIntent
  linkAccountClean <- traverse (either throwError pure . validateLoginRequest) linkAccount
  Env pool cfg <- ask
  audiences <- case appleSignInAudiences cfg of
    Nothing -> throwError err500 { errBody = BL.fromStrict (TE.encodeUtf8 "Sign in with Apple is not configured") }
    Just configured
      | null configured -> throwError err500 { errBody = BL.fromStrict (TE.encodeUtf8 "Sign in with Apple is not configured") }
      | otherwise -> pure configured
  now <- liftIO getCurrentTime
  let verification = AppleVerification
        { avAudiences = audiences
        , avNow = now
        , avExpectedNonce = nonceClean
        }
      fetchKeys = fetchAppleJwks sharedTlsManager (appleSignInJwksUrl cfg)
  verified <- liftIO (verifyAppleIdentityToken sharedAppleKeyCache fetchKeys verification tokenClean)
  case verified of
    Left tokenError -> do
      liftIO (LogBuf.addLog LogBuf.LogWarning ("Apple identity token rejected: " <> describeAppleTokenError tokenError))
      throwError err401 { errBody = BL.fromStrict (TE.encodeUtf8 appleTokenRejectedMessage) }
    Right identity ->
      case appleProfileFromIdentity fullNameClean identity of
        Left msg -> throwError err401 { errBody = BL.fromStrict (TE.encodeUtf8 msg) }
        Right profile -> do
          address <- liftIO (ClientAddress.clientAddressKey peer forwardedFor)
          outcome <- liftIO $ runAccountCreationTx pool $
            providerLoginUnderAttemptLimit address now linkAccountClean
              (completeAppleLogin (sessionTokenTtlFromConfig cfg) createNewAccount acceptedTermsVersion marketingOptIn onboardingIntentClean linkAccountClean profile)
          result <- maybe (throwError (authThrottleRefusal Throttle.ThrottleLoginFailure now)) pure outcome
          case result of
            Left err -> throwError err401 { errBody = BL.fromStrict (TE.encodeUtf8 err) }
            Right resp -> do
              recordAuthActivity "login_apple" resp acceptedTermsVersion marketingOptIn
              withSessionCookie resp

appleTokenRejectedMessage :: Text
appleTokenRejectedMessage = "Tu sesión de Apple es inválida o expiró."

-- | Turn verified claims into the profile the shared flow stores. Apple emails
-- (including private relay addresses) are stored as the primary email exactly
-- like Google emails; an unverified email is rejected rather than trusted.
appleProfileFromIdentity :: Maybe Text -> AppleIdentity -> Either Text AppleProfile
appleProfileFromIdentity fullNameClean AppleIdentity{aiSubject, aiEmail, aiEmailVerified} = do
  email <- case aiEmail of
    Nothing -> Right Nothing
    Just raw
      | not aiEmailVerified -> Left "Tu correo de Apple debe estar verificado."
      | otherwise ->
          case normalizeAuthEmailAddress raw of
            Nothing -> Left "El token de Apple no contiene un correo válido."
            Just normalized -> Right (Just normalized)
  Right AppleProfile
    { apIssuer = appleIssuer
    , apSubject = aiSubject
    , apEmail = email
    , apName = fullNameClean
    }

-- | Use the canonical private-data-safe default for both external providers.
-- A verified relay/contact email is never a public profile display-name fallback.
appleDisplayName :: AppleProfile -> Text
appleDisplayName AppleProfile{apName} = initialAccountName apName

validateAppleIdentityTokenInput :: Text -> Either ServerError Text
validateAppleIdentityTokenInput rawToken
  | T.null token =
      Left err400
        { errBody = BL.fromStrict (TE.encodeUtf8 "Apple identityToken is required")
        }
  | T.length token > maxGoogleIdTokenChars =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Apple identityToken must be 4096 characters or fewer")
        }
  | T.any isSpace token =
      Left err400
        { errBody =
            BL.fromStrict (TE.encodeUtf8 "Apple identityToken must not contain whitespace")
        }
  | T.any isControl token =
      Left err400
        { errBody =
            BL.fromStrict (TE.encodeUtf8 "Apple identityToken must not contain control characters")
        }
  | T.any isHiddenPasswordFormattingChar token =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Apple identityToken must not contain hidden formatting characters")
        }
  | T.any (not . isAscii) token =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Apple identityToken must contain only ASCII characters")
        }
  | not (hasGoogleIdTokenShape token) =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Apple identityToken must be a JWT with three non-empty segments")
        }
  | not (hasGoogleIdTokenBase64UrlSegments token) =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Apple identityToken segments must contain only base64url characters")
        }
  | otherwise =
      Right token
  where
    token = stripOuterAsciiSpaces rawToken

maxAppleNonceChars :: Int
maxAppleNonceChars = 256

validateAppleNonceInput :: Text -> Either ServerError Text
validateAppleNonceInput rawNonce
  | T.null nonceClean =
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must not be blank") }
  | T.length nonceClean > maxAppleNonceChars =
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must be 256 characters or fewer") }
  | T.any isSpace nonceClean || T.any isControl nonceClean || T.any (not . isAscii) nonceClean =
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must be printable ASCII without whitespace") }
  | otherwise = Right nonceClean
  where
    nonceClean = stripOuterAsciiSpaces rawNonce

-- | Apple only sends the name on the first authorization. Both parts are
-- optional; unsafe or oversized parts are dropped rather than rejected so a
-- cosmetic field never blocks sign-in.
validateAppleFullName :: Maybe AppleFullName -> Either ServerError (Maybe Text)
validateAppleFullName Nothing = Right Nothing
validateAppleFullName (Just AppleFullName{givenName, familyName})
  | maybe False ((> maxAppleNamePartChars) . T.length) givenName =
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple givenName must be 100 characters or fewer") }
  | maybe False ((> maxAppleNamePartChars) . T.length) familyName =
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple familyName must be 100 characters or fewer") }
  | otherwise =
      let parts = mapMaybe (sanitizeGoogleProfileName . Just) (catMaybes [givenName, familyName])
          joined = T.unwords parts
      in Right (sanitizeGoogleProfileName (Just joined))

maxAppleNamePartChars :: Int
maxAppleNamePartChars = 100

signup :: SignupRequest -> AppM (Api.SessionCookieHeaders LoginResponse)
signup SignupRequest
  { firstName = rawFirst
  , lastName = rawLast
  , email = rawEmail
  , phone = rawPhone
  , password = rawPassword
  , googleIdToken = rawGoogleIdToken
  , marketingOptIn = requestedMarketingOptIn
  , termsAccepted = rawTermsAccepted
  , termsVersion = rawTermsVersion
  , fanArtistIds = requestedFanArtistIds
  , claimArtistId = rawClaimArtistId
  , onboardingIntent = rawOnboardingIntent
  } = do
  let emailInput = T.strip rawEmail
  when (T.null emailInput) $ throwBadRequest "Email is required"
  emailClean <- maybe (throwBadRequest "Invalid email address") pure (normalizeAuthEmailAddress emailInput)
  either throwError pure (validateSignupGoogleIdToken rawGoogleIdToken)
  passwordClean <- either throwError pure (validateAuthPassword "Password" rawPassword)
  acceptedTermsVersionMaybe <- either throwError pure (validateSignupTermsAcceptance rawTermsAccepted rawTermsVersion)
  acceptedTermsVersion <- case acceptedTermsVersionMaybe of
    Just version -> pure version
    Nothing -> throwBadRequest "Terms acceptance is required to create an account"
  displayNameText <- either throwError pure (validateSignupDisplayName rawFirst rawLast)
  phoneClean <- either throwError pure (validateOptionalSignupPhone rawPhone)
  claimArtistIdClean <- either throwError pure (validateOptionalSignupClaimArtistId rawClaimArtistId)
  onboardingIntentClean <- traverse (either throwError pure . validateOnboardingIntent) rawOnboardingIntent
  sanitizedFanArtists <- either throwError pure (validateSignupFanArtistIds requestedFanArtistIds)
  now <- liftIO getCurrentTime
  Env pool cfg <- ask
  validatedFanArtistIds <-
    liftIO (flip runSqlPool pool (validateSignupFanArtistTargets sanitizedFanArtists))
      >>= either throwError pure
  let emailSvc = EmailSvc.mkEmailService cfg
  signupAttempts <- liftIO $ flip runSqlPool pool $
    Throttle.consumeAuthThrottle Throttle.ThrottleSignup emailClean now
  when (Throttle.authThrottleOverLimit Throttle.ThrottleSignup signupAttempts) $
    throwError (authThrottleRefusal Throttle.ThrottleSignup now)
  result <- liftIO $ runAccountCreationTx pool $
    runSignupDb
      (sessionTokenTtlFromConfig cfg)
      emailClean
      passwordClean
      displayNameText
      phoneClean
      validatedFanArtistIds
      claimArtistIdClean
      onboardingIntentClean
      acceptedTermsVersion
      requestedMarketingOptIn
      now
  case result of
    Left SignupEmailExists ->
      throwError err409 { errBody = BL.fromStrict (TE.encodeUtf8 "Account already exists for this email") }
    Left SignupArtistUnavailable ->
      throwError err409 { errBody = BL.fromStrict (TE.encodeUtf8 "Artist profile is not available to claim") }
    Left SignupProfileError ->
      throwError err500 { errBody = BL.fromStrict (TE.encodeUtf8 "Failed to load user profile") }
    Left (SignupSecurityPolicyError policyError) ->
      throwError err503 { errBody = BL.fromStrict (TE.encodeUtf8 policyError) }
    Right resp -> do
      recordAuthActivity "signup" resp (Just acceptedTermsVersion) requestedMarketingOptIn
      welcomeResult <-
        liftIO $
          ((try $
            EmailSvc.sendAccountCreated emailSvc displayNameText emailClean) :: IO (Either SomeException ()))
      case welcomeResult of
        Left _ -> do
          let msg = "[Signup] Account created but account-created email failed."
          liftIO $ do
            hPutStrLn stderr (T.unpack msg)
            LogBuf.addLog LogBuf.LogWarning msg
        Right () -> pure ()
      withSessionCookie resp

changePassword :: Maybe Text -> ChangePasswordRequest -> AppM (Api.SessionCookieHeaders LoginResponse)
changePassword mAuthHeader ChangePasswordRequest{..} = do
  currentPasswordClean <- either throwError pure (validateCurrentPasswordInput currentPassword)
  newPasswordClean <- either throwError pure (validateAuthPassword "New password" newPassword)
  Env pool cfg <- ask
  usernameClean <- resolveUsername pool username mAuthHeader
  result <- liftIO $ flip runSqlPool pool $
    runChangePassword (sessionTokenTtlFromConfig cfg) usernameClean currentPasswordClean newPasswordClean
  case result of
    Left PasswordInvalid ->
      throwError err401 { errBody = BL.fromStrict (TE.encodeUtf8 "Invalid username or password") }
    Left PasswordAccountDisabled ->
      throwError err403 { errBody = BL.fromStrict (TE.encodeUtf8 "Account disabled") }
    Left PasswordProfileError ->
      throwError err500 { errBody = BL.fromStrict (TE.encodeUtf8 "Failed to load user profile") }
    Right resp -> withSessionCookie resp
  where
    resolveUsername pool mUsername header =
      case mUsername of
        Just uname | not (T.null (T.strip uname)) ->
          either throwError pure (validatePasswordChangeUsernameInput uname)
        _ -> do
          tokenValue <- case traverse parsePasswordChangeAuthToken header of
            Left err -> throwError err
            Right Nothing -> throwBadRequest "Username is required"
            Right (Just tok) -> pure tok
          mResolved <- liftIO $ flip runSqlPool pool (lookupUsernameFromToken tokenValue)
          case fmap T.strip mResolved of
            Nothing ->
              throwError err401 { errBody = BL.fromStrict (TE.encodeUtf8 "Invalid or inactive session token") }
            Just uname' ->
              either throwError pure (validatePasswordChangeUsernameInput uname')

parsePasswordChangeAuthToken :: Text -> Either ServerError Text
parsePasswordChangeAuthToken rawHeader =
  case parseBearerAuthorizationHeader rawHeader of
    Right token ->
      validatePasswordChangeAuthToken token
    _ ->
      Left err400
        { errBody = BL.fromStrict (TE.encodeUtf8 "Authorization header must be Bearer <token>")
        }

validatePasswordChangeAuthToken :: Text -> Either ServerError Text
validatePasswordChangeAuthToken token
  | T.null token =
      Left err400
        { errBody = BL.fromStrict (TE.encodeUtf8 "Authorization header must be Bearer <token>")
        }
  | T.length token > passwordChangeAuthTokenMaxLength =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Authorization token must be 512 characters or fewer")
        }
  | T.any invalidPasswordChangeAuthTokenChar token =
      Left err400
        { errBody = BL.fromStrict (TE.encodeUtf8 "Authorization header must be Bearer <token>")
        }
  | otherwise = Right token

passwordChangeAuthTokenMaxLength :: Int
passwordChangeAuthTokenMaxLength = 512

invalidPasswordChangeAuthTokenChar :: Char -> Bool
invalidPasswordChangeAuthTokenChar ch =
  isSpace ch
    || isControl ch
    || not (isAscii ch)
    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]
    || ch `elem` ['"', ';', ',', '\\']

validateGoogleIdTokenInput :: Text -> Either ServerError Text
validateGoogleIdTokenInput rawToken
  | T.null token =
      Left err400
        { errBody = BL.fromStrict (TE.encodeUtf8 "Google idToken is required")
        }
  | T.length token > maxGoogleIdTokenChars =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Google idToken must be 4096 characters or fewer")
        }
  | T.any isSpace token =
      Left err400
        { errBody =
            BL.fromStrict (TE.encodeUtf8 "Google idToken must not contain whitespace")
        }
  | T.any isControl token =
      Left err400
        { errBody =
            BL.fromStrict (TE.encodeUtf8 "Google idToken must not contain control characters")
        }
  | T.any isHiddenPasswordFormattingChar token =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Google idToken must not contain hidden formatting characters")
        }
  | T.any (not . isAscii) token =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Google idToken must contain only ASCII characters")
        }
  | not (hasGoogleIdTokenShape token) =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Google idToken must be a JWT with three non-empty segments")
        }
  | not (hasGoogleIdTokenBase64UrlSegments token) =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Google idToken segments must contain only base64url characters")
        }
  | otherwise =
      Right token
  where
    token = stripOuterAsciiSpaces rawToken

maxGoogleIdTokenChars :: Int
maxGoogleIdTokenChars = 4096

hasGoogleIdTokenShape :: Text -> Bool
hasGoogleIdTokenShape token =
  case T.splitOn "." token of
    [headerPart, payloadPart, signaturePart] ->
      all (not . T.null) [headerPart, payloadPart, signaturePart]
    _ ->
      False

hasGoogleIdTokenBase64UrlSegments :: Text -> Bool
hasGoogleIdTokenBase64UrlSegments token =
  case T.splitOn "." token of
    [headerPart, payloadPart, signaturePart] ->
      all (T.all validGoogleIdTokenSegmentChar) [headerPart, payloadPart, signaturePart]
    _ ->
      False

validGoogleIdTokenSegmentChar :: Char -> Bool
validGoogleIdTokenSegmentChar ch =
  (ch >= 'A' && ch <= 'Z')
    || (ch >= 'a' && ch <= 'z')
    || isDigit ch
    || ch == '-'
    || ch == '_'

stripOuterAsciiSpaces :: Text -> Text
stripOuterAsciiSpaces =
  T.dropAround (== ' ')

validateLoginRequest :: LoginRequest -> Either ServerError LoginRequest
validateLoginRequest (LoginRequest rawUsername rawPassword)
  | T.null usernameClean =
      Left err400 { errBody = "Username is required" }
  | T.length usernameClean > maxLoginIdentifierChars =
      Left err400 { errBody = "Username must be 254 characters or fewer" }
  | T.any invalidLoginIdentifierChar usernameClean =
      Left err400
        { errBody = loginIdentifierError }
  | T.null passwordClean =
      Left err400 { errBody = "Password is required" }
  | BS8.length (TE.encodeUtf8 passwordClean) > maxBcryptPasswordBytes =
      Left err400 { errBody = "Password must be 72 bytes or fewer" }
  | T.any isControl passwordClean =
      Left err400 { errBody = "Password must not contain control characters" }
  | T.any isHiddenPasswordFormattingChar passwordClean =
      Left err400 { errBody = "Password must not contain hidden formatting characters" }
  | otherwise =
      Right (LoginRequest usernameClean passwordClean)
  where
    usernameClean = T.strip rawUsername
    passwordClean = T.strip rawPassword

maxLoginIdentifierChars :: Int
maxLoginIdentifierChars = 254

loginIdentifierError :: BL.ByteString
loginIdentifierError =
  "Username must not contain whitespace, control characters, or hidden formatting characters"

invalidLoginIdentifierChar :: Char -> Bool
invalidLoginIdentifierChar ch =
  isSpace ch
    || isControl ch
    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

validatePasswordResetToken :: Text -> Either ServerError Text
validatePasswordResetToken rawToken
  | T.null token =
      Left err400
        { errBody = BL.fromStrict (TE.encodeUtf8 "Token is required")
        }
  | T.length token > passwordChangeAuthTokenMaxLength =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Token must be 512 characters or fewer")
        }
  | T.any invalidPasswordChangeAuthTokenChar token =
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "Token must not contain whitespace or control characters")
        }
  | otherwise =
      case fromText token of
        Nothing ->
          Left err400
            { errBody = BL.fromStrict (TE.encodeUtf8 "Token format is invalid")
            }
        Just parsed
          | isNilPasswordResetToken parsed ->
              Left err400
                { errBody = BL.fromStrict (TE.encodeUtf8 "Token format is invalid")
                }
          | otherwise -> Right (toText parsed)
  where
    token = T.strip rawToken

isNilPasswordResetToken :: UUID -> Bool
isNilPasswordResetToken parsedToken =
  toText parsedToken == "00000000-0000-0000-0000-000000000000"

passwordReset :: Maybe Text -> Maybe Text -> PasswordResetRequest -> AppM NoContent
passwordReset redirect locale PasswordResetRequest{..} = do
  let emailInput = T.strip email
  when (T.null emailInput) $ throwBadRequest "Email is required"
  emailClean <- maybe (throwBadRequest "Invalid email address") pure (normalizeAuthEmailAddress emailInput)
  Env pool cfg <- ask
  let emailSvc = EmailSvc.mkEmailService cfg
  requestedAt <- liftIO getCurrentTime
  resetRequests <- liftIO $ flip runSqlPool pool $
    Throttle.consumeAuthThrottle Throttle.ThrottlePasswordReset emailClean requestedAt
  -- Past the limit the answer stays the same and nothing is issued or sent,
  -- so the route neither floods a mailbox nor reveals that it is throttled.
  mPayload <-
    if Throttle.authThrottleOverLimit Throttle.ThrottlePasswordReset resetRequests
      then pure Nothing
      else liftIO $ flip runSqlPool pool (runPasswordReset emailClean)
  for_ mPayload $ \(resetToken, displayName, recipientEmail) -> do
    resetResult <-
      liftIO $
        ((try $
          EmailSvc.sendPasswordReset emailSvc displayName recipientEmail resetToken redirect locale) :: IO (Either SomeException ()))
    case resetResult of
      Left _ -> do
        let msg = "[PasswordReset] Failed to send a reset email."
        liftIO $ do
          hPutStrLn stderr (T.unpack msg)
          LogBuf.addLog LogBuf.LogWarning msg
      Right () -> pure ()
  pure NoContent
  where
    runPasswordReset :: Text -> SqlPersistT IO (Maybe (Text, Text, Text))
    runPasswordReset emailVal = do
      mDelivery <- resolvePasswordResetDelivery emailVal
      case mDelivery of
        Nothing -> pure Nothing
        Just (Entity credentialId _, _, _) -> do
          locked <- lockCredentialForSession credentialId
          currentDelivery <- resolvePasswordResetDelivery emailVal
          case (locked, currentDelivery) of
            (Just (Entity _ cred), Just (Entity currentId _, recipientEmail, displayName))
              | currentId == credentialId, userCredentialActive cred -> do
                  deactivatePasswordResetTokens (userCredentialPartyId cred)
                  resetToken <- createPasswordResetToken (Entity credentialId cred) recipientEmail
                  pure (Just (resetToken, displayName, recipientEmail))
            _ -> pure Nothing

passwordResetConfirm :: PasswordResetConfirmRequest -> AppM (Api.SessionCookieHeaders LoginResponse)
passwordResetConfirm PasswordResetConfirmRequest{..} = do
  tokenClean <- either throwError pure (validatePasswordResetToken token)
  newPasswordClean <- either throwError pure (validateAuthPassword "New password" newPassword)
  Env pool cfg <- ask
  result <- liftIO $ flip runSqlPool pool (runPasswordResetConfirm (sessionTokenTtlFromConfig cfg) tokenClean newPasswordClean)
  case result of
    Left PasswordResetInvalidToken ->
      throwError err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Invalid or expired token") }
    Left PasswordResetAccountDisabled ->
      throwError err403 { errBody = BL.fromStrict (TE.encodeUtf8 "Account disabled") }
    Left PasswordResetProfileError ->
      throwError err500 { errBody = BL.fromStrict (TE.encodeUtf8 "Failed to load user profile") }
    Right resp -> withSessionCookie resp

resolvePasswordResetDelivery :: Text -> SqlPersistT IO (Maybe (Entity UserCredential, Text, Text))
resolvePasswordResetDelivery rawEmail = do
  let emailQuery = T.strip rawEmail
      query =
        "SELECT ?? FROM user_credential \
        \ JOIN party ON user_credential.party_id = party.id \
        \ WHERE user_credential.active = ? \
        \   AND lower(trim(party.primary_email)) = lower(?) \
        \ ORDER BY user_credential.id ASC \
        \ LIMIT 2"
  if T.null emailQuery
    then pure Nothing
    else do
      creds <- rawSql query [PersistBool True, PersistText emailQuery]
      case selectUniquePasswordResetCredential creds of
        Nothing -> pure Nothing
        Just cred@(Entity _ credential) -> do
          mParty <- get (userCredentialPartyId credential)
          let mRecipientEmail = mParty >>= cleanOptional . M.partyPrimaryEmail
              mDisplayName = cleanOptional (M.partyDisplayName <$> mParty)
          pure
            ( (\recipientEmail ->
                  ( cred
                  , recipientEmail
                  , fromMaybe recipientEmail mDisplayName
                  )
              )
                <$> mRecipientEmail
            )

selectUniquePasswordResetCredential :: [Entity UserCredential] -> Maybe (Entity UserCredential)
selectUniquePasswordResetCredential [credential] = Just credential
selectUniquePasswordResetCredential _ = Nothing

normalizeAuthEmailAddress :: Text -> Maybe Text
normalizeAuthEmailAddress raw =
  let normalized = T.toLower (T.strip raw)
  in if isValidAuthEmailAddress normalized then Just normalized else Nothing

maxAuthEmailAddressChars :: Int
maxAuthEmailAddressChars = 254

maxAuthEmailLocalPartChars :: Int
maxAuthEmailLocalPartChars = 64

maxAuthEmailDomainLabelChars :: Int
maxAuthEmailDomainLabelChars = 63

isValidAuthEmailAddress :: Text -> Bool
isValidAuthEmailAddress candidate =
  T.length candidate <= maxAuthEmailAddressChars
    && hasValidShape
  where
    hasValidShape =
      case T.splitOn "@" candidate of
        [localPart, domain] ->
          isValidAuthEmailLocalPart localPart
            && not (T.null domain)
            && not (T.any isSpace candidate)
            && not (T.isPrefixOf "." domain)
            && not (T.isSuffixOf "." domain)
            && T.isInfixOf "." domain
            && hasValidAuthTopLevelLabel domain
            && all isValidAuthDomainLabel (T.splitOn "." domain)
        _ -> False

hasValidAuthTopLevelLabel :: Text -> Bool
hasValidAuthTopLevelLabel domain =
  case reverse (T.splitOn "." domain) of
    topLevelLabel : _ ->
      T.length topLevelLabel >= 2
        && T.any isAsciiLower topLevelLabel
    _ -> False

isValidAuthEmailLocalPart :: Text -> Bool
isValidAuthEmailLocalPart localPart =
  not (T.null localPart)
    && T.length localPart <= maxAuthEmailLocalPartChars
    && not (T.isPrefixOf "." localPart)
    && not (T.isSuffixOf "." localPart)
    && not (".." `T.isInfixOf` localPart)
    && T.all isValidAuthEmailLocalChar localPart

isValidAuthEmailLocalChar :: Char -> Bool
isValidAuthEmailLocalChar c =
  isAsciiLower c || isDigit c || c `elem` ("!#$%&'*+/=?^_`{|}~.-" :: String)

isValidAuthDomainLabel :: Text -> Bool
isValidAuthDomainLabel label =
  not (T.null label)
    && T.length label <= maxAuthEmailDomainLabelChars
    && not (T.isPrefixOf "-" label)
    && not (T.isSuffixOf "-" label)
    && T.all isValidAuthDomainChar label

isValidAuthDomainChar :: Char -> Bool
isValidAuthDomainChar c = isAsciiLower c || isDigit c || c == '-'

-- The occupancy query must start a new statement snapshot after any lock wait.
runAccountCreationTx :: ConnectionPool -> SqlPersistT IO a -> IO a
runAccountCreationTx pool action = runSqlPoolWithIsolation action pool ReadCommitted

-- Two-int advisory keys stay apart from the bigint subject lock providers hold;
-- password signup takes only this email lock, lower()ed like the lookup.
signupEmailExistsForCreation :: Text -> SqlPersistT IO Bool
signupEmailExistsForCreation rawEmail = do
  let email = T.strip rawEmail
  _ <- rawSql "SELECT 1::bigint FROM pg_advisory_xact_lock(hashtext('tdf.auth.signup-email'), hashtext(lower(?)))"
    [PersistText email] :: SqlPersistT IO [Single Int64]
  signupEmailExists email

signupEmailExists :: Text -> SqlPersistT IO Bool
signupEmailExists rawEmail = do
  let emailQuery = T.strip rawEmail
      query =
        "SELECT ?? FROM user_credential \
        \ LEFT JOIN party ON user_credential.party_id = party.id \
        \ WHERE lower(trim(user_credential.username)) = lower(?) \
        \    OR lower(trim(COALESCE(party.primary_email, ''))) = lower(?) \
        \ LIMIT 1"
  if T.null emailQuery
    then pure False
    else do
      creds <- rawSql query [PersistText emailQuery, PersistText emailQuery]
      pure (not (null (creds :: [Entity UserCredential])))

verifyGoogleIdToken :: Manager -> Text -> Maybe Text -> IO (Either Text GoogleProfile)
verifyGoogleIdToken manager rawToken mExpectedClientId = do
  let encoded = BS8.unpack (urlEncode True (TE.encodeUtf8 rawToken))
  req <- parseRequest ("https://oauth2.googleapis.com/tokeninfo?id_token=" <> encoded)
  respResult <- try (httpLbs req manager)
    :: IO (Either SomeException (Response BL.ByteString))
  case respResult of
    Left _ ->
      pure (Left "No pudimos validar tu sesión con Google. Intenta nuevamente.")
    Right resp ->
      let status = statusCode (responseStatus resp)
       in if status /= 200
            then pure (Left "Tu sesión de Google es inválida o expiró.")
            else case eitherDecode (responseBody resp) of
              Left _ -> pure (Left "No pudimos validar tu sesión con Google.")
              Right info -> do
                now <- getCurrentTime
                pure (validateGoogleTokenExpiry now info >> validateGoogleIdTokenInfo mExpectedClientId info)

validateGoogleTokenExpiry :: UTCTime -> GoogleIdTokenInfo -> Either Text ()
validateGoogleTokenExpiry now info
  | gitExp info <= floor (utcTimeToPOSIXSeconds now) = Left "Google session expired"
  | otherwise = Right ()

validateGoogleIdTokenInfo :: Maybe Text -> GoogleIdTokenInfo -> Either Text GoogleProfile
validateGoogleIdTokenInfo mExpectedClientId info
  | not (gitEmailVerified info) =
      Left "Tu correo de Google debe estar verificado."
  | gitAud info `notElem` acceptedAudiences =
      Left "El token de Google no coincide con el cliente configurado."
  | not (issuerAllowed (gitIss info)) =
      Left "El token de Google proviene de un emisor no permitido."
  | gitSub info /= subject
      || T.null subject
      || T.length subject > maxGoogleSubjectChars
      || T.any invalidGoogleSubjectChar subject =
      Left "El token de Google no contiene un identificador válido."
  | otherwise =
      case normalizeAuthEmailAddress (gitEmail info) of
        Nothing ->
          Left "El token de Google no contiene un correo válido."
        Just normalizedEmail ->
          let normalizedName = sanitizeGoogleProfileName (gitName info)
              profile = GoogleProfile
                { gpIssuer = "https://accounts.google.com"
                , gpSubject = gitSub info
                , gpEmail = normalizedEmail
                , gpName = normalizedName
                , gpPicture = gitPicture info
                }
           in Right profile
  where
    -- The released mobile apps request a Google ID token for their own web client.
    -- Trust that audience only alongside the corresponding TDF production web client.
    acceptedAudiences = case mExpectedClientId of
      Just web | web == tdfWebClient -> [web, tdfMobileWebClient]
      Just configured -> [configured]
      Nothing -> []
    tdfWebClient = "3700622137-4mvs5oc77n07e09pk32hk6n4ol07cjpl.apps.googleusercontent.com"
    tdfMobileWebClient = "1016946267087-mvr22vuc8dql37fem7aa1msdnatjvhh4.apps.googleusercontent.com"
    subject = T.strip (gitSub info)

issuerAllowed :: Maybe Text -> Bool
issuerAllowed Nothing = False
issuerAllowed (Just issRaw) =
  let issuer = T.toLower (T.strip issRaw)
  in issuer == "accounts.google.com" || issuer == "https://accounts.google.com"

invalidGoogleSubjectChar :: Char -> Bool
invalidGoogleSubjectChar ch =
  not (isAscii ch)
    || isSpace ch
    || isControl ch
    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

maxGoogleSubjectChars :: Int
maxGoogleSubjectChars = 255

sanitizeGoogleProfileName :: Maybe Text -> Maybe Text
sanitizeGoogleProfileName rawName = do
  name <- cleanOptional rawName
  if T.length name <= maxSignupDisplayNameChars
      && not (T.any isUnsafeSignupNameChar name)
      && hasMeaningfulDisplayNameChar name
    then Just name
    else Nothing

completeGoogleLogin :: SessionTokenTtl -> Maybe Bool -> Maybe Text -> Maybe Bool -> Maybe Text -> Maybe LoginRequest -> GoogleProfile -> SqlPersistT IO (Either Text LoginResponse)
completeGoogleLogin ttl creationIntent acceptedTermsVersion marketingConsent requestedOnboardingIntent linkProof GoogleProfile{..} =
  completeProviderLogin ttl googleLoginSpec creationIntent acceptedTermsVersion marketingConsent requestedOnboardingIntent linkProof
    ProviderProfile
      { ppIssuer = gpIssuer
      , ppSubject = gpSubject
      , ppEmail = Just gpEmail
      , ppDisplayName = initialAccountName gpName
      }

completeAppleLogin :: SessionTokenTtl -> Maybe Bool -> Maybe Text -> Maybe Bool -> Maybe Text -> Maybe LoginRequest -> AppleProfile -> SqlPersistT IO (Either Text LoginResponse)
completeAppleLogin ttl creationIntent acceptedTermsVersion marketingConsent requestedOnboardingIntent linkProof profile@AppleProfile{..} =
  completeProviderLogin ttl appleLoginSpec creationIntent acceptedTermsVersion marketingConsent requestedOnboardingIntent linkProof
    ProviderProfile
      { ppIssuer = apIssuer
      , ppSubject = apSubject
      , ppEmail = apEmail
      , ppDisplayName = appleDisplayName profile
      }

-- | Shared external-identity flow: an already bound subject gets a session, an
-- unbound subject with password proof is linked, an unbound subject with
-- explicit creation intent and current terms gets a Customer/Fan account, and
-- anything else is refused before any write.
completeProviderLogin :: SessionTokenTtl -> ProviderLoginSpec -> Maybe Bool -> Maybe Text -> Maybe Bool -> Maybe Text -> Maybe LoginRequest -> ProviderProfile -> SqlPersistT IO (Either Text LoginResponse)
completeProviderLogin ttl ProviderLoginSpec{..} creationIntent acceptedTermsVersion marketingConsent requestedOnboardingIntent linkProof ProviderProfile{..} = do
  -- Serialize one issuing-system subject across login, signup, linking and retries.
  -- A verified email is profile data, never authorization to an existing account.
  existingResult <- resolveGoogleCredential ppIssuer ppSubject linkProof
  case existingResult of
    Left err -> pure (Left err)
    Right mExisting ->
      case mExisting of
        Just (Entity _ cred)
          | not (userCredentialActive cred) ->
              pure (Left "Cuenta deshabilitada. Contacta a soporte.")
          | otherwise -> do
              for_ requestedOnboardingIntent $ \intentValue -> do
                now <- liftIO getCurrentTime
                void (storeOnboardingIntent (userCredentialPartyId cred) intentValue now)
              sessionToken <-
                createReusableSessionToken
                  ttl
                  (userCredentialPartyId cred)
                  (Just (plsSessionLabelPrefix <> userCredentialUsername cred))
              mUser <- loadAuthedUser sessionToken
              case mUser of
                Nothing -> transactionUndo >> pure (Left "No pudimos cargar tu perfil.")
                Just user -> pure (Right ((toLoginResponse sessionToken user) { accountCreated = Just False }))
        Nothing -> do
          -- An unbound subject never becomes a second account for an email that
          -- already signs in to TDF. The email grants no access to that account:
          -- the caller is sent to the password-proof linking path instead.
          emailInUse <- maybe (pure False) signupEmailExistsForCreation ppEmail
          case (emailInUse, validateProviderAccountCreationTerms plsProviderLabel creationIntent acceptedTermsVersion) of
            (True, _) -> pure (Left (providerAccountEmailInUseError plsProviderLabel))
            (False, Left consentError) -> pure (Left consentError)
            (False, Right ()) ->
              case ppEmail of
                Nothing -> pure (Left plsMissingEmailError)
                Just primaryEmail -> do
                  now <- liftIO getCurrentTime
                  let displayName = ppDisplayName
                      partyRecord = Party
                        { partyLegalName = Nothing
                        , partyDisplayName = displayName
                        , partyIsOrg = False
                        , partyTaxId = Nothing
                        , partyPrimaryEmail = Just primaryEmail
                        , partyPrimaryPhone = Nothing
                        , partyWhatsapp = Nothing
                        , partyInstagram = Nothing
                        , partyEmergencyContact = Nothing
                        , partyNotes = Nothing
                        , partyStripeCustomerId = Nothing
                        , partyCountryCode = Nothing
                        , partyCountryId = Nothing
                        , partyCreatedAt = now
                        }
                  pid <- insert partyRecord
                  policyResult <- applySecurityRoleAssignmentPolicy
                    plsPolicyCode
                    pid
                    True
                    (Just pid)
                    plsSourcePlatform
                    (plsCorrelationPrefix <> T.pack (show (fromSqlKey pid)))
                    now
                  case policyResult of
                    Left policyError -> do
                      transactionUndo
                      pure (Left policyError)
                    Right _ -> do
                      ensureFanProfileIfMissing pid displayName now
                      tempPassword <- liftIO generateTemporaryPassword
                      hashed <- liftIO (hashPasswordText tempPassword)
                      let providerUsername = plsUsernamePrefix <> ppSubject
                      credentialId <- insert UserCredential
                        { userCredentialPartyId = pid
                        , userCredentialUsername = providerUsername
                        , userCredentialPasswordHash = hashed
                        , userCredentialActive = True
                        }
                      bindGoogleCredential ppIssuer ppSubject credentialId "new-account"
                      sessionToken <-
                        createReusableSessionToken ttl pid (Just (plsSessionLabelPrefix <> providerUsername))
                      mUser <- loadAuthedUser sessionToken
                      case mUser of
                        Nothing -> do
                          transactionUndo
                          pure (Left "No pudimos cargar tu perfil.")
                        Just user -> do
                          recordAccountCreationConsent pid plsSignupMethod supportedAccountTermsVersion marketingConsent
                          initializeSignupOnboarding pid requestedOnboardingIntent now
                          pure (Right ((toLoginResponse sessionToken user) { accountCreated = Just True }))

runLogin :: SessionTokenTtl -> Text -> Text -> SqlPersistT IO (Either Text LoginResponse)
runLogin ttl identifier pwd = do
  mCred <- lookupCredentialLocked identifier
  case mCred of
    Nothing -> pure (Left invalidMsg)
    Just (Entity _ cred) ->
          -- The password is checked first and a disabled account answers
          -- exactly like a wrong password, so the response does not reveal
          -- that the account exists or is disabled.
          if validatePassword (TE.encodeUtf8 (userCredentialPasswordHash cred)) (TE.encodeUtf8 pwd)
               && userCredentialActive cred
            then do
              sessionToken <- createSessionToken ttl (userCredentialPartyId cred) (userCredentialUsername cred)
              mUser <- loadAuthedUser sessionToken
              case mUser of
                Nothing -> transactionUndo >> pure (Left "Failed to load user profile")
                Just user -> pure (Right (toLoginResponse sessionToken user))
            else pure (Left invalidMsg)
  where
    invalidMsg = loginInvalidMessage

loginInvalidMessage :: Text
loginInvalidMessage = "Invalid username or password"

lookupCredential :: Text -> SqlPersistT IO (Maybe (Entity UserCredential))
lookupCredential rawIdentifier = do
  let trimmed = T.strip rawIdentifier
  if T.null trimmed
    then pure Nothing
    else do
      byUsername <- getBy (UniqueCredentialUsername trimmed)
      case byUsername of
        Just cred -> pure (Just cred)
        Nothing -> lookupLoginEmailCredential trimmed

lookupCredentialLocked :: Text -> SqlPersistT IO (Maybe (Entity UserCredential))
lookupCredentialLocked identifier = do
  discovered <- lookupCredential identifier
  case discovered of
    Nothing -> pure Nothing
    Just (Entity credentialId _) -> do
      locked <- lockCredentialForSession credentialId
      currentMatch <- lookupCredential identifier
      pure $ do
        credential <- locked
        match <- currentMatch
        guard (entityKey match == credentialId)
        pure credential

lookupLoginEmailCredential :: Text -> SqlPersistT IO (Maybe (Entity UserCredential))
lookupLoginEmailCredential emailAddress = do
  let query =
        "SELECT ?? FROM user_credential \
        \ JOIN party ON user_credential.party_id = party.id \
        \ WHERE lower(trim(COALESCE(party.primary_email, ''))) = lower(trim(?)) \
        \ ORDER BY user_credential.id ASC \
        \ LIMIT 2"
  creds <- rawSql query [PersistText emailAddress]
  pure (selectUniqueLoginEmailCredential creds)

selectUniqueLoginEmailCredential :: [Entity UserCredential] -> Maybe (Entity UserCredential)
selectUniqueLoginEmailCredential [credential] = Just credential
selectUniqueLoginEmailCredential _ = Nothing

-- Linking requires proof of both the verified provider subject and the active
-- TDF credential. Bindings are immutable; no profile, role or ownership transfer.
resolveGoogleCredential :: Text -> Text -> Maybe LoginRequest -> SqlPersistT IO (Either Text (Maybe (Entity UserCredential)))
resolveGoogleCredential issuer subject proof = do
  _ <- rawSql "SELECT 1::bigint FROM pg_advisory_xact_lock(hashtextextended(?,0))"
    [PersistText (issuer <> ":" <> subject)] :: SqlPersistT IO [Single Int64]
  bound <- rawSql "SELECT ?? FROM user_credential JOIN auth_provider_identity i ON i.credential_id=user_credential.id WHERE i.issuer=? AND i.subject=?"
    [PersistText issuer, PersistText subject]
  case proof of
    Nothing -> case bound of
      [] -> pure (Right Nothing)
      [Entity credentialId _] -> do
        locked <- lockCredentialForSession credentialId
        pure $ case locked of
          Just credential@(Entity _ value) | userCredentialActive value -> Right (Just credential)
          _ -> Left providerLinkRefusedMessage
      _ -> pure (Left providerLinkRefusedMessage)
    Just LoginRequest{username=accountName,password=accountPassword} -> do
      candidate <- lookupCredential accountName
      case candidate of
        Nothing -> pure (Left providerLinkRefusedMessage)
        Just (Entity credentialId _) | not (null bound) && map entityKey bound /= [credentialId] ->
          pure (Left providerLinkRefusedMessage)
        Just (Entity credentialId _) -> do
          locked <- lookupCredentialLocked accountName
          case locked of
            Just credential@(Entity lockedId value)
              | lockedId == credentialId
              , userCredentialActive value
              , validatePassword (TE.encodeUtf8 (userCredentialPasswordHash value)) (TE.encodeUtf8 accountPassword)
              , null bound || map entityKey bound == [credentialId] -> do
                  bindGoogleCredential issuer subject credentialId "password-confirmed"
                  pure (Right (Just credential))
            _ -> pure (Left providerLinkRefusedMessage)

bindGoogleCredential :: Text -> Text -> UserCredentialId -> Text -> SqlPersistT IO ()
bindGoogleCredential issuer subject credentialId method = do
  _ <- rawSql "INSERT INTO auth_provider_identity(issuer,subject,credential_id,verification_method) VALUES (?,?,?,?) ON CONFLICT(issuer,subject) DO NOTHING RETURNING credential_id"
    [PersistText issuer,PersistText subject,toPersistValue credentialId,PersistText method] :: SqlPersistT IO [Single Int64]
  pure ()

selectUniqueGoogleLoginCredential
  :: [Entity UserCredential]
  -> Either Text (Maybe (Entity UserCredential))
selectUniqueGoogleLoginCredential [] = Right Nothing
selectUniqueGoogleLoginCredential [credential] = Right (Just credential)
selectUniqueGoogleLoginCredential _ =
  Left "Hay varias cuentas asociadas a este correo de Google. Contacta a soporte."

runSignupDb
  :: SessionTokenTtl
  -> Text
  -> Text
  -> Text
  -> Maybe Text
  -> [Int64]
  -> Maybe Int64
  -> Maybe Text
  -> Text
  -> Maybe Bool
  -> UTCTime
  -> SqlPersistT IO (Either SignupDbError LoginResponse)
runSignupDb ttl emailVal passwordVal displayNameText phoneVal fanArtistIdsVal mClaimArtistId requestedOnboardingIntent acceptedTermsVersion marketingConsent nowVal = do
  existing <- signupEmailExistsForCreation emailVal
  if existing
    then pure (Left SignupEmailExists)
    else do
      partyResult <- resolveParty displayNameText mClaimArtistId emailVal phoneVal nowVal
      case partyResult of
        Left err -> pure (Left err)
        Right (pid, partyLabel) -> do
          customerPolicy <- applySecurityRoleAssignmentPolicy
            "account.signup.customer"
            pid
            False
            (Just pid)
            "signup-api"
            ("signup:" <> T.pack (show (fromSqlKey pid)))
            nowVal
          case customerPolicy of
            Left policyError -> do
              transactionUndo
              pure (Left (SignupSecurityPolicyError policyError))
            Right _ -> do
              forM_ fanArtistIdsVal $ \artistId -> do
                let artistKey = toSqlKey (fromIntegral artistId) :: Key Party
                when (artistKey /= pid) $
                  void $ insertBy (FanFollow pid artistKey nowVal)
              hashed <- liftIO (hashPasswordText passwordVal)
              _ <- insert UserCredential
                { userCredentialPartyId = pid
                , userCredentialUsername = emailVal
                , userCredentialPasswordHash = hashed
                , userCredentialActive = True
                }
              ensureFanProfileIfMissing pid partyLabel nowVal
              sessionToken <- createSessionToken ttl pid emailVal
              mUser <- loadAuthedUser sessionToken
              case mUser of
                Nothing -> do
                  transactionUndo
                  pure (Left SignupProfileError)
                Just user -> do
                  recordAccountCreationConsent pid "password" acceptedTermsVersion marketingConsent
                  initializeSignupOnboarding pid requestedOnboardingIntent nowVal
                  pure (Right (toLoginResponse sessionToken user))

resolveParty
  :: Text
  -> Maybe Int64
  -> Text
  -> Maybe Text
  -> UTCTime
  -> SqlPersistT IO (Either SignupDbError (PartyId, Text))
resolveParty displayNameText Nothing emailVal phoneVal nowVal = do
  let partyRecord = Party
        { partyLegalName = Nothing
        , partyDisplayName = displayNameText
        , partyIsOrg = False
        , partyTaxId = Nothing
        , partyPrimaryEmail = Just emailVal
        , partyPrimaryPhone = phoneVal
        , partyWhatsapp = Nothing
        , partyInstagram = Nothing
        , partyEmergencyContact = Nothing
        , partyNotes = Nothing
        , partyStripeCustomerId = Nothing
        , partyCountryCode = Nothing
        , partyCountryId = Nothing
        , partyCreatedAt = nowVal
        }
  pid <- insert partyRecord
  pure (Right (pid, displayNameText))
-- A caller-selected Party ID and contact details are not identity proof.
-- Keep this database boundary fail-closed even if a caller skips HTTP validation.
resolveParty _ (Just _) _ _ _ = pure (Left SignupArtistUnavailable)

runChangePassword
  :: SessionTokenTtl
  -> Text
  -> Text
  -> Text
  -> SqlPersistT IO (Either PasswordChangeError LoginResponse)
runChangePassword ttl uname currentPwd newPwd = do
  mCred <- lookupCredentialLocked uname
  case mCred of
    Nothing -> pure (Left PasswordInvalid)
    Just (Entity credId cred)
      | not (userCredentialActive cred) -> pure (Left PasswordAccountDisabled)
      | not (validatePassword (TE.encodeUtf8 (userCredentialPasswordHash cred)) (TE.encodeUtf8 currentPwd)) ->
          pure (Left PasswordInvalid)
      | otherwise -> do
          hashed <- liftIO (hashPasswordText newPwd)
          update credId [UserCredentialPasswordHash =. hashed]
          revokeInteractiveSessions (userCredentialPartyId cred)
          sessionToken <- createSessionToken ttl (userCredentialPartyId cred) (userCredentialUsername cred)
          mUser <- loadAuthedUser sessionToken
          case mUser of
            Nothing -> transactionUndo >> pure (Left PasswordProfileError)
            Just user -> pure (Right (toLoginResponse sessionToken user))

runPasswordResetConfirm
  :: SessionTokenTtl
  -> Text
  -> Text
  -> SqlPersistT IO (Either PasswordResetError LoginResponse)
runPasswordResetConfirm ttl tokenVal passwordVal = do
  mToken <- getBy (UniqueApiToken tokenVal)
  case mToken of
    Just (Entity tokenId apiToken)
      | apiTokenActive apiToken, isResetToken (apiTokenLabel apiToken) -> do
          -- Labels are delivery hints, never a mutable-email identity binding.
          discovered <- rawSql
            "SELECT credential_id FROM auth_recovery_challenge WHERE api_token_id=?"
            [toPersistValue tokenId] :: SqlPersistT IO [Single UserCredentialId]
          case discovered of
            [Single credentialId] -> do
              mCred <- lockCredentialForSession credentialId
              case mCred of
                Just (Entity credId cred)
                  | userCredentialPartyId cred == apiTokenPartyId apiToken
                  , userCredentialActive cred -> do
                      backend <- getRDBMS
                      let lockSuffix = if backend == "postgresql" then " FOR UPDATE" else ""
                      currentTokens <- rawSql
                        ("SELECT ?? FROM api_token WHERE id=?" <> lockSuffix)
                        [toPersistValue tokenId] :: SqlPersistT IO [Entity ApiToken]
                      metadata <- rawSql
                        ("SELECT credential_id,issued_at_epoch,expires_at_epoch FROM auth_recovery_challenge WHERE api_token_id=?" <> lockSuffix)
                        [toPersistValue tokenId] :: SqlPersistT IO [(Single UserCredentialId, Single Int64, Single Int64)]
                      -- Sample after every lock wait. PostgreSQL now() is the
                      -- transaction start time and is unsafe for this purpose.
                      currentTime <- recoveryClockEpoch
                      case (currentTokens, metadata) of
                        ([Entity _ current], [(Single boundCredential, Single issued, Single expires)])
                          | boundCredential == credId
                          , apiTokenActive current
                          , apiTokenToken current == tokenVal
                          , apiTokenPartyId current == userCredentialPartyId cred
                          , apiTokenLabel current == apiTokenLabel apiToken
                          , recoveryWindowValid issued expires currentTime -> do
                              consumed <- updateWhereCount
                                [ ApiTokenId ==. tokenId, ApiTokenToken ==. tokenVal
                                , ApiTokenPartyId ==. userCredentialPartyId cred
                                , ApiTokenLabel ==. apiTokenLabel apiToken, ApiTokenActive ==. True ]
                                [ApiTokenActive =. False]
                              if consumed /= 1
                                then pure (Left PasswordResetInvalidToken)
                                else do
                                  hashed <- liftIO (hashPasswordText passwordVal)
                                  update credId [UserCredentialPasswordHash =. hashed]
                                  revokeInteractiveSessions (userCredentialPartyId cred)
                                  -- The token was delivered to the party's address, so
                                  -- consuming it shows control of that address.
                                  recordVerifiedEmail (fromSqlKey (userCredentialPartyId cred))
                                  sessionToken <- createSessionToken ttl (userCredentialPartyId cred) (userCredentialUsername cred)
                                  mUser <- loadAuthedUser sessionToken
                                  case mUser of
                                    Nothing -> transactionUndo >> pure (Left PasswordResetProfileError)
                                    Just user -> pure (Right (toLoginResponse sessionToken user))
                        _ -> pure (Left PasswordResetInvalidToken)
                Just (Entity _ cred) | not (userCredentialActive cred) ->
                  pure (Left PasswordResetAccountDisabled)
                _ -> pure (Left PasswordResetInvalidToken)
            _ -> pure (Left PasswordResetInvalidToken)
    _ -> pure (Left PasswordResetInvalidToken)
  where
    isResetToken Nothing = False
    isResetToken (Just lbl) = "password-reset:" `T.isPrefixOf` lbl

recoveryWindowValid :: Int64 -> Int64 -> Int64 -> Bool
recoveryWindowValid issued expires current =
  issued >= 0 && issued <= current && current < expires
    && toInteger expires - toInteger issued == 900

-- One-second UTC precision, with an exclusive deadline. The database clock is
-- trusted; a backwards clock before issuance is rejected, not renewed.
recoveryClockEpoch :: SqlPersistT IO Int64
recoveryClockEpoch = do
  backend <- getRDBMS
  query <- case backend of
    "postgresql" -> pure "SELECT floor(extract(epoch FROM clock_timestamp()))::bigint"
    "sqlite" -> pure "SELECT CAST(strftime('%s','now') AS INTEGER)"
    _ -> liftIO (fail "Unsupported recovery clock database")
  rows <- rawSql query [] :: SqlPersistT IO [Single Int64]
  case rows of
    [Single value] -> pure value
    _ -> liftIO (fail "Recovery database clock unavailable")

hashPasswordText :: Text -> IO Text
hashPasswordText pwd = do
  let raw = TE.encodeUtf8 pwd
  mHash <- hashPasswordUsingPolicy slowerBcryptHashingPolicy raw
  case mHash of
    Nothing -> fail "Failed to hash password"
    Just hash -> pure (TE.decodeUtf8 hash)

generateTemporaryPassword :: IO Text
generateTemporaryPassword = do
  randomUuid <- nextRandom
  pure ("google-" <> toText randomUuid)

-- | Server-side lifetime of an interactive login session, in seconds.
-- Always positive: 'TDF.Config.loadConfig' validates SESSION_TOKEN_TTL_SECONDS.
newtype SessionTokenTtl = SessionTokenTtl { unSessionTokenTtl :: Int64 }
  deriving (Eq, Show)

sessionTokenTtlFromConfig :: AppConfig -> SessionTokenTtl
sessionTokenTtlFromConfig = SessionTokenTtl . fromIntegral . sessionTokenTtlSeconds

-- | Validity window measured on the database clock so it matches the check
-- in 'TDF.Auth.apiTokenWithinValidity' on every replica.
sessionValidityWindow :: SessionTokenTtl -> SqlPersistT IO (Int64, Int64)
sessionValidityWindow (SessionTokenTtl ttl) = do
  issued <- recoveryClockEpoch
  pure (issued, issued + max 1 ttl)

createSessionToken :: SessionTokenTtl -> PartyId -> Text -> SqlPersistT IO Text
createSessionToken ttl pid uname =
  createReusableSessionToken ttl pid (Just ("password-login:" <> uname))

createPasswordResetToken :: Entity UserCredential -> Text -> SqlPersistT IO Text
createPasswordResetToken (Entity credentialId credential) emailVal = do
  issued <- recoveryClockEpoch
  -- The recovery challenge row remains the authority for the 900s window; the
  -- token row carries the same window so a stale reset token is also rejected
  -- by the generic validity check without consulting the challenge table.
  tokenValue <- createTokenWithLabel (userCredentialPartyId credential) (Just ("password-reset:" <> emailVal)) (Just (issued, issued+900))
  mToken <- getBy (UniqueApiToken tokenValue)
  case mToken of
    Nothing -> liftIO (fail "Recovery token missing inside issuance transaction")
    Just (Entity tokenId _) -> do
      rawExecute
        "INSERT INTO auth_recovery_challenge(api_token_id,credential_id,issued_at_epoch,expires_at_epoch) VALUES (?,?,?,?)"
        [toPersistValue tokenId,toPersistValue credentialId,PersistInt64 issued,PersistInt64 (issued+900)]
      pure tokenValue

createReusableSessionToken :: SessionTokenTtl -> PartyId -> Maybe Text -> SqlPersistT IO Text
-- Never commit an outer credential/consent/provider transaction during issuance.
-- A read-only database cannot issue a session; errors roll back the whole operation.
createReusableSessionToken ttl pid label = do
  window <- sessionValidityWindow ttl
  createTokenWithLabel pid label (Just window)

-- | Insert a fresh random token. The validity window is @(issuedAtEpoch,
-- expiresAtEpoch)@; 'Nothing' is only meaningful for non-interactive labels.
createTokenWithLabel :: PartyId -> Maybe Text -> Maybe (Int64, Int64) -> SqlPersistT IO Text
createTokenWithLabel pid label window = do
  tokenValue <- liftIO (toText <$> nextRandom)
  inserted <- insertUnique (ApiToken tokenValue pid label True (fst <$> window) (snd <$> window))
  case inserted of
    Nothing -> createTokenWithLabel pid label window
    Just _ -> pure tokenValue

findReusableActiveToken :: PartyId -> Maybe Text -> SqlPersistT IO (Maybe Text)
findReusableActiveToken pid preferredLabel = do
  candidates <- case preferredLabel of
    Just lbl ->
      selectList
        [ ApiTokenPartyId ==. pid
        , ApiTokenActive ==. True
        , ApiTokenLabel ==. Just lbl
        ]
        [Asc ApiTokenId]
    Nothing ->
      selectList [ApiTokenPartyId ==. pid, ApiTokenActive ==. True] [Asc ApiTokenId]
  pure (apiTokenToken . entityVal <$> selectUniqueActiveToken candidates)

selectUniqueActiveToken :: [Entity ApiToken] -> Maybe (Entity ApiToken)
selectUniqueActiveToken [tokenEntity] = Just tokenEntity
selectUniqueActiveToken _ = Nothing

deactivatePasswordResetTokens :: PartyId -> SqlPersistT IO ()
deactivatePasswordResetTokens pid = do
  tokens <- selectList [ApiTokenPartyId ==. pid, ApiTokenActive ==. True] []
  forM_ tokens $ \(Entity tokenId tok) ->
    case apiTokenLabel tok of
      Just lbl | "password-reset:" `T.isPrefixOf` lbl ->
        update tokenId [ApiTokenActive =. False]
      _ -> pure ()

toLoginResponse :: Text -> AuthedUser -> LoginResponse
toLoginResponse sessionToken AuthedUser{..} = LoginResponse
  { token = sessionToken
  , partyId = fromSqlKey auPartyId
  , roles = auRoles
  , modules = map moduleName (Set.toList auModules)
  , accountCreated = Nothing
  }

ensureFanProfileIfMissing :: PartyId -> Text -> UTCTime -> SqlPersistT IO ()
ensureFanProfileIfMissing pid label nowVal = do
  mProfile <- getBy (UniqueFanProfile pid)
  case mProfile of
    Just _ -> pure ()
    Nothing -> insert_ FanProfile
      { fanProfileFanPartyId = pid
      , fanProfileDisplayName = Just label
      , fanProfileAvatarUrl = Nothing
      , fanProfileFavoriteGenres = Nothing
      , fanProfileBio = Nothing
      , fanProfileCity = Nothing
      , fanProfileCreatedAt = nowVal
      , fanProfileUpdatedAt = Nothing
      }

cleanOptional :: Maybe Text -> Maybe Text
cleanOptional Nothing = Nothing
cleanOptional (Just raw) =
  let trimmed = T.strip raw
  in if T.null trimmed then Nothing else Just trimmed

throwBadRequest :: Text -> AppM a
throwBadRequest msg = throwError err400 { errBody = BL.fromStrict (TE.encodeUtf8 msg) }
