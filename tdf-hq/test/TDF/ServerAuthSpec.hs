{-# LANGUAGE OverloadedStrings #-}

module TDF.ServerAuthSpec (spec) where

import qualified Data.ByteString.Lazy.Char8 as BL8
import qualified Data.Aeson as A
import Control.Monad (forM_)
import Data.Char (chr)
import Data.Int (Int64)
import Data.Either (isLeft, isRight)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Database.Persist (Entity (..), Key)
import Database.Persist.Sql (toSqlKey)
import Servant (ServerError (errBody, errHTTPCode))
import Test.Hspec
import Test.QuickCheck (Positive (..), property)

import TDF.Auth
  ( AuthedUser (..)
  , ModuleAccess (..)
  , hasModuleAccess
  , apiTokenWithinValidity
  , isInteractiveSessionLabel
  , modulesForRoles
  , resolveUsernameFromLabel
  , validateModuleAccess
  )
import TDF.DTO (AppleFullName (..), ArtistInvitationLinkCreate (..), LoginRequest (..), SignupRequest)
import TDF.AppleSignIn (AppleIdentity (..))
import TDF.Models (ApiToken (..), RoleEnum (..), UserCredential (..), roleFromText, roleToText)
import TDF.ServerAuth
  ( AppleProfile (..)
  , GoogleIdTokenInfo (..)
  , appleDisplayName
  , appleProfileFromIdentity
  , providerAccountEmailInUseError
  , validateAppleAccountCreationTerms
  , validateAppleFullName
  , validateAppleIdentityTokenInput
  , validateAppleNonceInput
  , GoogleProfile (..)
  , recoveryWindowValid
  , normalizeAuthEmailAddress
  , parsePasswordChangeAuthToken
  , selectUniqueGoogleLoginCredential
  , selectUniqueLoginEmailCredential
  , selectUniquePasswordResetCredential
  , validateCurrentPasswordInput
  , validateGoogleAccountCreationTerms
  , validateGoogleIdTokenInput
  , validateLoginRequest
  , validateGoogleIdTokenInfo
  , validateGoogleTokenExpiry
  , sanitizeGoogleProfilePicture
  , validatePasswordChangeUsernameInput
  , validatePasswordResetToken
  , validateOptionalSignupClaimArtistId
  , validateSignupDisplayName
  , validateSignupFanArtistIds
  , validateSignupGoogleIdToken
  , validateSignupTermsAcceptance
  , validateOptionalSignupPhone
  , validateOnboardingFirstValue
  , validateOnboardingIntent
  , validateArtistInvitation
  , artistInvitationTokenHash
  , validateArtistInvitationLinkCreate
  , artistInvitationStatus
  , isOnboardingEligible
  )

spec :: Spec
spec = do
  recoveryWindowSpec
  appleSessionValiditySpec
  authEmailSpec
  moduleAccessSpec
  loginRequestSpec
  currentPasswordInputSpec
  passwordChangeUsernameSpec
  passwordChangeAuthHeaderSpec
  tokenLabelUsernameSpec
  signupContractSpec
  signupDisplayNameSpec
  signupGoogleIdTokenSpec
  signupTermsAcceptanceSpec
  googleAccountCreationTermsSpec
  signupPhoneSpec
  signupFanArtistIdsSpec
  signupArtistClaimAuthoritySpec
  artistInvitationSpec
  onboardingProgressSpec
  passwordResetTokenSpec
  googleIdTokenInputSpec
  googleTokenInfoSpec
  appleLoginInputSpec
  loginEmailFallbackSpec
  googleLoginEmailFallbackSpec
  passwordResetDeliverySpec

authEmailSpec :: Spec
authEmailSpec = describe "normalizeAuthEmailAddress" $ do
  it "normalizes a maximum-sized auth email before signup or reset flows use it" $ do
    let localPart = T.replicate 64 "a"
        domain =
          T.intercalate
            "."
            [ T.replicate 63 "b"
            , T.replicate 63 "c"
            , T.replicate 61 "d"
            ]
        email = localPart <> "@" <> domain
    T.length email `shouldBe` 254
    normalizeAuthEmailAddress (" " <> T.toUpper email <> " ") `shouldBe` Just email

  it "rejects oversized auth email parts before database or email fallbacks run" $ do
    normalizeAuthEmailAddress (T.replicate 65 "a" <> "@example.com")
      `shouldBe` Nothing
    normalizeAuthEmailAddress ("user@" <> T.replicate 64 "b" <> ".com")
      `shouldBe` Nothing
    normalizeAuthEmailAddress
      ( T.replicate 64 "a"
          <> "@"
          <> T.intercalate
            "."
            [ T.replicate 63 "b"
            , T.replicate 63 "c"
            , T.replicate 62 "d"
            ]
      )
      `shouldBe` Nothing

  it "rejects ambiguous final domain labels before auth fallback lookups run" $ do
    normalizeAuthEmailAddress "ada@example.123" `shouldBe` Nothing
    normalizeAuthEmailAddress "ada@example.c" `shouldBe` Nothing
    normalizeAuthEmailAddress "ada@example.co" `shouldBe` Just "ada@example.co"

moduleAccessSpec :: Spec
moduleAccessSpec = describe "validateModuleAccess" $ do
  let mkUser roles =
        AuthedUser
          { auPartyId = toSqlKey 1
          , auRoles = roles
          , auModules = modulesForRoles roles
          , auApiTokenId = Nothing
          , auSessionWitness = Nothing
          }
      assertRejected expectedMessage result =
        case result of
          Left err -> do
            errHTTPCode err `shouldBe` 403
            BL8.unpack (errBody err) `shouldContain` expectedMessage
          Right value ->
            expectationFailure ("Expected module access to be rejected, got " <> show value)

  it "allows coherent users with the required module grant" $
    validateModuleAccess ModuleAdmin (mkUser [Admin]) `shouldBe` Right ()

  it "keeps Agency as an explicit low-privilege role instead of falling through auth grants" $ do
    roleToText Agency `shouldBe` "Agency"
    roleFromText "agency" `shouldBe` Just Agency
    modulesForRoles [Agency] `shouldBe` modulesForRoles []
    hasModuleAccess ModuleAdmin (mkUser [Agency]) `shouldBe` False
    assertRejected
      "Missing access to module: Admin"
      (validateModuleAccess ModuleAdmin (mkUser [Agency]))

  it "denies direct module checks for impossible party ids or duplicate roles" $ do
    hasModuleAccess ModuleAdmin (mkUser [Admin]) `shouldBe` True
    hasModuleAccess
      ModuleAdmin
      ((mkUser [Admin]) { auPartyId = toSqlKey 0 })
      `shouldBe` False
    hasModuleAccess ModuleAdmin (mkUser [Admin, Admin]) `shouldBe` False

  it "honors persisted module grants independently of legacy role-to-module defaults" $ do
    let persistedGrantUser =
          (mkUser [Fan, Customer]) { auModules = Set.singleton ModuleAdmin }
    hasModuleAccess ModuleAdmin persistedGrantUser `shouldBe` True
    validateModuleAccess ModuleAdmin persistedGrantUser `shouldBe` Right ()

  it "rejects impossible party ids or incoherent grants before handler authorization" $ do
    assertRejected "Valid authenticated party required" $
      validateModuleAccess
        ModuleAdmin
        ((mkUser [Admin]) { auPartyId = toSqlKey 0 })
    assertRejected "Missing access to module: Admin" $
      validateModuleAccess ModuleAdmin (mkUser [Fan])
    assertRejected "Role grants must be unique" $
      validateModuleAccess ModuleAdmin (mkUser [Admin, Admin])

loginRequestSpec :: Spec
loginRequestSpec = describe "validateLoginRequest" $ do
  it "trims canonical login inputs before credential lookup" $
    case validateLoginRequest (LoginRequest " ada@example.com " " TempPass123! ") of
      Right (LoginRequest usernameVal passwordVal) -> do
        usernameVal `shouldBe` "ada@example.com"
        passwordVal `shouldBe` "TempPass123!"
      Left err ->
        expectationFailure ("Expected valid login request, got " <> show err)

  it "rejects malformed login inputs before database fallback lookup" $ do
    let hiddenFormat = T.singleton (chr 0x200D)
        assertRejected label request =
          case validateLoginRequest request of
            Left err -> do
              errHTTPCode err `shouldBe` 400
              BL8.unpack (errBody err) `shouldContain` label
            Right value ->
              expectationFailure ("Expected invalid login request, got " <> show value)
    assertRejected "Username is required" (LoginRequest "   " "TempPass123!")
    assertRejected
      "Username must not contain whitespace"
      (LoginRequest "ada example" "TempPass123!")
    assertRejected
      "hidden formatting"
      (LoginRequest ("ada" <> hiddenFormat <> "@example.com") "TempPass123!")
    assertRejected "Password is required" (LoginRequest "ada@example.com" "   ")
    assertRejected
      "Password must not contain control characters"
      (LoginRequest "ada@example.com" "Temp\nPass123!")
    assertRejected
      "Password must not contain hidden formatting characters"
      (LoginRequest "ada@example.com" ("Temp" <> hiddenFormat <> "Pass123!"))

currentPasswordInputSpec :: Spec
currentPasswordInputSpec = describe "validateCurrentPasswordInput" $ do
  it "trims current passwords before the password-change credential check" $
    validateCurrentPasswordInput "  old-pass  " `shouldBe` Right "old-pass"

  it "rejects current passwords that bcrypt would truncate before password-change lookup" $ do
    let assertRejected label rawPassword =
          case validateCurrentPasswordInput rawPassword of
            Left err -> do
              errHTTPCode err `shouldBe` 400
              BL8.unpack (errBody err) `shouldContain` label
            Right value ->
              expectationFailure ("Expected invalid current password, got " <> show value)
    assertRejected "Current password is required" "   "
    assertRejected "72 bytes or fewer" (T.replicate 73 "a")
    assertRejected "control characters" "old\npass"
    assertRejected
      "hidden formatting"
      ("old" <> T.singleton (chr 0x200D) <> "pass")

passwordChangeUsernameSpec :: Spec
passwordChangeUsernameSpec = describe "validatePasswordChangeUsernameInput" $ do
  it "trims explicit usernames before password-change credential lookup" $
    validatePasswordChangeUsernameInput " ada@example.com "
      `shouldBe` Right "ada@example.com"

  it "rejects malformed explicit usernames before password-change credential lookup" $ do
    let hiddenFormat = T.singleton (chr 0x200D)
        assertRejected label rawUsername =
          case validatePasswordChangeUsernameInput rawUsername of
            Left err -> do
              errHTTPCode err `shouldBe` 400
              BL8.unpack (errBody err) `shouldContain` label
            Right value ->
              expectationFailure
                ("Expected invalid password-change username, got " <> show value)
    assertRejected "Username is required" "   "
    assertRejected "Username must be 254 characters or fewer" (T.replicate 255 "a")
    assertRejected
      "Username must not contain whitespace"
      "ada example"
    assertRejected
      "hidden formatting"
      ("ada" <> hiddenFormat <> "@example.com")

passwordChangeAuthHeaderSpec :: Spec
passwordChangeAuthHeaderSpec = describe "parsePasswordChangeAuthToken" $ do
  it "requires literal spaces before password-change token fallback lookup" $ do
    parsePasswordChangeAuthToken " Bearer session-token "
      `shouldBe` Right "session-token"

    let assertRejected rawHeader =
          case parsePasswordChangeAuthToken rawHeader of
            Left err -> do
              errHTTPCode err `shouldBe` 400
              BL8.unpack (errBody err)
                `shouldContain` "Authorization header must be Bearer <token>"
            Right value ->
              expectationFailure
                ("Expected malformed Authorization header to be rejected, got " <> show value)

    assertRejected "Bearer\tsession-token"
    assertRejected ("Bearer" <> T.singleton (chr 0x00A0) <> "session-token")

  it "rejects non-ASCII and delimiter token characters before password-change fallback lookup" $ do
    let assertRejected rawHeader =
          case parsePasswordChangeAuthToken rawHeader of
            Left err -> do
              errHTTPCode err `shouldBe` 400
              BL8.unpack (errBody err)
                `shouldContain` "Authorization header must be Bearer <token>"
            Right value ->
              expectationFailure
                ("Expected malformed Authorization token to be rejected, got " <> show value)

    assertRejected "Bearer sesión-token"
    assertRejected "Bearer session;token"

tokenLabelUsernameSpec :: Spec
tokenLabelUsernameSpec = describe "resolveUsernameFromLabel" $ do
  it "keeps generated auth labels usable as current-session username fallbacks" $ do
    resolveUsernameFromLabel " password-login: ada@example.com "
      `shouldBe` Just "ada@example.com"
    resolveUsernameFromLabel "google-login:ada@example.com"
      `shouldBe` Just "ada@example.com"
    resolveUsernameFromLabel "apple-login:ada@example.com"
      `shouldBe` Just "ada@example.com"

  it "rejects malformed stored label usernames before session fallback rendering" $ do
    let hiddenFormat = T.singleton (chr 0x200D)
    resolveUsernameFromLabel ("password-login:ada" <> hiddenFormat <> "@example.com")
      `shouldBe` Nothing
    resolveUsernameFromLabel "password-login:ada example.com"
      `shouldBe` Nothing
    resolveUsernameFromLabel "password-login:password-reset:ada@example.com"
      `shouldBe` Nothing
    resolveUsernameFromLabel "google-login:../ada@example.com"
      `shouldBe` Nothing
    resolveUsernameFromLabel "password-reset:ada@example.com?next=/admin"
      `shouldBe` Nothing
    resolveUsernameFromLabel ("password-login:" <> T.replicate 255 "a")
      `shouldBe` Nothing

signupContractSpec :: Spec
signupContractSpec = describe "SignupRequest canonical security contract" $ do
  it "rejects caller-selected roles instead of accepting a legacy string list" $ do
    let withRoleList = A.eitherDecode
          "{\"firstName\":\"Ada\",\"lastName\":\"Lovelace\",\"email\":\"ada@example.com\",\"password\":\"TempPass123!\",\"roles\":[\"Admin\"]}"
          :: Either String SignupRequest
        withRoleId = A.eitherDecode
          "{\"firstName\":\"Ada\",\"lastName\":\"Lovelace\",\"email\":\"ada@example.com\",\"password\":\"TempPass123!\",\"roleId\":\"f683a8fc-39aa-4635-a56d-b1e43e603a9f\"}"
          :: Either String SignupRequest
    withRoleList `shouldSatisfy` isLeft
    withRoleId `shouldSatisfy` isLeft

  it "rejects null signup artist relationship fields instead of using empty fallbacks" $ do
    let assertNullRejected :: String -> Expectation
        assertNullRejected fieldName =
          let rawSignup =
                BL8.pack $
                  "{\"firstName\":\"Ada\",\"lastName\":\"Lovelace\","
                    <> "\"email\":\"ada@example.com\",\"password\":\"TempPass123!\","
                    <> "\"" <> fieldName <> "\":null}"
          in case A.eitherDecode rawSignup :: Either String SignupRequest of
            Left err ->
              err `shouldContain` (fieldName <> " must be omitted instead of null")
            Right value ->
              expectationFailure
                ( "Expected null signup "
                    <> fieldName
                    <> " to be rejected, got "
                    <> show value
                )
    assertNullRejected "fanArtistIds"
    assertNullRejected "claimArtistId"
    assertNullRejected "onboardingIntent"

  it "rejects removed role-dependent internship fields" $
    ( A.eitherDecode
        "{\"firstName\":\"Ada\",\"lastName\":\"Lovelace\",\"email\":\"ada@example.com\",\"password\":\"TempPass123!\",\"internshipStartAt\":\"2026-08-07\"}"
        :: Either String SignupRequest
    ) `shouldSatisfy` isLeft

signupDisplayNameSpec :: Spec
signupDisplayNameSpec = describe "validateSignupDisplayName" $ do
  it "trims signup name parts into the stored display name" $
    validateSignupDisplayName "  Ada  " "  Lovelace  "
      `shouldBe` Right "Ada Lovelace"

  it "rejects hidden formatting characters before signup stores ambiguous display names" $ do
    let hiddenFormat = T.singleton (chr 0x200D)
        assertRejected label result =
          case result of
            Left err -> do
              errHTTPCode err `shouldBe` 400
              BL8.unpack (errBody err) `shouldContain` label
              BL8.unpack (errBody err) `shouldContain` "hidden formatting"
            Right value ->
              expectationFailure
                ("Expected hidden formatting character to be rejected, got " <> show value)
    assertRejected "firstName" $
      validateSignupDisplayName ("Ada" <> hiddenFormat) "Lovelace"
    assertRejected "lastName" $
      validateSignupDisplayName "Ada" ("Love" <> hiddenFormat <> "lace")

  it "rejects punctuation-only signup names before profile fallback rendering" $
    case validateSignupDisplayName " ... " " --- " of
      Left err -> do
        errHTTPCode err `shouldBe` 400
        BL8.unpack (errBody err) `shouldContain` "displayName must include at least one letter or digit"
      Right value ->
        expectationFailure
          ("Expected punctuation-only display name to be rejected, got " <> show value)

signupGoogleIdTokenSpec :: Spec
signupGoogleIdTokenSpec = describe "validateSignupGoogleIdToken" $ do
  it "rejects explicit null signup Google tokens instead of falling back to password signup" $
    let rawSignup =
          "{\"firstName\":\"Ada\",\"lastName\":\"Lovelace\","
            <> "\"email\":\"ada@example.com\",\"password\":\"TempPass123!\","
            <> "\"googleIdToken\":null}"
    in case A.eitherDecode rawSignup :: Either String SignupRequest of
      Left err ->
        err `shouldContain` "googleIdToken must be omitted instead of null"
      Right value ->
        expectationFailure
          ("Expected null signup googleIdToken to be rejected, got " <> show value)

  it "rejects Google id tokens on password signup instead of silently ignoring them" $ do
    validateSignupGoogleIdToken Nothing `shouldBe` Right ()
    validateSignupGoogleIdToken (Just "   ") `shouldBe` Right ()
    case validateSignupGoogleIdToken (Just "header.payload.signature") of
      Left err -> do
        errHTTPCode err `shouldBe` 400
        BL8.unpack (errBody err)
          `shouldContain` "googleIdToken is not supported on password signup"
      Right value ->
        expectationFailure
          ("Expected password signup googleIdToken to be rejected, got " <> show value)

signupTermsAcceptanceSpec :: Spec
signupTermsAcceptanceSpec = describe "validateSignupTermsAcceptance" $ do
  it "keeps login-only clients compatible while accepting the supported first-party terms" $ do
    validateSignupTermsAcceptance Nothing Nothing `shouldBe` Right Nothing
    validateSignupTermsAcceptance (Just True) (Just " tdf-account-terms-v1 ")
      `shouldBe` Right (Just "tdf-account-terms-v1")

  it "rejects partial, refused, unknown, empty, and oversized consent pairs" $ do
    let assertInvalid result = case result of
          Left err -> errHTTPCode err `shouldBe` 400
          Right value -> expectationFailure ("Expected invalid terms acceptance, got " <> show value)
    assertInvalid (validateSignupTermsAcceptance (Just False) (Just "tdf-account-terms-v1"))
    assertInvalid (validateSignupTermsAcceptance (Just True) Nothing)
    assertInvalid (validateSignupTermsAcceptance Nothing (Just "tdf-account-terms-v1"))
    assertInvalid (validateSignupTermsAcceptance (Just True) (Just "unknown-terms-v9"))
    assertInvalid (validateSignupTermsAcceptance (Just True) (Just "   "))
    assertInvalid (validateSignupTermsAcceptance (Just True) (Just (T.replicate 101 "x")))

googleAccountCreationTermsSpec :: Spec
googleAccountCreationTermsSpec = describe "validateGoogleAccountCreationTerms" $ do
  it "allows provisioning only when the Google request carries accepted versioned terms" $ do
    validateGoogleAccountCreationTerms (Just True) (Just "tdf-account-terms-v1") `shouldBe` Right ()
    validateGoogleAccountCreationTerms (Just True) (Just "unknown-terms-v9") `shouldSatisfy` isLeft
    validateGoogleAccountCreationTerms (Just True) Nothing `shouldSatisfy` isLeft
    validateGoogleAccountCreationTerms Nothing (Just "tdf-account-terms-v1") `shouldSatisfy` isLeft
    validateGoogleAccountCreationTerms (Just False) (Just "tdf-account-terms-v1") `shouldSatisfy` isLeft

signupPhoneSpec :: Spec
signupPhoneSpec = describe "validateOptionalSignupPhone" $ do
  it "normalizes explicit signup phone separators before persistence" $
    validateOptionalSignupPhone (Just " +593 99 123 4567 ")
      `shouldBe` Right (Just "+593991234567")

  it "rejects Unicode line or hidden phone separators before signup persistence" $ do
    let assertRejected rawPhone =
          case validateOptionalSignupPhone (Just rawPhone) of
            Left err -> do
              errHTTPCode err `shouldBe` 400
              BL8.unpack (errBody err) `shouldContain` "phone must be a valid phone number"
            Right value ->
              expectationFailure
                ("Expected unsafe signup phone to be rejected, got " <> show value)
    assertRejected ("099" <> T.singleton (chr 0x2028) <> "1234567")
    assertRejected ("099" <> T.singleton (chr 0x2029) <> "1234567")
    assertRejected ("099" <> T.singleton (chr 0x200D) <> "1234567")

  it "rejects non-ASCII phone digits and separators before canonical E.164 persistence" $ do
    let assertRejected rawPhone =
          case validateOptionalSignupPhone (Just rawPhone) of
            Left err -> do
              errHTTPCode err `shouldBe` 400
              BL8.unpack (errBody err) `shouldContain` "phone must be a valid phone number"
            Right value ->
              expectationFailure
                ("Expected non-ASCII signup phone to be rejected, got " <> show value)
    assertRejected ("099" <> T.singleton (chr 0x00A0) <> "1234567")
    assertRejected $
      T.pack
        [ '+'
        , '\x0665'
        , '\x0669'
        , '\x0663'
        , '\x0669'
        , '\x0669'
        , '\x0661'
        , '\x0662'
        , '\x0663'
        , '\x0664'
        , '\x0665'
        ]

signupFanArtistIdsSpec :: Spec
signupFanArtistIdsSpec = describe "validateSignupFanArtistIds" $
  it "rejects oversized fan artist lists before signup target fallback lookup" $ do
    let artistIds = [1..51] :: [Int64]
    case validateSignupFanArtistIds (Just artistIds) of
      Left err -> do
        errHTTPCode err `shouldBe` 400
        BL8.unpack (errBody err)
          `shouldContain` "fanArtistIds must include 50 artists or fewer"
      Right value ->
        expectationFailure
          ("Expected oversized fanArtistIds to be rejected, got " <> show value)

signupArtistClaimAuthoritySpec :: Spec
signupArtistClaimAuthoritySpec = describe "password signup artist authority" $ do
  it "permits independent account creation without an artist claim" $
    validateOptionalSignupClaimArtistId Nothing `shouldBe` Right Nothing
  it "rejects every positive caller-selected identity across the Int64 domain" $
    property $ \(Positive artistId) ->
      case validateOptionalSignupClaimArtistId (Just (artistId :: Int64)) of
        Left err -> errHTTPCode err == 403
        Right _ -> False
  it "retains malformed identifier validation" $
    mapM_ (\artistId -> case validateOptionalSignupClaimArtistId (Just artistId) of
      Left err -> errHTTPCode err `shouldBe` 400
      Right _ -> expectationFailure "Invalid artist identity accepted") [0, -1]

artistInvitationSpec :: Spec
artistInvitationSpec = describe "artist invitation links" $ do
  let rejectsInvitation raw = case validateArtistInvitation raw of
        Left err -> do
          errHTTPCode err `shouldBe` 400
          BL8.unpack (errBody err) `shouldContain` "personal invitation link token"
        Right value ->
          expectationFailure ("Expected invitation " <> show raw <> " to fail, got " <> show value)
  it "rejects public campaign names, which anyone can read from a shared URL" $ do
    rejectsInvitation "tu_escena_conectada_piloto"
    rejectsInvitation " Tu_Escena_Conectada_Piloto "
  it "rejects empty, malformed and nil tokens" $ do
    rejectsInvitation ""
    rejectsInvitation "not-a-token"
    rejectsInvitation "00000000-0000-0000-0000-000000000000"
  it "accepts a personal link token and canonicalizes it" $
    validateArtistInvitation " 3F2504E0-4F89-41D3-9A0C-0305E82C3301 "
      `shouldBe` Right "3f2504e0-4f89-41d3-9a0c-0305e82c3301"
  it "stores only a SHA-256 digest of the token" $
    artistInvitationTokenHash "abc"
      `shouldBe` "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  it "validates staff link requests with defaults and bounds" $ do
    validateArtistInvitationLinkCreate (ArtistInvitationLinkCreate " Banda Sur " Nothing Nothing)
      `shouldBe'` Right ("Banda Sur", "tu_escena_conectada_piloto", 30)
    validateArtistInvitationLinkCreate (ArtistInvitationLinkCreate "Banda" (Just " Otra_Campana_2 ") (Just 90))
      `shouldBe'` Right ("Banda", "otra_campana_2", 90)
    mapM_ (\payload -> validateArtistInvitationLinkCreate payload `shouldSatisfy` isLeft)
      [ ArtistInvitationLinkCreate "   " Nothing Nothing
      , ArtistInvitationLinkCreate (T.replicate 121 "a") Nothing Nothing
      , ArtistInvitationLinkCreate "Banda\nSur" Nothing Nothing
      , ArtistInvitationLinkCreate "Banda" (Just "otra campana") Nothing
      , ArtistInvitationLinkCreate "Banda" Nothing (Just 0)
      , ArtistInvitationLinkCreate "Banda" Nothing (Just 91)
      ]
  it "reports redeemed, revoked, expired and active links" $ do
    let now = UTCTime (fromGregorian 2026 10 7) 0
        later = addUTCTime 3600 now
        earlier = addUTCTime (-3600) now
    artistInvitationStatus now later (Just earlier) Nothing `shouldBe` "redeemed"
    artistInvitationStatus now later Nothing (Just earlier) `shouldBe` "revoked"
    artistInvitationStatus now earlier Nothing Nothing `shouldBe` "expired"
    artistInvitationStatus now later Nothing Nothing `shouldBe` "active"
  where
    shouldBe' actual expected = either (Left . errHTTPCode) Right actual `shouldBe` either (Left . errHTTPCode) Right expected

onboardingProgressSpec :: Spec
onboardingProgressSpec = describe "account-bound onboarding progress" $ do
  let now = UTCTime (fromGregorian 2026 9 6) (secondsToDiffTime 43200)
      assertBadRequest result =
        case result of
          Left err -> errHTTPCode err `shouldBe` 400
          Right value -> expectationFailure ("Expected onboarding value to be rejected, got " <> show value)

  it "accepts only supported personalization intents and first useful actions" $ do
    validateOnboardingIntent " Follow_Artists " `shouldBe` Right "follow_artists"
    validateOnboardingFirstValue " ARTIST_FOLLOWED " `shouldBe` Right "artist_followed"
    assertBadRequest (validateOnboardingIntent "admin")
    assertBadRequest (validateOnboardingFirstValue "login_completed")

  it "requires an authoritative recent signup and no completion" $ do
    isOnboardingEligible now (Just now) Nothing `shouldBe` True
    isOnboardingEligible now (Just (addUTCTime (-86400) now)) Nothing `shouldBe` True
    isOnboardingEligible now (Just (addUTCTime (-86401) now)) Nothing `shouldBe` False
    isOnboardingEligible now (Just (addUTCTime 1 now)) Nothing `shouldBe` False
    isOnboardingEligible now Nothing Nothing `shouldBe` False
    isOnboardingEligible now (Just now) (Just now) `shouldBe` False

passwordResetTokenSpec :: Spec
passwordResetTokenSpec = describe "validatePasswordResetToken" $ do
  it "trims surrounding whitespace on canonical reset tokens before confirmation" $
    validatePasswordResetToken "  550e8400-e29b-41d4-a716-446655440000  "
      `shouldBe` Right "550e8400-e29b-41d4-a716-446655440000"

  it "canonicalizes uppercase UUID reset tokens before confirmation" $
    validatePasswordResetToken "550E8400-E29B-41D4-A716-446655440000"
      `shouldBe` Right "550e8400-e29b-41d4-a716-446655440000"

  it "rejects nil UUID reset tokens before the confirm flow performs a database lookup" $
    case validatePasswordResetToken "00000000-0000-0000-0000-000000000000" of
      Left err -> do
        errHTTPCode err `shouldBe` 400
        BL8.unpack (errBody err) `shouldContain` "Token format is invalid"
      Right value ->
        expectationFailure ("Expected nil reset token to be rejected, got " <> show value)

  it "rejects blank reset tokens instead of querying the database with empty input" $
    case validatePasswordResetToken "   " of
      Left err -> do
        errHTTPCode err `shouldBe` 400
        BL8.unpack (errBody err) `shouldContain` "Token is required"
      Right value ->
        expectationFailure ("Expected blank reset token to be rejected, got " <> show value)

  it "rejects oversized reset tokens before the confirm path performs a token lookup" $
    case validatePasswordResetToken (T.replicate 513 "a") of
      Left err -> do
        errHTTPCode err `shouldBe` 400
        BL8.unpack (errBody err) `shouldContain` "Token must be 512 characters or fewer"
      Right value ->
        expectationFailure ("Expected oversized reset token to be rejected, got " <> show value)

  it "rejects whitespace or control characters inside reset tokens" $ do
    let assertRejected rawToken =
          case validatePasswordResetToken rawToken of
            Left err -> do
              errHTTPCode err `shouldBe` 400
              BL8.unpack (errBody err) `shouldContain` "Token must not contain whitespace or control characters"
            Right value ->
              expectationFailure ("Expected malformed reset token to be rejected, got " <> show value)
    assertRejected "550e8400 e29b-41d4-a716-446655440000"
    assertRejected "550e8400-e29b-41d4-a716-\n446655440000"

  it "rejects non-UUID reset tokens before the confirm flow performs a database lookup" $
    case validatePasswordResetToken "not-a-real-reset-token" of
      Left err -> do
        errHTTPCode err `shouldBe` 400
        BL8.unpack (errBody err) `shouldContain` "Token format is invalid"
      Right value ->
        expectationFailure ("Expected malformed reset token to be rejected, got " <> show value)

googleIdTokenInputSpec :: Spec
googleIdTokenInputSpec = describe "validateGoogleIdTokenInput" $ do
  it "trims canonical Google id tokens before tokeninfo verification" $
    validateGoogleIdTokenInput "  header.payload.signature  "
      `shouldBe` Right "header.payload.signature"

  it "rejects malformed Google id tokens before tokeninfo fallback verification" $ do
    let hiddenFormat = T.singleton (chr 0x200D)
        assertRejected expectedMessage rawToken =
          case validateGoogleIdTokenInput rawToken of
            Left err -> do
              errHTTPCode err `shouldBe` 400
              BL8.unpack (errBody err) `shouldContain` expectedMessage
            Right value ->
              expectationFailure
                ("Expected invalid Google idToken to be rejected, got " <> show value)
    assertRejected "Google idToken is required" "   "
    assertRejected "Google idToken must not contain whitespace" "\theader.payload.signature"
    assertRejected "Google idToken must not contain whitespace" "header.payload.signature\n"
    assertRejected
      "Google idToken must not contain whitespace"
      (T.singleton (chr 0x00A0) <> "header.payload.signature")
    assertRejected "Google idToken must not contain whitespace" "header.payload signature"
    assertRejected
      "Google idToken must not contain control characters"
      "header.payload\NULsignature"
    assertRejected
      "Google idToken must not contain hidden formatting"
      ("header" <> hiddenFormat <> ".payload")
    assertRejected "Google idToken must contain only ASCII characters" "header.páyload.signature"
    assertRejected
      "Google idToken must be a JWT with three non-empty segments"
      "header.payload"
    assertRejected
      "Google idToken must be a JWT with three non-empty segments"
      "header..signature"
    assertRejected
      "Google idToken segments must contain only base64url characters"
      "header.payload.signature="
    assertRejected
      "Google idToken segments must contain only base64url characters"
      "header.pay+load.signature"
    assertRejected
      "Google idToken must be 4096 characters or fewer"
      (T.replicate 4097 "a")

googleTokenInfoSpec :: Spec
googleTokenInfoSpec = describe "validateGoogleIdTokenInfo" $ do
  it "keeps only an https Google-hosted picture from the token" $ do
    let pictureOf raw =
          either (const Nothing) gpPicture
            (validateGoogleIdTokenInfo (Just "client-id") googleTokenInfo { gitPicture = raw })
    pictureOf Nothing `shouldBe` Nothing
    pictureOf (Just "https://lh3.googleusercontent.com/a/ACg8oc=s96-c")
      `shouldBe` Just "https://lh3.googleusercontent.com/a/ACg8oc=s96-c"
    pictureOf (Just "  https://lh3.googleusercontent.com/a/x  ")
      `shouldBe` Just "https://lh3.googleusercontent.com/a/x"
    forM_
      [ "   "
      , "http://lh3.googleusercontent.com/a/x"
      , "https://example.com/me.png"
      , "https://googleusercontent.com.example.com/a"
      , "https://googleusercontent.com/a"
      , "https://x@lh3.googleusercontent.com/a"
      , "https://lh3.googleusercontent.com:8443/a"
      , "https://lh3.googleusercontent.com/a b"
      , "https://lh3.googleusercontent.com/" <> T.replicate 2100 "a"
      ] $ \raw -> do
        pictureOf (Just raw) `shouldBe` Nothing
        sanitizeGoogleProfilePicture (Just raw) `shouldBe` Nothing
  it "requires explicit boolean-like Google email_verified values before account fallback creation" $ do
    let decodeTokenInfo raw =
          A.eitherDecode (BL8.pack raw) :: Either String GoogleIdTokenInfo
        canonicalJson emailVerified =
          "{\"aud\":\"client-id\",\"email\":\"ada@example.com\","
            <> "\"sub\":\"google-sub-1\",\"iss\":\"https://accounts.google.com\","
            <> "\"exp\":\"4102444800\",\"email_verified\":" <> emailVerified <> "}"
        assertRejected raw expectedMessage =
          case decodeTokenInfo raw of
            Left err ->
              err `shouldContain` expectedMessage
            Right info ->
              expectationFailure
                ("Expected Google tokeninfo payload to be rejected, got " <> show info)

    case decodeTokenInfo (canonicalJson "true") of
      Right info ->
        gitEmailVerified info `shouldBe` True
      Left err ->
        expectationFailure ("Expected boolean email_verified to decode, got " <> err)

    case decodeTokenInfo (canonicalJson "\"false\"") of
      Right info ->
        gitEmailVerified info `shouldBe` False
      Left err ->
        expectationFailure ("Expected string email_verified to decode, got " <> err)

    assertRejected
      "{\"aud\":\"client-id\",\"email\":\"ada@example.com\",\"sub\":\"google-sub-1\",\"iss\":\"https://accounts.google.com\"}"
      "key \"email_verified\" not found"
    assertRejected
      (canonicalJson "\"yes\"")
      "email_verified must be a boolean"

  it "rejects expired provider tokens including the exact expiration boundary" $ do
    let epoch = UTCTime (fromGregorian 1970 1 1) 0
    validateGoogleTokenExpiry (addUTCTime 100 epoch) googleTokenInfo { gitExp = 99 } `shouldSatisfy` isLeft
    validateGoogleTokenExpiry (addUTCTime 100 epoch) googleTokenInfo { gitExp = 100 } `shouldSatisfy` isLeft
    validateGoogleTokenExpiry (addUTCTime 100 epoch) googleTokenInfo { gitExp = 101 } `shouldBe` Right ()

  let web = "3700622137-4mvs5oc77n07e09pk32hk6n4ol07cjpl.apps.googleusercontent.com"
      mobile = "1016946267087-mvr22vuc8dql37fem7aa1msdnatjvhh4.apps.googleusercontent.com"
      validate configured audience =
        validateGoogleIdTokenInfo configured (googleTokenInfo { gitAud = audience })
  it "accepts both registered TDF login audiences for the production web client" $ do
    validate (Just web) web `shouldSatisfy` isRight
    validate (Just web) mobile `shouldSatisfy` isRight
  it "rejects other audiences, including lookalikes in the same Google project" $ do
    validate (Just web) "1016946267087-other.apps.googleusercontent.com" `shouldSatisfy` isLeft
    validate (Just web) (mobile <> ".example") `shouldSatisfy` isLeft
  it "keeps other configurations isolated and requires a configured audience" $ do
    validate (Just "client-id") "client-id" `shouldSatisfy` isRight
    validate (Just "client-id") mobile `shouldSatisfy` isLeft
    validate Nothing mobile `shouldSatisfy` isLeft
  it "still rejects an invalid issuer or unverified email for the mobile audience" $ do
    let mobileInfo = googleTokenInfo { gitAud = mobile }
    validateGoogleIdTokenInfo (Just web) (mobileInfo { gitIss = Nothing }) `shouldSatisfy` isLeft
    validateGoogleIdTokenInfo (Just web) (mobileInfo { gitEmailVerified = False })
      `shouldSatisfy` isLeft

  it "normalizes Google emails only after rejecting invalid token email shapes" $ do
    case validateGoogleIdTokenInfo (Just "client-id") googleTokenInfo of
      Right profile -> do
        gpEmail profile `shouldBe` "ada@example.com"
        gpSubject profile `shouldBe` "google-sub-1"
        gpIssuer profile `shouldBe` "https://accounts.google.com"
        gpName profile `shouldBe` Just "Ada Lovelace"
      Left err ->
        expectationFailure ("Expected valid Google token info, got " <> T.unpack err)

    case validateGoogleIdTokenInfo
      (Just "client-id")
      googleTokenInfo { gitEmail = "ada@localhost" } of
      Left err ->
        T.unpack err `shouldContain` "correo válido"
      Right profile ->
        expectationFailure
          ("Expected malformed Google token email to be rejected, got " <> show profile)

  it "preserves absence instead of private email for punctuation-only Google names" $
    case validateGoogleIdTokenInfo
      (Just "client-id")
      googleTokenInfo { gitName = Just " ... --- " } of
      Right profile ->
        gpName profile `shouldBe` Nothing
      Left err ->
        expectationFailure
          ("Expected punctuation-only Google profile name to remain absent, got " <> T.unpack err)

  it "rejects blank or unsafe Google subjects before account fallback creation" $ do
    let hiddenFormat = T.singleton (chr 0x200D)
        assertRejected rawSubject =
          case validateGoogleIdTokenInfo
            (Just "client-id")
            googleTokenInfo { gitSub = rawSubject } of
            Left err ->
              T.unpack err `shouldContain` "identificador válido"
            Right profile ->
              expectationFailure
                ("Expected malformed Google subject to be rejected, got " <> show profile)
    assertRejected "   "
    assertRejected "google sub 1"
    assertRejected "gøogle-sub-1"
    assertRejected (T.replicate 256 "a")
    assertRejected ("google-sub-" <> hiddenFormat <> "1")

  it "preserves absence instead of private email when Google profile names are unsafe" $ do
    let hiddenFormat = T.singleton (chr 0x200D)
        assertAbsent rawName =
          case validateGoogleIdTokenInfo
            (Just "client-id")
            googleTokenInfo { gitName = Just rawName } of
            Right profile ->
              gpName profile `shouldBe` Nothing
            Left err ->
              expectationFailure
                ("Expected unsafe Google profile name to remain absent, got " <> T.unpack err)
    assertAbsent ("Ada" <> hiddenFormat <> "Lovelace")
    assertAbsent "Ada\nLovelace"
    assertAbsent (T.replicate 161 "a")

loginEmailFallbackSpec :: Spec
loginEmailFallbackSpec = describe "selectUniqueLoginEmailCredential" $ do
  it "allows exactly one login email fallback credential candidate" $
    selectedLoginCredentialKey [credentialEntity 21 201]
      `shouldBe` Just (toSqlKey 21)

  it "rejects ambiguous login email fallback candidates instead of picking the first" $ do
    selectedLoginCredentialKey []
      `shouldBe` Nothing
    selectedLoginCredentialKey
      [ credentialEntity 21 201
      , credentialEntity 22 202
      ]
      `shouldBe` Nothing

googleLoginEmailFallbackSpec :: Spec
googleLoginEmailFallbackSpec = describe "selectUniqueGoogleLoginCredential" $ do
  it "allows absent or exactly one Google email credential candidate" $ do
    selectedGoogleCredentialKey []
      `shouldBe` Right Nothing
    selectedGoogleCredentialKey [credentialEntity 31 301]
      `shouldBe` Right (Just (toSqlKey 31))

  it "rejects ambiguous Google email credentials before account fallback creation" $
    case selectedGoogleCredentialKey
      [ credentialEntity 31 301
      , credentialEntity 32 302
      ] of
      Left err ->
        T.unpack err `shouldContain` "varias cuentas"
      Right value ->
        expectationFailure
          ("Expected ambiguous Google email credentials to fail, got " <> show value)

passwordResetDeliverySpec :: Spec
passwordResetDeliverySpec = describe "selectUniquePasswordResetCredential" $ do
  it "allows exactly one password reset credential candidate" $
    selectedCredentialKey [credentialEntity 11 101]
      `shouldBe` Just (toSqlKey 11)

  it "rejects missing or ambiguous password reset credential candidates instead of picking the first match" $ do
    selectedCredentialKey []
      `shouldBe` Nothing
    selectedCredentialKey
      [ credentialEntity 11 101
      , credentialEntity 12 102
      ]
      `shouldBe` Nothing

credentialEntity :: Int64 -> Int64 -> Entity UserCredential
credentialEntity credentialId partyId =
  Entity
    (toSqlKey credentialId)
    UserCredential
      { userCredentialPartyId = toSqlKey partyId
      , userCredentialUsername = "reset@example.com"
      , userCredentialPasswordHash = "hash"
      , userCredentialActive = True
      }

googleTokenInfo :: GoogleIdTokenInfo
googleTokenInfo =
  GoogleIdTokenInfo
    { gitAud = "client-id"
    , gitEmail = " ADA@Example.COM "
    , gitEmailVerified = True
    , gitName = Just " Ada Lovelace "
    , gitPicture = Nothing
    , gitSub = "google-sub-1"
    , gitExp = 4102444800
    , gitIss = Just "https://accounts.google.com"
    }

credentialEntityKey :: Entity UserCredential -> Key UserCredential
credentialEntityKey (Entity key _) = key

selectedCredentialKey :: [Entity UserCredential] -> Maybe (Key UserCredential)
selectedCredentialKey = fmap credentialEntityKey . selectUniquePasswordResetCredential

selectedLoginCredentialKey :: [Entity UserCredential] -> Maybe (Key UserCredential)
selectedLoginCredentialKey = fmap credentialEntityKey . selectUniqueLoginEmailCredential

selectedGoogleCredentialKey
  :: [Entity UserCredential]
  -> Either T.Text (Maybe (Key UserCredential))
selectedGoogleCredentialKey =
  fmap (fmap credentialEntityKey) . selectUniqueGoogleLoginCredential

recoveryWindowSpec :: Spec
recoveryWindowSpec = describe "ID-SESSION-003 recovery expiry" $ do
  it "accepts issuance and rejects equality at expiry" $ do
    recoveryWindowValid 1000 1900 1000 `shouldBe` True
    recoveryWindowValid 1000 1900 1899 `shouldBe` True
    recoveryWindowValid 1000 1900 1900 `shouldBe` False
    recoveryWindowValid 1000 1900 999 `shouldBe` False
  it "accepts every second inside a translated window, never its deadline" $
    property $ \(Positive epochSeed) ->
      let issued = fromInteger ((epochSeed :: Integer) `mod` (toInteger (maxBound :: Int64) - 901))
          expires = issued + 900
      in all (recoveryWindowValid issued expires) [issued .. expires - 1]
          && not (recoveryWindowValid issued expires expires)
  it "does not accept malformed or overflow-shaped windows" $ do
    recoveryWindowValid (-1) 899 1 `shouldBe` False
    recoveryWindowValid 0 901 1 `shouldBe` False
    recoveryWindowValid (maxBound - 899) minBound maxBound `shouldBe` False

appleLoginInputSpec :: Spec
appleLoginInputSpec = describe "Sign in with Apple request handling" $ do
  it "applies the same explicit consent rule as Google before creating an account" $ do
    validateAppleAccountCreationTerms (Just True) (Just "tdf-account-terms-v1") `shouldBe` Right ()
    validateAppleAccountCreationTerms Nothing (Just "tdf-account-terms-v1") `shouldSatisfy` isLeft
    validateAppleAccountCreationTerms (Just True) Nothing `shouldSatisfy` isLeft
    validateAppleAccountCreationTerms (Just True) (Just "other") `shouldSatisfy` isLeft
    validateAppleAccountCreationTerms Nothing Nothing
      `shouldBe` Left "Accept the terms and privacy policy through the signup flow before creating a Apple account"

  it "names the provider in the existing-account refusal that clients match" $ do
    providerAccountEmailInUseError "Google"
      `shouldBe` "Ya existe una cuenta TDF con este correo. Inicia sesión con tu contraseña para conectar Google."
    providerAccountEmailInUseError "Apple"
      `shouldBe` "Ya existe una cuenta TDF con este correo. Inicia sesión con tu contraseña para conectar Apple."

  it "validates the identity token shape and nonce before verification" $ do
    validateAppleIdentityTokenInput " a.b.c " `shouldBe` Right "a.b.c"
    validateAppleIdentityTokenInput "   " `shouldSatisfy` isLeft
    validateAppleIdentityTokenInput "a.b" `shouldSatisfy` isLeft
    validateAppleIdentityTokenInput "a.b.c d" `shouldSatisfy` isLeft
    validateAppleIdentityTokenInput "a.b.\233" `shouldSatisfy` isLeft
    validateAppleNonceInput " nonce-1 " `shouldBe` Right "nonce-1"
    validateAppleNonceInput "" `shouldSatisfy` isLeft
    validateAppleNonceInput (T.replicate 257 "n") `shouldSatisfy` isLeft
    validateAppleNonceInput "a b" `shouldSatisfy` isLeft

  it "builds Apple display names without exposing a relay or contact email" $ do
    validateAppleFullName (Just (AppleFullName (Just "Ada") (Just "Lovelace"))) `shouldBe` Right (Just "Ada Lovelace")
    validateAppleFullName Nothing `shouldBe` Right Nothing
    validateAppleFullName (Just (AppleFullName (Just (T.replicate 101 "a")) Nothing)) `shouldSatisfy` isLeft
    appleDisplayName (AppleProfile "i" "s" (Just "a@example.com") (Just "Ada")) `shouldBe` "Ada"
    appleDisplayName (AppleProfile "i" "s" (Just "a@example.com") Nothing) `shouldBe` "Cuenta TDF"
    appleDisplayName (AppleProfile "i" "s" Nothing Nothing) `shouldBe` "Cuenta TDF"

  it "normalizes the token email and rejects unverified or malformed emails" $ do
    let identity email verified = AppleIdentity "sub-1" email verified True
    fmap apEmail (appleProfileFromIdentity Nothing (identity (Just " Relay@PrivateRelay.AppleID.com ") True))
      `shouldBe` Right (Just "relay@privaterelay.appleid.com")
    fmap apEmail (appleProfileFromIdentity Nothing (identity Nothing False)) `shouldBe` Right Nothing
    appleProfileFromIdentity Nothing (identity (Just "a@example.com") False) `shouldSatisfy` isLeft
    appleProfileFromIdentity Nothing (identity (Just "not-an-email") True) `shouldSatisfy` isLeft

-- Apple-issued sessions follow the same database-clock half-open validity
-- window as password/Google sessions; provider JWT timestamps are not app TTL.
appleSessionValiditySpec :: Spec
appleSessionValiditySpec = describe "Apple interactive session validity" $ do
  let token label expiry = ApiToken "synthetic-apple-session" (toSqlKey 1)
        label True (Just 0) expiry
      -- A token with no validity window at all, as minted before expiry
      -- enforcement or managed explicitly as a service credential.
      unwindowed label = ApiToken "synthetic-apple-session" (toSqlKey 1)
        label True Nothing Nothing
  it "recognizes canonical and normalized Apple login labels as interactive" $ do
    isInteractiveSessionLabel (Just "apple-login:apple:subject") `shouldBe` True
    isInteractiveSessionLabel (Just "  APPLE-LOGIN:apple:subject  ") `shouldBe` True
  it "rejects legacy Apple sessions without a server-side expiry" $ do
    apiTokenWithinValidity 100 (unwindowed (Just "apple-login:apple:subject"))
      `shouldBe` False
    apiTokenWithinValidity 100 (token (Just "apple-login:apple:subject") Nothing)
      `shouldBe` False
  it "accepts a live Apple session and rejects equality and later expiry boundaries" $ do
    let live = token (Just "apple-login:apple:subject") (Just 100)
    apiTokenWithinValidity 99 live `shouldBe` True
    apiTokenWithinValidity 100 live `shouldBe` False
    apiTokenWithinValidity 101 live `shouldBe` False
  it "retains explicitly managed unbounded service tokens" $ do
    apiTokenWithinValidity 100 (unwindowed (Just "service:synthetic")) `shouldBe` True
  it "rejects a service token whose validity window is incomplete" $ do
    apiTokenWithinValidity 100 (token (Just "service:synthetic") Nothing) `shouldBe` False
