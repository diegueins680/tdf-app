{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

module TDF.ServerAdminSpec (spec) where

import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.Logger (runStdoutLoggingT)
import Control.Monad.Reader (ReaderT, runReaderT)
import Data.Aeson (Value, eitherDecode, encode)
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Int (Int64)
import qualified Data.Text as T
import Data.Time (Day, UTCTime (..), fromGregorian, secondsToDiffTime)
import Database.Persist (Entity (..), get, insert, selectList)
import Database.Persist.Sql (ConnectionPool, SqlPersistT, fromSqlKey, rawExecute, runSqlPool, toSqlKey)
import Database.Persist.Sqlite (createSqlitePool)
import Servant
    ( Header
    , Headers
    , NoContent (..)
    , ServerError (errBody, errHTTPCode)
    , (:<|>) (..)
    )
import System.IO (hClose)
import System.IO.Temp (withSystemTempFile)
import Test.Hspec

import TDF.API.Admin
    ( AdminEmailBroadcastRequest (..)
    , AdminEmailBroadcastResponse
    , BrainEntryCreate (..)
    , BrainEntryUpdate (..)
    , AdminWhatsAppResendRequest (..)
    , AdminWhatsAppSendRequest (..)
    , AdminWhatsAppSendResponse
    , ConnectOnboardingLinkRequest (..)
    , ConnectOnboardingLinkResponse
    , EmailTestRequest (..)
    , ArtistEnrichmentOverviewDTO
    , SocialDeliveryDesignation (..)
    , DomoQuoteCancelRequest (..)
    , SocialUnholdRequest (..)
    , UserCommunicationHistoryDTO
    )
import qualified TDF.API.RecordsIngestion as RI
import TDF.Server.RecordsIngestion (recordsIngestionServer)
import TDF.API.Types
    ( DropdownOptionCreate
    , DropdownOptionDTO
    , DropdownOptionUpdate (..)
    , UserAccountCreate (..)
    , UserAccountDTO
    , UserAccountUpdate (..)
    )
import TDF.Auth (AuthedUser (..), modulesForRoles, secretTokenMatches)
import TDF.Config (defaultLocale, defaultTimezone, loadConfig, seedTriggerToken, stripeSecretKey)
import TDF.DB (Env (..))
import TDF.DTO
    ( ArtistProfileDTO
    , ArtistProfileUpsert (..)
    , ArtistPromoDayReportDTO (..)
    , ArtistPromoSlotDTO (..)
    , ArtistPromoSlotUpsert (..)
    , ArtistReleaseDTO
    , ArtistReleaseUpsert (..)
    , LogEntryDTO
    )
import TDF.Models (ArtistProfile (..), ArtistPromoSlot (..), Party (..), RoleEnum (..), UserCredential (..))
import qualified TDF.ModelsExtra as ME
import TDF.ServerAdmin (
    adminServer,
    buildAdminUsernameCandidate,
    dedupeAdminEmailRecipients,
    normalizeAdminEmailAddress,
    normalizeAdminEmailBodyLines,
    resolveAdminEmailTestBody,
    validateAdminEmailBodyLines,
    normalizeAdminUsername,
    SocialUnholdLookup (..),
    validateSocialUnholdLookup,
    validateSocialUnholdNote,
    validateAdminWhatsAppSendMode,
    validateAdminWhatsAppMessageBody,
    resolveAdminWhatsAppSendPhone,
    resolveAdminWhatsAppResendPhone,
    validateAdminEmailSubject,
    validateOptionalAdminEmailName,
    validateAdminEmailCtaUrl,
    validateAdminEmailBroadcastLimit,
    validateAdminLogsLimit,
    validateUserCommunicationHistoryLimit,
    validateOptionalAdminUsername,
    validateAdminPassword,
    validateDropdownOptionCategory,
    validateDropdownOptionValue,
    validateDropdownOptionLabel,
    validateBrainEntryId,
    validateBrainEntryBody,
    validateBrainEntryCategory,
    normalizeBrainEntryTags,
  )

spec :: Spec
spec = describe "TDF.ServerAdmin email broadcast helpers" $ do
    describe "normalizeAdminEmailAddress" $ do
        it "trims and lowercases valid email addresses" $ do
            normalizeAdminEmailAddress " ADA@example.com " `shouldBe` Just "ada@example.com"

        it "rejects blank or malformed email addresses" $ do
            normalizeAdminEmailAddress "   " `shouldBe` Nothing
            normalizeAdminEmailAddress "ada.example.com" `shouldBe` Nothing
            normalizeAdminEmailAddress "ada@example" `shouldBe` Nothing
            normalizeAdminEmailAddress "ada@ example.com" `shouldBe` Nothing
            normalizeAdminEmailAddress ".ada@example.com" `shouldBe` Nothing
            normalizeAdminEmailAddress "ada.@example.com" `shouldBe` Nothing
            normalizeAdminEmailAddress "ada..ops@example.com" `shouldBe` Nothing
            normalizeAdminEmailAddress "ada()@example.com" `shouldBe` Nothing
            normalizeAdminEmailAddress "ada@example..com" `shouldBe` Nothing
            normalizeAdminEmailAddress "ada@-example.com" `shouldBe` Nothing
            normalizeAdminEmailAddress "ada@example-.com" `shouldBe` Nothing

        it "rejects oversized admin email parts before SMTP or user-account fallbacks use them" $ do
            normalizeAdminEmailAddress (T.replicate 65 "a" <> "@example.com")
                `shouldBe` Nothing
            normalizeAdminEmailAddress ("ada@" <> T.replicate 64 "b" <> ".com")
                `shouldBe` Nothing
            normalizeAdminEmailAddress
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

    describe "normalizeAdminEmailBodyLines" $ do
        it "trims lines and drops blanks" $
            normalizeAdminEmailBodyLines ["  Hola  ", "", "   ", " Link: https://example.com  "]
                `shouldBe` ["Hola", "Link: https://example.com"]

    describe "validateAdminEmailBodyLines" $ do
        it "returns normalized non-empty body lines for broadcast rendering" $
            validateAdminEmailBodyLines ["  Hola  ", "", " Linea 2  "]
                `shouldBe` Right ["Hola", "Linea 2"]

        it "rejects empty or control-character broadcast body lines before SMTP work" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid admin email body lines, got " <> show value)
            assertInvalid
                "At least one non-empty body line is required"
                (validateAdminEmailBodyLines ["   ", ""])
            assertInvalid
                "at most 50 non-empty lines"
                (validateAdminEmailBodyLines (replicate 51 "Linea"))
            assertInvalid
                "1000 characters or fewer"
                (validateAdminEmailBodyLines [T.replicate 1001 "A"])
            assertInvalid
                "Body lines must not contain control characters"
                (validateAdminEmailBodyLines ["Hola\nBcc: ops@example.com"])
            assertInvalid
                "Body lines must not contain hidden format characters"
                (validateAdminEmailBodyLines ["Hola\x202EHidden"])

    describe "resolveAdminEmailTestBody" $ do
        it "uses a stable default for omitted test bodies and trims explicit bodies" $ do
            resolveAdminEmailTestBody Nothing
                `shouldBe` Right ["Correo de prueba desde TDF HQ."]
            resolveAdminEmailTestBody (Just "  Prueba desde HQ  ")
                `shouldBe` Right ["Prueba desde HQ"]

        it "rejects blank or multiline test bodies before SMTP work" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid email-test body, got " <> show value)
            assertInvalid
                "At least one non-empty body line is required"
                (resolveAdminEmailTestBody (Just "   "))
            assertInvalid
                "Body lines must not contain control characters"
                (resolveAdminEmailTestBody (Just "Hola\nBcc: ops@example.com"))

    describe "validateAdminEmailSubject" $ do
        it "trims valid single-line subjects before they are used as email headers" $
            validateAdminEmailSubject "  Clase abierta TDF  "
                `shouldBe` Right "Clase abierta TDF"

        it "rejects blank or multiline subjects instead of passing ambiguous headers to SMTP" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid admin email subject, got " <> show value)
            assertInvalid "Subject must not be empty" (validateAdminEmailSubject "   ")
            assertInvalid
                "Subject must be 160 characters or fewer"
                (validateAdminEmailSubject (T.replicate 161 "A"))
            assertInvalid
                "Subject must be a single line"
                (validateAdminEmailSubject "Launch\nBcc: ops@example.com")
            assertInvalid
                "Subject must be a single line"
                (validateAdminEmailSubject "Launch\r\nBcc: ops@example.com")
            assertInvalid
                "Subject must be a single line"
                (validateAdminEmailSubject "\nLaunch")
            assertInvalid
                "Subject must not contain control characters"
                (validateAdminEmailSubject "\tLaunch")
            assertInvalid
                "Subject must not contain control characters"
                (validateAdminEmailSubject "Launch\NULHidden")
            assertInvalid
                "Subject must not contain hidden format characters"
                (validateAdminEmailSubject "Launch\x202EHidden")

    describe "validateOptionalAdminEmailName" $ do
        it "trims optional display names and treats blanks as omitted" $ do
            validateOptionalAdminEmailName Nothing `shouldBe` Right ""
            validateOptionalAdminEmailName (Just "   ") `shouldBe` Right ""
            validateOptionalAdminEmailName (Just "  Ada Lovelace  ")
                `shouldBe` Right "Ada Lovelace"

        it "rejects unsafe display names before they are used in email headers" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid admin email name, got " <> show value)
            assertInvalid
                "Name must be a single line"
                (validateOptionalAdminEmailName (Just "Ada\nBcc: ops@example.com"))
            assertInvalid
                "Name must not contain control or hidden format characters"
                (validateOptionalAdminEmailName (Just "Ada\NULHidden"))
            assertInvalid
                "Name must not contain control or hidden format characters"
                (validateOptionalAdminEmailName (Just "Ada\x202EHidden"))
            assertInvalid
                "Name must be 120 characters or fewer"
                (validateOptionalAdminEmailName (Just (T.replicate 121 "A")))

    describe "validateAdminEmailCtaUrl" $ do
        it "trims valid public https CTA URLs and treats blanks as omitted" $ do
            validateAdminEmailCtaUrl Nothing `shouldBe` Right Nothing
            validateAdminEmailCtaUrl (Just "   ") `shouldBe` Right Nothing
            validateAdminEmailCtaUrl (Just " https://example.com/course?utm=admin ")
                `shouldBe` Right (Just "https://example.com/course?utm=admin")

        it "rejects insecure or ambiguous CTA URLs before email rendering" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid admin CTA URL, got " <> show value)
                hiddenFormatUrl = "https://example.com/course" <> T.singleton '\x202E'
            assertInvalid "absolute https URL" (validateAdminEmailCtaUrl (Just "javascript:alert(1)"))
            assertInvalid "absolute https URL" (validateAdminEmailCtaUrl (Just "http://example.com/course"))
            assertInvalid "include a host" (validateAdminEmailCtaUrl (Just "https:///course"))
            assertInvalid "whitespace" (validateAdminEmailCtaUrl (Just "https://example.com/a path"))
            assertInvalid "control characters" (validateAdminEmailCtaUrl (Just "https://example.com/\nBcc"))
            assertInvalid "control characters" (validateAdminEmailCtaUrl (Just "\nhttps://example.com/course"))
            assertInvalid
                "hidden formatting characters"
                (validateAdminEmailCtaUrl (Just hiddenFormatUrl))
            assertInvalid "user info" (validateAdminEmailCtaUrl (Just "https://user@example.com/course"))
            assertInvalid "absolute public https" (validateAdminEmailCtaUrl (Just "https://example..com/course"))
            assertInvalid "absolute public https" (validateAdminEmailCtaUrl (Just "https://localhost/course"))
            assertInvalid "absolute public https" (validateAdminEmailCtaUrl (Just "https://example.com:70000/course"))

    describe "normalizeAdminUsername" $ do
        it "canonicalizes explicit usernames when they are already in the supported login shape" $ do
            normalizeAdminUsername " Ada.Example " `shouldBe` Just "ada.example"

        it "rejects usernames that would need lossy rewriting, have no identifier characters, or exceed the storage limit" $ do
            normalizeAdminUsername "   " `shouldBe` Nothing
            normalizeAdminUsername "._-" `shouldBe` Nothing
            normalizeAdminUsername "!!!" `shouldBe` Nothing
            normalizeAdminUsername " Team Lead! " `shouldBe` Nothing
            normalizeAdminUsername (T.replicate 61 "a") `shouldBe` Nothing

    describe "buildAdminUsernameCandidate" $ do
        it "preserves collision suffixes within the 60-character username budget" $ do
            let candidate = buildAdminUsernameCandidate (T.replicate 60 "a") 12
            T.length candidate `shouldBe` 60
            candidate `shouldBe` (T.replicate 57 "a" <> "-12")

    describe "validateOptionalAdminUsername" $ do
        it "keeps omitted usernames unset and normalizes explicit values" $ do
            validateOptionalAdminUsername Nothing `shouldBe` Right Nothing
            validateOptionalAdminUsername (Just " Ada.Example ")
                `shouldBe` Right (Just "ada.example")

        it "rejects blank, unsupported, or too-long usernames instead of mutating them implicitly" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid admin username to be rejected, got " <> show value)
            assertInvalid
                "Username must contain at least one letter, number, dot, dash, or underscore"
                (validateOptionalAdminUsername (Just "   "))
            assertInvalid
                "Username must include at least one letter or number"
                (validateOptionalAdminUsername (Just "._-"))
            assertInvalid
                "Username may only contain letters, numbers, dots, dashes, or underscores"
                (validateOptionalAdminUsername (Just " Team Lead! "))
            assertInvalid
                "Username may only contain letters, numbers, dots, dashes, or underscores"
                (validateOptionalAdminUsername (Just "!!!"))
            assertInvalid
                "Username must be 60 characters or fewer"
                (validateOptionalAdminUsername (Just (T.replicate 61 "a")))

    describe "validateAdminPassword" $ do
        it "trims valid explicit admin passwords before hashing or emailing them" $
            validateAdminPassword "  TempPass123!  " `shouldBe` Right "TempPass123!"

        it "rejects blank, short, control-character, or hidden-format admin passwords" $ do
            let assertInvalid expectedMessage rawPassword =
                    case validateAdminPassword rawPassword of
                        Left err -> do
                            errHTTPCode err `shouldBe` 400
                            BL8.unpack (errBody err) `shouldContain` expectedMessage
                        Right value ->
                            expectationFailure ("Expected invalid admin password to be rejected, got " <> show value)
            assertInvalid "Password must not be empty" "   "
            assertInvalid "Password must be at least 8 characters" "short"
            assertInvalid "Password must be 72 bytes or fewer" (T.replicate 73 "a")
            assertInvalid "Password must not contain control characters" "Long\nPass123"
            assertInvalid "Password must not contain control characters" "\nTempPass123!"
            assertInvalid "Password must not contain control characters" "TempPass123!\t"
            assertInvalid
                "Password must not contain hidden formatting characters"
                ("TempPass" <> T.singleton '\x202E' <> "123!")

    describe "dropdown option validation" $ do
        it "normalizes valid dropdown categories, values, and labels before persistence" $ do
            validateDropdownOptionCategory "  Asset-Category  "
                `shouldBe` Right "asset-category"
            validateDropdownOptionCategory "band_role"
                `shouldBe` Right "band_role"
            validateDropdownOptionValue "  open  " `shouldBe` Right "open"
            validateDropdownOptionLabel (Just "  Open for booking  ")
                `shouldBe` Right (Just "Open for booking")
            validateDropdownOptionLabel (Just "   ") `shouldBe` Right Nothing

        it
            ( "rejects control-character dropdown option writes instead of storing "
                <> "ambiguous admin metadata"
            )
            $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure
                            ("Expected invalid dropdown option field, got " <> show value)
            assertInvalid "Dropdown category is required" (validateDropdownOptionCategory "   ")
            assertInvalid
                "Dropdown category must use only ASCII letters, numbers, hyphens, or underscores"
                (validateDropdownOptionCategory "asset category")
            assertInvalid
                "Dropdown category must start and end with an ASCII letter or number"
                (validateDropdownOptionCategory "-asset-category")
            assertInvalid
                "Dropdown category must be 64 characters or fewer"
                (validateDropdownOptionCategory (T.replicate 65 "a"))
            assertInvalid
                "Value must be 160 characters or fewer"
                (validateDropdownOptionValue (T.replicate 161 "a"))
            assertInvalid
                "Label must be 160 characters or fewer"
                (validateDropdownOptionLabel (Just (T.replicate 161 "a")))
            assertInvalid
                "Dropdown category must not contain control characters"
                (validateDropdownOptionCategory "asset\ncategory")
            assertInvalid
                "Dropdown category must not contain hidden format characters"
                (validateDropdownOptionCategory ("asset" <> "\x200B" <> "category"))
            assertInvalid "Value is required" (validateDropdownOptionValue "   ")
            assertInvalid
                "Value must not contain control characters"
                (validateDropdownOptionValue "open\nnow")
            assertInvalid
                "Label must not contain control characters"
                (validateDropdownOptionLabel (Just "Open\nnow"))
            assertInvalid
                "Value must not contain hidden format characters"
                (validateDropdownOptionValue ("open" <> "\x200B" <> "now"))
            assertInvalid
                "Label must not contain hidden format characters"
                (validateDropdownOptionLabel (Just ("Open" <> "\x202E" <> "now")))

    describe "dedupeAdminEmailRecipients" $ do
        it "keeps the first valid recipient for duplicate emails and drops malformed addresses" $
            dedupeAdminEmailRecipients
                [ ("Ada", " ADA@example.com ")
                , ("Broken", "not-an-email")
                , ("Broken local", ".ada@example.com")
                , ("Broken domain", "ada@example..com")
                , ("Ignored duplicate", "ada@example.com")
                , ("Linus", "linus@example.com")
                , ("Missing dot", "linus@example")
                , ("Blank", "   ")
                ]
                `shouldBe`
                [ ("Ada", "ada@example.com")
                , ("Linus", "linus@example.com")
                ]

    describe "EmailTestRequest FromJSON" $ do
        it "accepts public wire keys instead of leaking internal record prefixes into the API contract" $
            case eitherDecode
                "{\"email\":\"ada@example.com\",\"name\":\"Ada\",\"subject\":\"Hola\",\"body\":\"Prueba\",\"ctaUrl\":\"https://example.com\"}" of
                Left err ->
                    expectationFailure ("Expected canonical email-test payload to decode, got: " <> err)
                Right payload -> do
                    etrEmail payload `shouldBe` "ada@example.com"
                    etrName payload `shouldBe` Just "Ada"
                    etrSubject payload `shouldBe` Just "Hola"
                    etrBody payload `shouldBe` Just "Prueba"
                    etrCtaUrl payload `shouldBe` Just "https://example.com"

        it "rejects prefixed or unexpected keys so malformed email-test bodies fail explicitly" $ do
            decodeEmailTest "{\"etrEmail\":\"ada@example.com\"}" `shouldSatisfy` isLeft
            decodeEmailTest "{\"email\":\"ada@example.com\",\"unexpected\":true}" `shouldSatisfy` isLeft

        it "rejects explicit null fallback fields so email-test defaults require omission" $ do
            decodeEmailTest "{\"email\":\"ada@example.com\",\"subject\":null}" `shouldSatisfy` isLeft
            decodeEmailTest "{\"email\":\"ada@example.com\",\"body\":null}" `shouldSatisfy` isLeft
            decodeEmailTest "{\"email\":\"ada@example.com\",\"name\":null}" `shouldSatisfy` isLeft
            decodeEmailTest "{\"email\":\"ada@example.com\",\"ctaUrl\":null}" `shouldSatisfy` isLeft

    describe "SocialUnholdRequest FromJSON" $ do
        it "accepts canonical admin wire keys for social unhold lookups" $
            case eitherDecode
                ( "{\"channel\":\" WhatsApp \","
                    <> "\"senderId\":\"  wa:+593999000111  \","
                    <> "\"note\":\"retry latest reply\"}"
                ) of
                Left err ->
                    expectationFailure ("Expected canonical social unhold payload to decode, got: " <> err)
                Right payload -> do
                    surChannel payload `shouldBe` "whatsapp"
                    surExternalId payload `shouldBe` Nothing
                    surSenderId payload `shouldBe` Just "wa:+593999000111"
                    surNote payload `shouldBe` Just "retry latest reply"

        it "rejects prefixed or unexpected keys instead of silently accepting malformed admin payloads" $ do
            decodeSocialUnhold "{\"surChannel\":\"whatsapp\",\"surSenderId\":\"wa:+593999000111\"}" `shouldSatisfy` isLeft
            decodeSocialUnhold "{\"channel\":\"whatsapp\",\"senderId\":\"wa:+593999000111\",\"unexpected\":true}" `shouldSatisfy` isLeft

        it "rejects malformed channels before the handler chooses a social backend" $ do
            decodeSocialUnhold
                "{\"channel\":\"   \",\"senderId\":\"wa:+593999000111\"}"
                `shouldSatisfy` isLeft
            decodeSocialUnhold
                "{\"channel\":\"telegram\",\"senderId\":\"wa:+593999000111\"}"
                `shouldSatisfy` isLeft
            decodeSocialUnhold
                "{\"channel\":\"whatsapp\\n\",\"senderId\":\"wa:+593999000111\"}"
                `shouldSatisfy` isLeft
            decodeSocialUnhold
                "{\"channel\":\"whats\\u202eapp\",\"senderId\":\"wa:+593999000111\"}"
                `shouldSatisfy` isLeft

        it "rejects missing or ambiguous lookup keys before the unhold handler chooses a fallback path" $ do
            decodeSocialUnhold "{\"channel\":\"whatsapp\"}" `shouldSatisfy` isLeft
            decodeSocialUnhold "{\"channel\":\"whatsapp\",\"externalId\":\"   \",\"senderId\":\"\"}" `shouldSatisfy` isLeft
            decodeSocialUnhold "{\"channel\":\"whatsapp\",\"externalId\":\"wa-incoming-1\",\"senderId\":\"wa:+593999000111\"}" `shouldSatisfy` isLeft

        it "rejects explicit null fallback fields so lookup mode requires omission" $ do
            decodeSocialUnhold
                "{\"channel\":\"whatsapp\",\"externalId\":null,\"senderId\":\"wa:+593999000111\"}"
                `shouldSatisfy` isLeft
            decodeSocialUnhold
                "{\"channel\":\"whatsapp\",\"externalId\":\"wa-incoming-1\",\"senderId\":null}"
                `shouldSatisfy` isLeft
            decodeSocialUnhold
                "{\"channel\":\"whatsapp\",\"senderId\":\"wa:+593999000111\",\"note\":null}"
                `shouldSatisfy` isLeft

    describe "AdminWhatsAppSendRequest FromJSON" $ do
        it "accepts canonical admin wire keys for WhatsApp sends" $
            case eitherDecode
                "{\"message\":\"Hola\",\"mode\":\"reply\",\"replyToMessageId\":42}" of
                Left err ->
                    expectationFailure ("Expected canonical WhatsApp send payload to decode, got: " <> err)
                Right payload -> do
                    awsrMessage payload `shouldBe` "Hola"
                    awsrMode payload `shouldBe` "reply"
                    awsrReplyToMessageId payload `shouldBe` Just 42

        it "rejects prefixed or unexpected keys so malformed WhatsApp send bodies fail explicitly" $ do
            decodeWhatsAppSend
                "{\"awsrMessage\":\"Hola\",\"awsrMode\":\"reply\",\"awsrReplyToMessageId\":42}"
                `shouldSatisfy` isLeft
            decodeWhatsAppSend
                "{\"message\":\"Hola\",\"mode\":\"notify\",\"unexpected\":true}"
                `shouldSatisfy` isLeft
            case decodeWhatsAppSend
                "{\"message\":\"Hola\",\"mode\":\"notify\",\"replyToMessageId\":null}" of
                Left err ->
                    err `shouldContain` "replyToMessageId must be omitted instead of null"
                Right payload ->
                    expectationFailure
                        ("Expected explicit null reply target to be rejected, got: " <> show payload)

    describe "AdminWhatsAppResendRequest FromJSON" $ do
        it "accepts canonical admin wire keys for WhatsApp resends" $
            case eitherDecode "{\"message\":\"  Reintentando  \"}" of
                Left err ->
                    expectationFailure ("Expected canonical WhatsApp resend payload to decode, got: " <> err)
                Right payload ->
                    awrrMessage payload `shouldBe` Just "Reintentando"

        it "rejects blank, prefixed, or unexpected keys so malformed WhatsApp resend bodies fail explicitly" $ do
            decodeWhatsAppResend "{\"message\":\"   \"}" `shouldSatisfy` isLeft
            case decodeWhatsAppResend "{\"message\":null}" of
                Left err ->
                    err `shouldContain` "message must be omitted instead of null"
                Right payload ->
                    expectationFailure
                        ("Expected explicit null resend message to be rejected, got: " <> show payload)
            decodeWhatsAppResend "{\"awrrMessage\":\"Hola\"}" `shouldSatisfy` isLeft
            decodeWhatsAppResend "{\"message\":\"Hola\",\"unexpected\":true}" `shouldSatisfy` isLeft

    describe "UserAccount payload FromJSON" $ do
        it "accepts canonical admin wire keys for user create and update payloads" $ do
            case decodeUserAccountCreate
                "{\"uacPartyId\":42,\"uacUsername\":\"ada.example\",\"uacPassword\":\"TempPass123!\",\"uacActive\":true}" of
                Left err ->
                    expectationFailure ("Expected canonical user create payload to decode, got: " <> err)
                Right payload -> do
                    uacPartyId payload `shouldBe` 42
                    uacUsername payload `shouldBe` Just "ada.example"
                    uacPassword payload `shouldBe` Just "TempPass123!"
                    uacActive payload `shouldBe` Just True

            case decodeUserAccountUpdate
                "{\"uauUsername\":\"ada.ops\",\"uauPassword\":\"NextPass123!\",\"uauActive\":false}" of
                Left err ->
                    expectationFailure ("Expected canonical user update payload to decode, got: " <> err)
                Right payload -> do
                    uauUsername payload `shouldBe` Just "ada.ops"
                    uauPassword payload `shouldBe` Just "NextPass123!"
                    uauActive payload `shouldBe` Just False

        it "rejects mixed-prefix or unexpected keys so admin user writes fail explicitly" $ do
            decodeUserAccountCreate
                "{\"uacPartyId\":42,\"uacUsername\":\"ada.example\",\"roles\":[\"Admin\"]}"
                `shouldSatisfy` isLeft
            decodeUserAccountCreate
                "{\"uacPartyId\":42,\"uacUsername\":\"ada.example\",\"unexpected\":true}"
                `shouldSatisfy` isLeft
            decodeUserAccountUpdate
                "{\"uauUsername\":\"ada.ops\",\"active\":false}"
                `shouldSatisfy` isLeft
            decodeUserAccountUpdate
                "{\"uauUsername\":\"ada.ops\",\"unexpected\":true}"
                `shouldSatisfy` isLeft

        it "rejects removed direct-role fields so assignments must use security revisions" $ do
            decodeUserAccountCreate
                "{\"uacPartyId\":42,\"uacRoles\":[\"Admin\"]}"
                `shouldSatisfy` isLeft
            decodeUserAccountUpdate
                "{\"uauRoles\":[\"ReadOnly\"]}"
                `shouldSatisfy` isLeft
            decodeUserAccountUpdate
                "{\"uauRoles\":null}"
                `shouldSatisfy` isLeft

        it "rejects explicit null user fields so admin defaults and no-op patches stay intentional" $ do
            let expectRejected expectedMessage result =
                    case result of
                        Left err -> err `shouldContain` expectedMessage
                        Right payload ->
                            expectationFailure
                                ("Expected explicit null user payload to fail, got " <> show payload)
            expectRejected
                "uacActive must be omitted instead of null"
                (decodeUserAccountCreate "{\"uacPartyId\":42,\"uacActive\":null}")
            expectRejected
                "uacPassword must be omitted instead of null"
                (decodeUserAccountCreate "{\"uacPartyId\":42,\"uacPassword\":null}")
            expectRejected
                "uauActive must be omitted instead of null"
                (decodeUserAccountUpdate "{\"uauActive\":null}")
        it "rejects empty admin user updates instead of returning a successful no-op patch" $
            case decodeUserAccountUpdate "{}" of
                Left err ->
                    err `shouldContain` "UserAccountUpdate must include at least one field"
                Right payload ->
                    expectationFailure
                        ("Expected empty user update to fail, got " <> show payload)

    describe "ArtistReleaseUpsert FromJSON" $ do
        it "accepts canonical admin release write keys" $
            case decodeArtistReleaseUpsert
                "{\"aruArtistId\":42,\"aruTitle\":\"Live at TDF\",\"aruReleaseDate\":\"2026-05-01\",\"aruSpotifyUrl\":\"https://open.spotify.com/album/example\"}" of
                Left err ->
                    expectationFailure ("Expected canonical artist release payload to decode, got: " <> err)
                Right payload -> do
                    aruArtistId payload `shouldBe` 42
                    aruTitle payload `shouldBe` "Live at TDF"
                    aruDescription payload `shouldBe` Nothing
                    aruSpotifyUrl payload `shouldBe` Just "https://open.spotify.com/album/example"

        it "rejects unexpected release keys instead of silently dropping admin intent" $ do
            decodeArtistReleaseUpsert
                "{\"aruArtistId\":42,\"aruTitle\":\"Live at TDF\",\"artistId\":7}"
                `shouldSatisfy` isLeft
            decodeArtistReleaseUpsert
                "{\"aruArtistId\":42,\"aruTitle\":\"Live at TDF\",\"unexpected\":true}"
                `shouldSatisfy` isLeft

    describe "BrainEntry payload FromJSON" $ do
        it "accepts canonical brain entry create and update keys while preserving explicit null clears" $ do
            case decodeBrainEntryCreate
                "{\"becTitle\":\"Runbook\",\"becBody\":\"Keep this handy\",\"becCategory\":\"ops\",\"becTags\":[\"docs\",\"incident\"],\"becActive\":true}" of
                Left err ->
                    expectationFailure ("Expected canonical brain entry create payload to decode, got: " <> err)
                Right payload -> do
                    becTitle payload `shouldBe` "Runbook"
                    becBody payload `shouldBe` "Keep this handy"
                    becCategory payload `shouldBe` Just "ops"
                    becTags payload `shouldBe` Just ["docs", "incident"]
                    becActive payload `shouldBe` Just True

            case decodeBrainEntryUpdate
                "{\"beuTitle\":\"Updated runbook\",\"beuCategory\":null,\"beuTags\":[\"ops\"],\"beuActive\":false}" of
                Left err ->
                    expectationFailure ("Expected canonical brain entry update payload to decode, got: " <> err)
                Right payload -> do
                    beuTitle payload `shouldBe` Just "Updated runbook"
                    beuCategory payload `shouldBe` Just Nothing
                    beuTags payload `shouldBe` Just ["ops"]
                    beuActive payload `shouldBe` Just False

        it "rejects unexpected brain entry keys so admin writes fail before turning into silent partial updates" $ do
            decodeBrainEntryUpdate "{}" `shouldSatisfy` isLeft
            decodeBrainEntryCreate
                "{\"becTitle\":\"Runbook\",\"becBody\":\"Keep this handy\",\"unexpected\":true}"
                `shouldSatisfy` isLeft
            decodeBrainEntryUpdate
                "{\"beuTitle\":\"Updated runbook\",\"unexpected\":true}"
                `shouldSatisfy` isLeft

        it "rejects explicit null create defaults so omitted fields stay distinguishable from nulls" $ do
            decodeBrainEntryCreate
                "{\"becTitle\":\"Runbook\",\"becBody\":\"Keep this handy\",\"becActive\":null}"
                `shouldSatisfy` isLeft
            decodeBrainEntryCreate
                "{\"becTitle\":\"Runbook\",\"becBody\":\"Keep this handy\",\"becTags\":null}"
                `shouldSatisfy` isLeft
            decodeBrainEntryCreate
                "{\"becTitle\":\"Runbook\",\"becBody\":\"Keep this handy\",\"becCategory\":null}"
                `shouldSatisfy` isLeft

        it "rejects null brain entry update fields except the explicit category clear" $ do
            decodeBrainEntryUpdate "{\"beuCategory\":null}" `shouldSatisfy` isRight
            decodeBrainEntryUpdate "{\"beuTitle\":null}" `shouldSatisfy` isLeft
            decodeBrainEntryUpdate "{\"beuBody\":null}" `shouldSatisfy` isLeft
            decodeBrainEntryUpdate "{\"beuTags\":null}" `shouldSatisfy` isLeft
            decodeBrainEntryUpdate "{\"beuActive\":null}" `shouldSatisfy` isLeft

    describe "validateBrainEntryId" $
        it "rejects non-positive Studio Brain ids before update lookup can report a missing row" $ do
            validateBrainEntryId 1 `shouldBe` Right 1

            let assertInvalid rawId =
                    case validateBrainEntryId rawId of
                        Left err -> do
                            errHTTPCode err `shouldBe` 400
                            BL8.unpack (errBody err)
                                `shouldContain` "entryId must be a positive integer"
                        Right value ->
                            expectationFailure
                                ("Expected invalid brain entry id, got " <> show value)
            assertInvalid 0
            assertInvalid (-7)

    describe "normalizeBrainEntryTags" $ do
        it "trims, drops blanks, and deduplicates tags before brain entry persistence" $ do
            normalizeBrainEntryTags Nothing `shouldBe` Right Nothing
            normalizeBrainEntryTags (Just ["  ops  ", "docs", "ops", "   "])
                `shouldBe` Right (Just ["ops", "docs"])
            normalizeBrainEntryTags (Just ["   ", "\t"])
                `shouldBe` Right Nothing

        it "rejects malformed brain entry tags before they reach the RAG index" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid brain entry tags, got " <> show value)
            assertInvalid
                "at most 20 values"
                (normalizeBrainEntryTags
                    (Just (map (("tag" <>) . T.pack . show) ([1 .. 21] :: [Int]))))
            assertInvalid
                "40 characters or fewer"
                (normalizeBrainEntryTags (Just [T.replicate 41 "x"]))
            assertInvalid
                "must not contain control characters"
                (normalizeBrainEntryTags (Just ["ops\ninternal"]))
            assertInvalid
                "must not contain hidden format characters"
                (normalizeBrainEntryTags (Just ["ops" <> T.singleton '\x202E' <> "internal"]))

    describe "validateBrainEntryBody" $ do
        it "trims Studio Brain bodies while preserving supported multiline text" $
            validateBrainEntryBody "  Paso 1\n\tRevisar logs\r\nPaso 2  "
                `shouldBe` Right "Paso 1\n\tRevisar logs\r\nPaso 2"

        it "rejects malformed Studio Brain bodies before RAG indexing" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid brain entry body, got " <> show value)
            assertInvalid
                "body is required"
                (validateBrainEntryBody "   ")
            assertInvalid
                "20000 characters or fewer"
                (validateBrainEntryBody (T.replicate 20001 "x"))
            assertInvalid
                "unsupported control or hidden format characters"
                (validateBrainEntryBody ("Paso 1" <> T.singleton '\NUL' <> "Paso 2"))
            assertInvalid
                "unsupported control or hidden format characters"
                (validateBrainEntryBody ("Paso 1" <> T.singleton '\x202E' <> "Paso 2"))

    describe "validateBrainEntryCategory" $ do
        it "normalizes optional Studio Brain categories and preserves explicit clears" $ do
            validateBrainEntryCategory Nothing `shouldBe` Right Nothing
            validateBrainEntryCategory (Just "  ops  ") `shouldBe` Right (Just "ops")
            validateBrainEntryCategory (Just "   ") `shouldBe` Right Nothing

        it "rejects malformed Studio Brain categories before storage and RAG indexing" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid brain entry category, got " <> show value)
            assertInvalid
                "80 characters or fewer"
                (validateBrainEntryCategory (Just (T.replicate 81 "x")))
            assertInvalid
                "must not contain control characters"
                (validateBrainEntryCategory (Just "ops\ninternal"))
            assertInvalid
                "must not contain hidden format characters"
                (validateBrainEntryCategory (Just ("ops" <> T.singleton '\x202E' <> "internal")))

    describe "validateAdminWhatsAppSendMode" $ do
        it "normalizes supported modes and preserves valid reply semantics" $ do
            validateAdminWhatsAppSendMode " reply " (Just 42) `shouldBe` Right "reply"
            validateAdminWhatsAppSendMode "NOTIFY" Nothing `shouldBe` Right "notify"

        it "rejects invalid or contradictory reply metadata instead of silently ignoring it" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid WhatsApp send mode error, got " <> show value)
            assertInvalid "reply|notify" (validateAdminWhatsAppSendMode "broadcast" Nothing)
            assertInvalid "replyToMessageId requerido" (validateAdminWhatsAppSendMode "reply" Nothing)
            assertInvalid "entero positivo" (validateAdminWhatsAppSendMode "reply" (Just 0))
            assertInvalid "solo se permite en mode=reply" (validateAdminWhatsAppSendMode "notify" (Just 99))
            assertInvalid
                "control o formato"
                (validateAdminWhatsAppSendMode "reply\n" (Just 42))
            assertInvalid
                "control o formato"
                (validateAdminWhatsAppSendMode ("re" <> T.singleton '\x202E' <> "ply") (Just 42))

    describe "validateAdminWhatsAppMessageBody" $ do
        it "trims admin WhatsApp text while preserving multiline formatting" $ do
            validateAdminWhatsAppMessageBody "  Hola\nseguimos\tpor aqui  "
                `shouldBe` Right "Hola\nseguimos\tpor aqui"
            validateAdminWhatsAppMessageBody (T.replicate 4096 "a")
                `shouldBe` Right (T.replicate 4096 "a")

        it "rejects blank, oversized, control, or hidden-format messages before WhatsApp dispatch" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid WhatsApp message body, got " <> show value)
            assertInvalid "Mensaje vac" (validateAdminWhatsAppMessageBody "   ")
            assertInvalid
                "max 4096 caracteres"
                (validateAdminWhatsAppMessageBody (T.replicate 4097 "a"))
            assertInvalid
                "caracteres de control o formato no soportados"
                (validateAdminWhatsAppMessageBody ("hola" <> T.singleton '\NUL'))
            assertInvalid
                "caracteres de control o formato no soportados"
                (validateAdminWhatsAppMessageBody ("hola" <> T.singleton '\x202E' <> "cod"))

    describe "resolveAdminWhatsAppSendPhone" $ do
        it "routes replies to the referenced message phone instead of the first party fallback" $ do
            let now = UTCTime (fromGregorian 2026 4 28) (secondsToDiffTime 0)
                replyTarget =
                    (seedWhatsAppAdminMessage now "wa-incoming-reply" "incoming")
                        { ME.whatsAppMessageSenderId = "+593999000222"
                        , ME.whatsAppMessagePhoneE164 = Just "+593999000222"
                        }
                replyTargetWithBadStoredPhone =
                    replyTarget { ME.whatsAppMessagePhoneE164 = Just "not-a-phone" }
                partyPhones = ["+593999000111", "+593999000222"]

            resolveAdminWhatsAppSendPhone "notify" ["+593999000111"] Nothing
                `shouldBe` Right "+593999000111"
            resolveAdminWhatsAppSendPhone "reply" partyPhones (Just replyTarget)
                `shouldBe` Right "+593999000222"
            resolveAdminWhatsAppSendPhone "reply" partyPhones (Just replyTargetWithBadStoredPhone)
                `shouldBe` Right "+593999000222"

        it "rejects notify sends when party phone fallbacks are ambiguous" $ do
            case resolveAdminWhatsAppSendPhone
                "notify"
                ["+593999000111", "+593999000222"]
                Nothing of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err)
                        `shouldContain` "WhatsApp posible"
                Right phone ->
                    expectationFailure
                        ("Expected ambiguous notify phone fallback to be rejected, got " <> show phone)

        it "rejects reply targets without a resolvable WhatsApp phone" $ do
            let now = UTCTime (fromGregorian 2026 4 28) (secondsToDiffTime 0)
                replyTarget =
                    (seedWhatsAppAdminMessage now "wa-incoming-no-phone" "incoming")
                        { ME.whatsAppMessageSenderId = "not-a-phone"
                        , ME.whatsAppMessagePhoneE164 = Nothing
                        }

            case resolveAdminWhatsAppSendPhone "reply" ["+593999000111"] (Just replyTarget) of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err)
                        `shouldContain` "mensaje de referencia"
                Right phone ->
                    expectationFailure ("Expected invalid reply phone to be rejected, got " <> show phone)

        it "rejects reply targets with conflicting stored and sender phones" $ do
            let now = UTCTime (fromGregorian 2026 4 28) (secondsToDiffTime 0)
                replyTarget =
                    (seedWhatsAppAdminMessage now "wa-incoming-conflicting-phone" "incoming")
                        { ME.whatsAppMessageSenderId = "+593999000222"
                        , ME.whatsAppMessagePhoneE164 = Just "+593999000333"
                        }

            case resolveAdminWhatsAppSendPhone "reply" ["+593999000222"] (Just replyTarget) of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err)
                        `shouldContain` "ambiguo"
                Right phone ->
                    expectationFailure ("Expected ambiguous reply phone to be rejected, got " <> show phone)

    describe "resolveAdminWhatsAppResendPhone" $ do
        it "validates stored resend phones before falling back to sender ids" $ do
            let now = UTCTime (fromGregorian 2026 4 28) (secondsToDiffTime 0)
                resendTarget =
                    (seedWhatsAppAdminMessage now "wa-outgoing-resend" "outgoing")
                        { ME.whatsAppMessagePhoneE164 = Just "not-a-phone"
                        , ME.whatsAppMessageSenderId = "593999000333"
                        }
            resolveAdminWhatsAppResendPhone resendTarget
                `shouldBe` Right "+593999000333"

        it "rejects resend targets without any resolvable WhatsApp phone" $ do
            let now = UTCTime (fromGregorian 2026 4 28) (secondsToDiffTime 0)
                resendTarget =
                    (seedWhatsAppAdminMessage now "wa-outgoing-resend-no-phone" "outgoing")
                        { ME.whatsAppMessagePhoneE164 = Just "not-a-phone"
                        , ME.whatsAppMessageSenderId = "also-not-a-phone"
                        }
            case resolveAdminWhatsAppResendPhone resendTarget of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err)
                        `shouldContain` "No se pudo determinar"
                Right phone ->
                    expectationFailure ("Expected invalid resend phone to be rejected, got " <> show phone)

        it "rejects resend targets with conflicting stored and sender phones" $ do
            let now = UTCTime (fromGregorian 2026 4 28) (secondsToDiffTime 0)
                resendTarget =
                    (seedWhatsAppAdminMessage now "wa-outgoing-resend-conflicting-phone" "outgoing")
                        { ME.whatsAppMessagePhoneE164 = Just "+593999000444"
                        , ME.whatsAppMessageSenderId = "+593999000555"
                        }
            case resolveAdminWhatsAppResendPhone resendTarget of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err)
                        `shouldContain` "ambiguo"
                Right phone ->
                    expectationFailure ("Expected ambiguous resend phone to be rejected, got " <> show phone)

    describe "validateUserCommunicationHistoryLimit" $ do
        it "defaults omitted limits and accepts explicit values inside the supported history window" $ do
            validateUserCommunicationHistoryLimit Nothing `shouldBe` Right 150
            validateUserCommunicationHistoryLimit (Just 1) `shouldBe` Right 1
            validateUserCommunicationHistoryLimit (Just 300) `shouldBe` Right 300

        it "rejects out-of-range limits instead of silently clamping admin history queries" $ do
            let assertInvalid result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` "limit must be between 1 and 300"
                    Right value ->
                        expectationFailure ("Expected invalid user communication history limit, got " <> show value)
            assertInvalid (validateUserCommunicationHistoryLimit (Just 0))
            assertInvalid (validateUserCommunicationHistoryLimit (Just 301))
            assertInvalid (validateUserCommunicationHistoryLimit (Just (-5)))

    describe "validateAdminLogsLimit" $ do
        it "defaults omitted limits and accepts explicit values inside the retained log window" $ do
            validateAdminLogsLimit Nothing `shouldBe` Right 100
            validateAdminLogsLimit (Just 1) `shouldBe` Right 1
            validateAdminLogsLimit (Just 1000) `shouldBe` Right 1000

        it "rejects out-of-range limits instead of silently returning a partial or empty log slice" $ do
            let assertInvalid result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` "limit must be between 1 and 1000"
                    Right value ->
                        expectationFailure ("Expected invalid admin logs limit, got " <> show value)
            assertInvalid (validateAdminLogsLimit (Just 0))
            assertInvalid (validateAdminLogsLimit (Just (-3)))
            assertInvalid (validateAdminLogsLimit (Just 1001))

    describe "validateAdminEmailBroadcastLimit" $ do
        it "keeps omitted limits unset and accepts explicit values inside the supported send window" $ do
            validateAdminEmailBroadcastLimit Nothing `shouldBe` Right Nothing
            validateAdminEmailBroadcastLimit (Just 1) `shouldBe` Right (Just 1)
            validateAdminEmailBroadcastLimit (Just 5000) `shouldBe` Right (Just 5000)

        it "rejects out-of-range limits instead of silently clamping broadcast batches" $ do
            let assertInvalid result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` "limit must be between 1 and 5000"
                    Right value ->
                        expectationFailure ("Expected invalid email broadcast limit, got " <> show value)
            assertInvalid (validateAdminEmailBroadcastLimit (Just 0))
            assertInvalid (validateAdminEmailBroadcastLimit (Just (-3)))
            assertInvalid (validateAdminEmailBroadcastLimit (Just 5001))

    describe "admin email broadcast route validation" $ do
        it "rejects multiline subjects before recipient lookup or SMTP work" $ do
            let _historyHandler :<|> _sendHandler :<|> _resendHandler :<|> broadcastHandler =
                    communicationsHandlersFor (mkUser [Admin])
                req =
                    AdminEmailBroadcastRequest
                        { aebrSubject = "Launch\nBcc: ops@example.com"
                        , aebrBodyLines = ["Line 1"]
                        , aebrDryRun = Just True
                        , aebrLimit = Nothing
                        , aebrIncludeInactive = Nothing
                        }

            result <- runAdminTest (broadcastHandler req)
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err) `shouldContain` "Subject must be a single line"
                Right value ->
                    expectationFailure
                        ("Expected multiline broadcast subject to be rejected, got " <> show value)

    describe "records ingestion route authorization" $ do
        it "rejects non-admin roles and malformed Admin grants before database or provider access" $ do
            let users = map (mkUser . pure) [StudioManager, Webmaster, Fan]
                    ++ [(mkUser [Admin]) { auModules = modulesForRoles [] }]
                checkUser user = do
                    let overview :<|> saveSource :<|> control :<|> run = recordsIngestionServer user
                        actions = [ overview
                            , saveSource (RI.SourceRequest "UCx9Jpaw_XDrMtIdzWYlU51g" False Nothing "" Nothing Nothing)
                            , control (RI.ControlRequest False 3600)
                            , run (RI.RunRequest 1 "authorization-test" False True)
                            ]
                    results <- mapM runAdminTest actions
                    mapM_ (\result -> case result of
                        Left err -> errHTTPCode err `shouldBe` 403
                        Right value -> expectationFailure ("Unauthorized ingestion access: " <> show value)) results
            mapM_ checkUser users

    describe "artist enrichment route authorization" $ do
        it "requires the literal Admin role for read-only research and audit data" $ do
            let assertRejected role = do
                    result <- runAdminTest (enrichmentOverviewHandlerFor (mkUser [role]) Nothing Nothing)
                    case result of
                        Left err -> do
                            errHTTPCode err `shouldBe` 403
                            BL8.unpack (errBody err) `shouldContain` "Admin role required"
                        Right value -> expectationFailure
                            ("Expected enrichment access to be rejected, got " <> show value)
            assertRejected StudioManager
            assertRejected Webmaster
            assertRejected Fan

    describe "admin seed route authorization" $ do
        it "requires literal Admin instead of broad Admin-module membership before seeding" $ do
            let malformedAdmin = (mkUser [Admin]) { auModules = modulesForRoles [] }
            let assertRejected role = do
                    result <- runAdminTest (seedHandlerFor (mkUser [role]) Nothing)
                    case result of
                        Left err -> do
                            errHTTPCode err `shouldBe` 403
                            BL8.unpack (errBody err) `shouldContain` "Admin role required"
                        Right NoContent ->
                            expectationFailure
                                ("Expected " <> show role <> " seed access to be rejected")

            assertRejected StudioManager
            assertRejected Webmaster
            result <- runAdminTest (seedHandlerFor malformedAdmin Nothing)
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 403
                    BL8.unpack (errBody err)
                        `shouldContain` "Missing required module access"
                Right NoContent ->
                    expectationFailure
                        "Expected malformed Admin seed access to be rejected"

        it "compares seed tokens by digest (F-10): equal only for identical secrets" $ do
            secretTokenMatches "correct-seed-token-123" "correct-seed-token-123" `shouldBe` True
            secretTokenMatches "correct-seed-token-124" "correct-seed-token-123" `shouldBe` False
            secretTokenMatches "correct-seed-token-12" "correct-seed-token-123" `shouldBe` False
            secretTokenMatches "" "correct-seed-token-123" `shouldBe` False
            secretTokenMatches "Correct-seed-token-123" "correct-seed-token-123" `shouldBe` False

        it "requires a configured seed token even for strict Admin seed requests" $ do
            cfg <- loadConfig
            let seedHandler = seedHandlerFor (mkUser [Admin])
                token = "correct-seed-token-123"
                envWithToken =
                    dummyEnv { envConfig = cfg { seedTriggerToken = Just token } }
                envWithoutToken =
                    dummyEnv { envConfig = cfg { seedTriggerToken = Nothing } }

            missingResult <- runAdminTestWith envWithToken (seedHandler Nothing)
            case missingResult of
                Left err -> do
                    errHTTPCode err `shouldBe` 401
                    BL8.unpack (errBody err)
                        `shouldContain` "Missing X-Seed-Token header"
                Right NoContent ->
                    expectationFailure "Expected missing seed token to be rejected"

            invalidResult <-
                runAdminTestWith envWithToken (seedHandler (Just "wrong-seed-token-123"))
            case invalidResult of
                Left err -> do
                    errHTTPCode err `shouldBe` 403
                    BL8.unpack (errBody err) `shouldContain` "Invalid seed token"
                Right NoContent ->
                    expectationFailure "Expected invalid seed token to be rejected"

            malformedResult <-
                runAdminTestWith envWithToken (seedHandler (Just (" " <> token <> " ")))
            case malformedResult of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err)
                        `shouldContain` "Malformed X-Seed-Token header"
                Right NoContent ->
                    expectationFailure "Expected malformed seed token to be rejected"

            disabledResult <- runAdminTestWith envWithoutToken (seedHandler (Just token))
            case disabledResult of
                Left err -> do
                    errHTTPCode err `shouldBe` 403
                    BL8.unpack (errBody err) `shouldContain` "Seeding endpoint disabled"
                Right NoContent ->
                    expectationFailure "Expected disabled seed route to be rejected"

    describe "admin lookup id validation" $ do
        it "rejects non-positive user ids before admin user lookups can degrade malformed input into 404s" $ do
            let _listUsers :<|> _createUser :<|> userById = usersHandlersFor (mkUser [Admin])
                getUserHandler :<|> _updateUserHandler = userById 0

            result <- runAdminTest getUserHandler
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err) `shouldContain` "userId must be a positive integer"
                Right value ->
                    expectationFailure ("Expected invalid admin user lookup id to be rejected, got " <> show value)

        it "rejects non-positive communications ids before admin WhatsApp handlers touch the database" $ do
            let historyHandler :<|> _sendHandler :<|> resendHandler :<|> _broadcastHandler =
                    communicationsHandlersFor (mkUser [Admin])

            historyResult <- runAdminTest (historyHandler (-7) Nothing)
            case historyResult of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err) `shouldContain` "userId must be a positive integer"
                Right value ->
                    expectationFailure
                        ("Expected invalid communication history user id to be rejected, got " <> show value)

            resendResult <- runAdminTest (resendHandler 0 (AdminWhatsAppResendRequest Nothing))
            case resendResult of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err) `shouldContain` "messageId must be a positive integer"
                Right value ->
                    expectationFailure
                        ("Expected invalid WhatsApp resend message id to be rejected, got " <> show value)

        it "rejects non-positive dropdown option ids before update lookups hit the database" $ do
            let _listOptions :<|> _createOption :<|> updateOption =
                    dropdownsHandlersFor "asset-category" (mkUser [Admin])
                updateReq =
                    DropdownOptionUpdate
                        { douValue = Nothing
                        , douLabel = Nothing
                        , douSortOrder = Nothing
                        , douActive = Just True
                        }
                assertRejected rawId = do
                    result <- runAdminTest (updateOption rawId updateReq)
                    case result of
                        Left err -> do
                            errHTTPCode err `shouldBe` 400
                            BL8.unpack (errBody err)
                                `shouldContain` "identifier must be a positive integer"
                        Right value ->
                            expectationFailure
                                ( "Expected invalid dropdown option id to be rejected, got "
                                    <> show value
                                )

            assertRejected "0"
            assertRejected "-7"

        it "rejects non-positive artist and release ids before admin artist writes hit the database" $ do
            let artistProfiles :<|> artistReleases :<|> _connectOnboarding
                    :<|> _connectOnboardingByParty :<|> artistPromotions =
                    artistsHandlersFor (mkUser [Admin])
                _listProfiles :<|> upsertArtistProfile = artistProfiles
                createArtistRelease :<|> updateArtistRelease = artistReleases
                _listPromotions :<|> createArtistPromotion
                    :<|> updateArtistPromotion :<|> deleteArtistPromotion
                    :<|> _previewPromotionReport :<|> _promotionReportPdf =
                    artistPromotions 0
                invalidArtistProfilePayload =
                    ArtistProfileUpsert
                        { apuArtistId = 0
                        , apuDisplayName = Just "Ada Artist"
                        , apuSlug = Nothing
                        , apuBio = Nothing
                        , apuCity = Nothing
                        , apuHeroImageUrl = Nothing
                        , apuSpotifyArtistId = Nothing
                        , apuSpotifyUrl = Nothing
                        , apuYoutubeChannelId = Nothing
                        , apuYoutubeUrl = Nothing
                        , apuWebsiteUrl = Nothing
                        , apuFeaturedVideoUrl = Nothing
                        , apuGenreIds = []
                        , apuHighlights = Nothing
                        }
                invalidArtistReleasePayload =
                    ArtistReleaseUpsert
                        { aruArtistId = 0
                        , aruTitle = "Debut"
                        , aruReleaseDate = Nothing
                        , aruDescription = Nothing
                        , aruCoverImageUrl = Nothing
                        , aruSpotifyUrl = Nothing
                        , aruYoutubeUrl = Nothing
                        }
                validArtistReleasePayload =
                    invalidArtistReleasePayload { aruArtistId = 7 }
                validArtistPromotionPayload =
                    ArtistPromoSlotUpsert
                        { apsuDay = fromGregorian 2026 4 23
                        , apsuStartTime = "09:00"
                        , apsuMedium = "Radio"
                        , apsuProgram = "Despertar"
                        , apsuInterviewerHost = "Ada"
                        , apsuBandMembers = "La Ruta"
                        , apsuStatus = Nothing
                        , apsuNotes = Nothing
                        }

            profileResult <- runAdminTest (upsertArtistProfile invalidArtistProfilePayload)
            case profileResult of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err) `shouldContain` "artistId must be a positive integer"
                Right value ->
                    expectationFailure
                        ("Expected invalid artist profile artist id to be rejected, got " <> show value)

            createReleaseResult <- runAdminTest (createArtistRelease invalidArtistReleasePayload)
            case createReleaseResult of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err) `shouldContain` "artistId must be a positive integer"
                Right value ->
                    expectationFailure
                        ("Expected invalid artist release artist id to be rejected, got " <> show value)

            updateReleaseResult <- runAdminTest (updateArtistRelease 0 validArtistReleasePayload)
            case updateReleaseResult of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err) `shouldContain` "releaseId must be a positive integer"
                Right value ->
                    expectationFailure
                        ("Expected invalid artist release id to be rejected, got " <> show value)

            createPromotionResult <- runAdminTest (createArtistPromotion validArtistPromotionPayload)
            expectBadRequestContaining
                "artistId must be a positive integer"
                createPromotionResult

            updatePromotionResult <- runAdminTest (updateArtistPromotion 0 validArtistPromotionPayload)
            expectBadRequestContaining
                "promotionId must be a positive integer"
                updatePromotionResult

            deletePromotionResult <- runAdminTest (deleteArtistPromotion 0)
            expectBadRequestContaining
                "promotionId must be a positive integer"
                deletePromotionResult

        it "guards and validates both Connect onboarding routes before any database or Stripe access" $ do
            let connectHandlers user =
                    let _profiles :<|> _releases :<|> byProfile :<|> byParty :<|> _promotions =
                            artistsHandlersFor user
                    in [("artistProfileId" :: String, byProfile), ("artistId", byParty)]
                httpsRequest =
                    ConnectOnboardingLinkRequest
                        { colRefreshUrl = "https://tdf.example/label/artistas"
                        , colReturnUrl = "https://tdf.example/label/artistas"
                        , colCountry = Just "EC"
                        }
            mapM_ (\(_, handler) -> do
                result <- runAdminTest (handler 7 httpsRequest)
                case result of
                    Left err -> errHTTPCode err `shouldBe` 403
                    Right value ->
                        expectationFailure ("Expected a Fan to be refused, got " <> show value))
                (connectHandlers (mkUser [Fan]))
            mapM_ (\(idField, handler) -> do
                invalidId <- runAdminTest (handler 0 httpsRequest)
                expectBadRequestContaining (idField <> " must be a positive integer") invalidId
                insecureUrl <- runAdminTest
                    (handler 7 httpsRequest { colReturnUrl = "http://tdf.example/label/artistas" })
                expectBadRequestContaining "must be https URLs" insecureUrl)
                (connectHandlers (mkUser [Admin]))

        it "resolves the Connect onboarding artist by party id on the party route and by profile id on the profile route" $ do
            pool <- runStdoutLoggingT $ createSqlitePool ":memory:" 1
            runSqlPool initializeArtistPromotionSchema pool
            cfg <- loadConfig
            let env = dummyEnv
                    { envPool = pool
                    , envConfig = cfg { stripeSecretKey = Nothing }
                    }
                _profiles :<|> _releases :<|> byProfile :<|> byParty :<|> _promotions =
                    artistsHandlersFor (mkUser [Admin])
                now = UTCTime (fromGregorian 2026 11 29) (secondsToDiffTime 0)
                party name =
                    Party
                        { partyLegalName = Nothing
                        , partyDisplayName = name
                        , partyIsOrg = False
                        , partyTaxId = Nothing
                        , partyPrimaryEmail = Nothing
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
                request =
                    ConnectOnboardingLinkRequest
                        { colRefreshUrl = "https://tdf.example/label/artistas"
                        , colReturnUrl = "https://tdf.example/label/artistas"
                        , colCountry = Just "EC"
                        }
                -- With Stripe unconfigured, a resolved profile stops at the
                -- configuration check; an unresolved one is a 404.
                expectStatus expected result =
                    case result of
                        Left err -> errHTTPCode err `shouldBe` expected
                        Right value ->
                            expectationFailure
                                ("Expected HTTP " <> show (expected :: Int) <> ", got " <> show value)
            _otherPartyKey <- runSqlPool (insert (party "Sin Perfil")) pool
            artistKey <- runSqlPool (insert (party "La Ruta")) pool
            profileKey <- runSqlPool
                (insert
                    ArtistProfile
                        { artistProfileArtistPartyId = artistKey
                        , artistProfileSlug = Just "la-ruta"
                        , artistProfileBio = Nothing
                        , artistProfileCity = Nothing
                        , artistProfileHeroImageUrl = Nothing
                        , artistProfileSpotifyArtistId = Nothing
                        , artistProfileSpotifyUrl = Nothing
                        , artistProfileYoutubeChannelId = Nothing
                        , artistProfileYoutubeUrl = Nothing
                        , artistProfileWebsiteUrl = Nothing
                        , artistProfileFeaturedVideoUrl = Nothing
                        , artistProfileGenres = Nothing
                        , artistProfileHighlights = Nothing
                        , artistProfileStripeAccountId = Nothing
                        , artistProfileCountryCode = Nothing
                        , artistProfileCountryId = Nothing
                        , artistProfileCreatedAt = now
                        , artistProfileUpdatedAt = Nothing
                        }
                )
                pool
            let partyId = fromSqlKey artistKey
                profileId = fromSqlKey profileKey
            partyId `shouldNotBe` profileId

            runAdminTestWith env (byParty partyId request) >>= expectStatus 500
            runAdminTestWith env (byParty profileId request) >>= expectStatus 404
            runAdminTestWith env (byParty 999 request) >>= expectStatus 404
            runAdminTestWith env (byProfile profileId request) >>= expectStatus 500
            runAdminTestWith env (byProfile partyId request) >>= expectStatus 404

            stored <- runSqlPool (get profileKey) pool
            fmap artistProfileStripeAccountId stored `shouldBe` Just Nothing

        it "returns artist promotion report previews ordered by Ecuador schedule time" $ do
            pool <- runStdoutLoggingT $ createSqlitePool ":memory:" 1
            runSqlPool initializeArtistPromotionSchema pool
            cfg <- loadConfig
            let reportConfig = cfg
                    { defaultLocale = "es"
                    , defaultTimezone = "America/Guayaquil"
                    }
                env = dummyEnv { envPool = pool, envConfig = reportConfig }
                _artistProfiles :<|> _artistReleases :<|> _connectOnboarding
                    :<|> _connectOnboardingByParty :<|> artistPromotions =
                    artistsHandlersFor (mkUser [Admin])
                now = UTCTime (fromGregorian 2026 4 23) (secondsToDiffTime 0)
                reportDay = fromGregorian 2026 4 23
            artistKey <- runSqlPool
                (insert
                    Party
                        { partyLegalName = Nothing
                        , partyDisplayName = "La Ruta"
                        , partyIsOrg = False
                        , partyTaxId = Nothing
                        , partyPrimaryEmail = Nothing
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
                )
                pool
            let artistId = fromSqlKey artistKey
                _listPromotions :<|> _createArtistPromotion
                    :<|> _updateArtistPromotion :<|> _deleteArtistPromotion
                    :<|> previewPromotionReport :<|> _promotionReportPdf =
                    artistPromotions artistId
            _ <- runSqlPool
                (insert
                    ArtistProfile
                        { artistProfileArtistPartyId = artistKey
                        , artistProfileSlug = Just "la-ruta"
                        , artistProfileBio = Nothing
                        , artistProfileCity = Just "Quito"
                        , artistProfileHeroImageUrl = Nothing
                        , artistProfileSpotifyArtistId = Nothing
                        , artistProfileSpotifyUrl = Nothing
                        , artistProfileYoutubeChannelId = Nothing
                        , artistProfileYoutubeUrl = Nothing
                        , artistProfileWebsiteUrl = Nothing
                        , artistProfileFeaturedVideoUrl = Nothing
                        , artistProfileGenres = Nothing
                        , artistProfileHighlights = Nothing
                        , artistProfileStripeAccountId = Nothing
                        , artistProfileCountryCode = Nothing
                        , artistProfileCountryId = Nothing
                        , artistProfileCreatedAt = now
                        , artistProfileUpdatedAt = Just now
                        }
                )
                pool
            _ <- runSqlPool
                (insert
                    ArtistPromoSlot
                        { artistPromoSlotArtistPartyId = artistKey
                        , artistPromoSlotDay = reportDay
                        , artistPromoSlotStartTime = read "11:30:00"
                        , artistPromoSlotMedium = "TV"
                        , artistPromoSlotProgram = "Magazine PM"
                        , artistPromoSlotInterviewerHost = "Host Dos"
                        , artistPromoSlotBandMembers = "Trío"
                        , artistPromoSlotStatus = Just "confirmado"
                        , artistPromoSlotNotes = Nothing
                        , artistPromoSlotCreatedAt = now
                        , artistPromoSlotUpdatedAt = now
                        }
                )
                pool
            _ <- runSqlPool
                (insert
                    ArtistPromoSlot
                        { artistPromoSlotArtistPartyId = artistKey
                        , artistPromoSlotDay = reportDay
                        , artistPromoSlotStartTime = read "08:15:00"
                        , artistPromoSlotMedium = "Radio"
                        , artistPromoSlotProgram = "Despertar"
                        , artistPromoSlotInterviewerHost = "Host Uno"
                        , artistPromoSlotBandMembers = "Dúo"
                        , artistPromoSlotStatus = Nothing
                        , artistPromoSlotNotes = Just "Llegar temprano"
                        , artistPromoSlotCreatedAt = now
                        , artistPromoSlotUpdatedAt = now
                        }
                )
                pool

            result <- runAdminTestWith env (previewPromotionReport reportDay)
            case result of
                Left err ->
                    expectationFailure ("Expected artist promotion preview to succeed, got " <> show err)
                Right report -> do
                    apdArtistId report `shouldBe` artistId
                    apdArtistName report `shouldBe` "La Ruta"
                    apdTimezone report `shouldBe` "America/Guayaquil"
                    map apsStartTime (apdEntries report) `shouldBe` ["08:15", "11:30"]

    describe "admin user creation invariants" $ do
        it "rejects creating a second credential for the same party instead of forking login state" $ do
            pool <- runStdoutLoggingT $ createSqlitePool ":memory:" 1
            runSqlPool initializeAdminUsersSchema pool
            cfg <- loadConfig
            let env = dummyEnv { envPool = pool, envConfig = cfg }
                _listUsers :<|> createUserHandler :<|> _userById = usersHandlersFor (mkUser [Admin])
                now = UTCTime (fromGregorian 2026 4 13) (secondsToDiffTime 0)
            partyKey <- runSqlPool
                (insert
                    Party
                        { partyLegalName = Nothing
                        , partyDisplayName = "Ada Existing"
                        , partyIsOrg = False
                        , partyTaxId = Nothing
                        , partyPrimaryEmail = Just "ada@example.com"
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
                )
                pool
            _ <-
                runSqlPool
                    (insert
                        UserCredential
                            { userCredentialPartyId = partyKey
                            , userCredentialUsername = "ada.existing"
                            , userCredentialPasswordHash = "hashed-password"
                            , userCredentialActive = True
                            }
                    )
                    pool

            result <-
                runAdminTestWith
                    env
                    (createUserHandler
                        UserAccountCreate
                            { uacPartyId = fromSqlKey partyKey
                            , uacUsername = Just "ada.new"
                            , uacPassword = Just "TempPass123!"
                            , uacActive = Just True
                            }
                    )
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 409
                    BL8.unpack (errBody err) `shouldContain` "Party already has a user account"
                Right _ ->
                    expectationFailure "Expected duplicate party credential creation to be rejected"

            credentials <- runSqlPool (selectList [] []) pool :: IO [Entity UserCredential]
            length credentials `shouldBe` 1
            map (userCredentialUsername . entityVal) credentials `shouldBe` ["ada.existing"]

        it "rejects blank explicit passwords instead of silently generating a different credential" $ do
            pool <- runStdoutLoggingT $ createSqlitePool ":memory:" 1
            runSqlPool initializeAdminUsersSchema pool
            cfg <- loadConfig
            let env = dummyEnv { envPool = pool, envConfig = cfg }
                _listUsers :<|> createUserHandler :<|> _userById = usersHandlersFor (mkUser [Admin])
                now = UTCTime (fromGregorian 2026 4 13) (secondsToDiffTime 0)
            partyKey <-
                runSqlPool
                    (insert
                        Party
                            { partyLegalName = Nothing
                            , partyDisplayName = "Blank Password"
                            , partyIsOrg = False
                            , partyTaxId = Nothing
                            , partyPrimaryEmail = Just "blank-password@example.com"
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
                    )
                    pool

            result <-
                runAdminTestWith
                    env
                    (createUserHandler
                        UserAccountCreate
                            { uacPartyId = fromSqlKey partyKey
                            , uacUsername = Nothing
                            , uacPassword = Just "   "
                            , uacActive = Just True
                            }
                    )
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err) `shouldContain` "Password must not be empty"
                Right _ ->
                    expectationFailure "Expected blank create-user password to be rejected"

            credentials <- runSqlPool (selectList [] []) pool :: IO [Entity UserCredential]
            length credentials `shouldBe` 0

    describe "validateSocialUnholdLookup" $ do
        it "accepts exactly one lookup key and trims the chosen identifier" $ do
            validateSocialUnholdLookup (Just "  ig-mid-1  ") Nothing
                `shouldBe` Right (SocialUnholdByExternalId "ig-mid-1")
            validateSocialUnholdLookup Nothing (Just "  wa:+593999000111  ")
                `shouldBe` Right (SocialUnholdBySenderId "wa:+593999000111")

        it "rejects missing or contradictory lookup keys instead of silently picking one" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected invalid social unhold lookup, got " <> show value)
            assertInvalid "Provide externalId or senderId" (validateSocialUnholdLookup Nothing Nothing)
            assertInvalid "Provide externalId or senderId" (validateSocialUnholdLookup (Just "   ") (Just ""))
            assertInvalid "Provide only one of externalId or senderId"
                (validateSocialUnholdLookup (Just "ext-1") (Just "sender-1"))

        it "rejects malformed lookup identifiers before querying social inbox rows" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected malformed social unhold lookup to fail, got " <> show value)
            assertInvalid
                "externalId must not contain whitespace"
                (validateSocialUnholdLookup (Just "ig mid 1") Nothing)
            assertInvalid
                "externalId must include letters or numbers"
                (validateSocialUnholdLookup (Just "---") Nothing)
            assertInvalid
                "senderId must not contain control characters"
                (validateSocialUnholdLookup Nothing (Just ("wa:+593" <> T.singleton '\NUL')))
            assertInvalid
                "senderId must not contain hidden format characters"
                ( validateSocialUnholdLookup
                    Nothing
                    (Just ("wa:+593" <> T.singleton '\x202E' <> "999000111"))
                )
            assertInvalid
                "externalId must be 256 characters or fewer"
                (validateSocialUnholdLookup (Just (T.replicate 257 "x")) Nothing)

    describe "validateSocialUnholdNote" $ do
        it "treats omitted or blank notes as absent and trims valid notes" $ do
            validateSocialUnholdNote Nothing `shouldBe` Right Nothing
            validateSocialUnholdNote (Just "   ") `shouldBe` Right Nothing
            validateSocialUnholdNote (Just "  retry after email confirmation  ")
                `shouldBe` Right (Just "retry after email confirmation")

        it "rejects malformed notes before they enter admin audit output" $ do
            let assertInvalid expectedMessage result = case result of
                    Left err -> do
                        errHTTPCode err `shouldBe` 400
                        BL8.unpack (errBody err) `shouldContain` expectedMessage
                    Right value ->
                        expectationFailure ("Expected malformed social unhold note to fail, got " <> show value)
            assertInvalid
                "note must not contain control characters"
                (validateSocialUnholdNote (Just "retry\nnow"))
            assertInvalid
                "note must not contain control characters or hidden format characters"
                (validateSocialUnholdNote (Just ("retry" <> T.singleton '\x202E' <> "now")))
            assertInvalid
                "note must be 500 characters or fewer"
                (validateSocialUnholdNote (Just (T.replicate 501 "x")))

    describe "social unhold route validation" $ do
        it "requires literal Admin before retrying held social replies" $ do
            let malformedAdmin = (mkUser [Admin]) { auModules = modulesForRoles [] }
                req =
                    SocialUnholdRequest
                        { surChannel = "whatsapp"
                        , surExternalId = Just "wa-incoming-1"
                        , surSenderId = Nothing
                        , surNote = Nothing
                        }
                assertRoleRejected role = do
                    let socialUnhold :<|> _socialStatus :<|> _socialErrors :<|> _socialDelivery =
                            socialHandlersFor (mkUser [role])
                    result <- runAdminTest (socialUnhold req)
                    case result of
                        Left err -> do
                            errHTTPCode err `shouldBe` 403
                            BL8.unpack (errBody err) `shouldContain` "Admin role required"
                        Right value ->
                            expectationFailure
                                ( "Expected "
                                    <> show role
                                    <> " social unhold to be rejected, got "
                                    <> show value
                                )

            assertRoleRejected StudioManager
            assertRoleRejected Webmaster

            let socialUnhold :<|> _socialStatus :<|> _socialErrors :<|> _socialDelivery =
                    socialHandlersFor malformedAdmin
            result <- runAdminTest (socialUnhold req)
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 403
                    BL8.unpack (errBody err)
                        `shouldContain` "Missing required module access"
                Right value ->
                    expectationFailure
                        ( "Expected malformed Admin social unhold to be rejected, got "
                            <> show value
                        )

        it "rejects Domo quote cancellation without the strict Admin role (PAY-DOMO-CANCEL-001)" $ do
            let request = DomoQuoteCancelRequest { dqcCanceller = "customer", dqcNote = Nothing }
                assertRejected role = do
                    result <- runAdminTest (domoCancelHandlerFor (mkUser [role]) "d1000000-0000-4000-8000-000000000001" request)
                    case result of
                        Left err -> do
                            errHTTPCode err `shouldBe` 403
                            BL8.unpack (errBody err) `shouldContain` "Admin role required"
                        Right value ->
                            expectationFailure ("Expected " <> show role <> " Domo cancellation to be rejected, got " <> show value)
            mapM_ assertRejected [StudioManager, Manager, Reception, Fan]
            let malformedAdmin = (mkUser [Admin]) { auModules = modulesForRoles [] }
            result <- runAdminTest (domoCancelHandlerFor malformedAdmin "d1000000-0000-4000-8000-000000000001" request)
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 403
                    BL8.unpack (errBody err) `shouldContain` "Missing required module access"
                Right value -> expectationFailure ("Expected malformed Admin to be rejected, got " <> show value)
            badId <- runAdminTest (domoCancelHandlerFor (mkUser [Admin]) "not-a-uuid" request)
            case badId of
                Left err -> errHTTPCode err `shouldBe` 400
                Right value -> expectationFailure ("Expected 400 for a malformed quoteId, got " <> show value)
            badCanceller <- runAdminTest (domoCancelHandlerFor (mkUser [Admin]) "d1000000-0000-4000-8000-000000000001" request { dqcCanceller = "someone" })
            case badCanceller of
                Left err -> errHTTPCode err `shouldBe` 400
                Right value -> expectationFailure ("Expected 400 for an unknown canceller, got " <> show value)

        it "rejects social delivery designation without the strict Admin role (AUTHORITY-094)" $ do
            let designation = SocialDeliveryDesignation { sddDesignated = True, sddNote = Nothing }
                assertDesignationRejected role = do
                    let _socialUnhold :<|> _socialStatus :<|> _socialErrors :<|> socialDelivery =
                            socialHandlersFor (mkUser [role])
                    result <- runAdminTest (socialDelivery 1 designation)
                    case result of
                        Left err -> errHTTPCode err `shouldBe` 403
                        Right value ->
                            expectationFailure
                                ("Expected " <> show role <> " delivery designation to be rejected, got " <> show value)
            assertDesignationRejected StudioManager
            assertDesignationRejected Webmaster
            assertDesignationRejected Manager

        it "rejects blank channels before surfacing lookup-shape errors" $ do
            let socialUnhold :<|> _socialStatus :<|> _socialErrors :<|> _socialDelivery = socialHandlersFor (mkUser [Admin])
                req =
                    SocialUnholdRequest
                        { surChannel = "   "
                        , surExternalId = Nothing
                        , surSenderId = Nothing
                        , surNote = Nothing
                        }

            result <- runAdminTest (socialUnhold req)
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err) `shouldContain` "channel requerido"
                    BL8.unpack (errBody err) `shouldNotContain` "Provide externalId or senderId"
                Right value ->
                    expectationFailure ("Expected blank channel social unhold to be rejected, got " <> show value)

        it "rejects unsupported channels before any unhold lookup work" $ do
            let socialUnhold :<|> _socialStatus :<|> _socialErrors :<|> _socialDelivery = socialHandlersFor (mkUser [Admin])
                req =
                    SocialUnholdRequest
                        { surChannel = "telegram"
                        , surExternalId = Just "ext-1"
                        , surSenderId = Nothing
                        , surNote = Nothing
                        }

            result <- runAdminTest (socialUnhold req)
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err) `shouldContain` "channel inválido"
                Right value ->
                    expectationFailure ("Expected unsupported channel social unhold to be rejected, got " <> show value)

        it "rejects malformed notes before querying social inbox rows" $ do
            let socialUnhold :<|> _socialStatus :<|> _socialErrors :<|> _socialDelivery = socialHandlersFor (mkUser [Admin])
                req =
                    SocialUnholdRequest
                        { surChannel = "whatsapp"
                        , surExternalId = Just "wa-incoming-1"
                        , surSenderId = Nothing
                        , surNote = Just "retry\nnow"
                        }

            result <- runAdminTest (socialUnhold req)
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 400
                    BL8.unpack (errBody err) `shouldContain` "note must not contain control characters"
                Right value ->
                    expectationFailure ("Expected malformed social unhold note to be rejected, got " <> show value)

        it "rejects external-id unholds that only match outgoing WhatsApp messages" $
          withWhatsAppAdminPool $ \pool -> do
            let env = dummyEnv { envPool = pool }
                now = UTCTime (fromGregorian 2026 4 13) (secondsToDiffTime 0)
                socialUnhold :<|> _socialStatus :<|> _socialErrors :<|> _socialDelivery = socialHandlersFor (mkUser [Admin])
                req =
                    SocialUnholdRequest
                        { surChannel = "whatsapp"
                        , surExternalId = Just "wa-outgoing-1"
                        , surSenderId = Nothing
                        , surNote = Nothing
                        }
                outgoingMsg =
                    (seedWhatsAppAdminMessage now "wa-outgoing-1" "outgoing")
                        { ME.whatsAppMessageReplyStatus = "error"
                        , ME.whatsAppMessageHoldReason = Just "should stay outbound"
                        , ME.whatsAppMessageReplyError = Just "transport failure"
                        }

            msgKey <- runSqlPool (insert outgoingMsg) pool
            result <- runAdminTestWith env (socialUnhold req)
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 404
                    BL8.unpack (errBody err)
                        `shouldContain` "No incoming whatsapp message found for externalId"
                Right value ->
                    expectationFailure
                        ("Expected outgoing-only social unhold to be rejected, got " <> show value)

            mStored <- runSqlPool (get msgKey) pool
            case mStored of
                Nothing ->
                    expectationFailure "Expected outgoing WhatsApp message to remain readable"
                Just stored -> do
                    ME.whatsAppMessageReplyStatus stored `shouldBe` "error"
                    ME.whatsAppMessageHoldReason stored `shouldBe` Just "should stay outbound"
                    ME.whatsAppMessageReplyError stored `shouldBe` Just "transport failure"

        it "never puts an already answered message back in the reply queue" $
          withWhatsAppAdminPool $ \pool -> do
            let env = dummyEnv { envPool = pool }
                now = UTCTime (fromGregorian 2026 4 13) (secondsToDiffTime 0)
                socialUnhold :<|> _socialStatus :<|> _socialErrors :<|> _socialDelivery = socialHandlersFor (mkUser [Admin])
                req =
                    SocialUnholdRequest
                        { surChannel = "whatsapp"
                        , surExternalId = Just "wa-answered-1"
                        , surSenderId = Nothing
                        , surNote = Nothing
                        }
                answered =
                    (seedWhatsAppAdminMessage now "wa-answered-1" "incoming")
                        { ME.whatsAppMessageReplyStatus = "sent"
                        , ME.whatsAppMessageReplyText = Just "already answered"
                        }
            msgKey <- runSqlPool (insert answered) pool
            result <- runAdminTestWith env (socialUnhold req)
            fmap errHTTPCode (either Just (const Nothing) result) `shouldBe` Just 404
            mStored <- runSqlPool (get msgKey) pool
            fmap ME.whatsAppMessageReplyStatus mStored `shouldBe` Just "sent"

        it "rejects sender-id unholds when the latest incoming WhatsApp message is not held" $
          withWhatsAppAdminPool $ \pool -> do
            let env = dummyEnv { envPool = pool }
                now = UTCTime (fromGregorian 2026 4 13) (secondsToDiffTime 0)
                socialUnhold :<|> _socialStatus :<|> _socialErrors :<|> _socialDelivery =
                    socialHandlersFor (mkUser [Admin])
                req =
                    SocialUnholdRequest
                        { surChannel = "whatsapp"
                        , surExternalId = Nothing
                        , surSenderId = Just "+593999000111"
                        , surNote = Nothing
                        }
                incomingMsg =
                    (seedWhatsAppAdminMessage now "wa-incoming-pending-1" "incoming")
                        { ME.whatsAppMessageReplyStatus = "pending"
                        , ME.whatsAppMessageReplyError = Just "previous transport error"
                        }

            msgKey <- runSqlPool (insert incomingMsg) pool
            result <- runAdminTestWith env (socialUnhold req)
            case result of
                Left err -> do
                    errHTTPCode err `shouldBe` 404
                    BL8.unpack (errBody err)
                        `shouldContain` "No held incoming whatsapp message found for senderId"
                Right value ->
                    expectationFailure
                        ( "Expected sender-id unhold without a held message to be rejected, got "
                            <> show value
                        )

            mStored <- runSqlPool (get msgKey) pool
            case mStored of
                Nothing ->
                    expectationFailure "Expected pending WhatsApp message to remain readable"
                Just stored -> do
                    ME.whatsAppMessageReplyStatus stored `shouldBe` "pending"
                    ME.whatsAppMessageReplyError stored `shouldBe` Just "previous transport error"

        it "resets reply hold fields for matching incoming WhatsApp messages" $
          withWhatsAppAdminPool $ \pool -> do
            let env = dummyEnv { envPool = pool }
                now = UTCTime (fromGregorian 2026 4 13) (secondsToDiffTime 0)
                socialUnhold :<|> _socialStatus :<|> _socialErrors :<|> _socialDelivery = socialHandlersFor (mkUser [Admin])
                req =
                    SocialUnholdRequest
                        { surChannel = "whatsapp"
                        , surExternalId = Just "wa-incoming-1"
                        , surSenderId = Nothing
                        , surNote = Just "retry after email confirmation"
                        }
                incomingMsg =
                    (seedWhatsAppAdminMessage now "wa-incoming-1" "incoming")
                        { ME.whatsAppMessageReplyStatus = "hold"
                        , ME.whatsAppMessageHoldReason = Just "missing data"
                        , ME.whatsAppMessageHoldRequiredFields = Just "[\"email\"]"
                        , ME.whatsAppMessageLastAttemptAt = Just now
                        , ME.whatsAppMessageReplyError = Just "validation failed"
                        , ME.whatsAppMessageAttemptCount = 2
                        }

            msgKey <- runSqlPool (insert incomingMsg) pool
            result <- runAdminTestWith env (socialUnhold req)
            case result of
                Left err ->
                    expectationFailure
                        ("Expected incoming social unhold to succeed, got " <> show err)
                Right value ->
                    BL8.unpack (encode value) `shouldContain` "retry after email confirmation"

            mStored <- runSqlPool (get msgKey) pool
            case mStored of
                Nothing ->
                    expectationFailure "Expected incoming WhatsApp message to remain readable"
                Just stored -> do
                    ME.whatsAppMessageReplyStatus stored `shouldBe` "pending"
                    ME.whatsAppMessageHoldReason stored `shouldBe` Nothing
                    ME.whatsAppMessageHoldRequiredFields stored `shouldBe` Nothing
                    ME.whatsAppMessageLastAttemptAt stored `shouldBe` Nothing
                    ME.whatsAppMessageReplyError stored `shouldBe` Nothing

    describe "admin logs route authorization" $ do
        it "requires the Admin module before listing or clearing logs" $ do
            let listLogs :<|> clearLogs = logsHandlersFor (mkUser [Fan])

            listResult <- runAdminTest (listLogs Nothing)
            case listResult of
                Left err -> do
                    errHTTPCode err `shouldBe` 403
                    BL8.unpack (errBody err) `shouldContain` "Missing required module access"
                Right value ->
                    expectationFailure ("Expected unauthorized log listing to be rejected, got " <> show value)

            clearResult <- runAdminTest clearLogs
            case clearResult of
                Left err -> do
                    errHTTPCode err `shouldBe` 403
                    BL8.unpack (errBody err) `shouldContain` "Missing required module access"
                Right NoContent ->
                    expectationFailure "Expected unauthorized log clearing to be rejected"

        it "honors persisted Admin-module grants independently of legacy role defaults" $ do
            let persistedModuleUser = (mkUser [Fan, Customer]) { auModules = modulesForRoles [Admin] }
                listLogs :<|> _clearLogs = logsHandlersFor persistedModuleUser

            result <- runAdminTest (listLogs Nothing)
            case result of
                Left err ->
                    expectationFailure
                        ( "Expected persisted Admin-module log listing to be allowed, got "
                            <> show err
                        )
                Right _ -> pure ()
  where
    decodeEmailTest :: BL8.ByteString -> Either String EmailTestRequest
    decodeEmailTest = eitherDecode
    decodeSocialUnhold :: BL8.ByteString -> Either String SocialUnholdRequest
    decodeSocialUnhold = eitherDecode
    decodeWhatsAppSend :: BL8.ByteString -> Either String AdminWhatsAppSendRequest
    decodeWhatsAppSend = eitherDecode
    decodeWhatsAppResend :: BL8.ByteString -> Either String AdminWhatsAppResendRequest
    decodeWhatsAppResend = eitherDecode
    decodeUserAccountCreate :: BL8.ByteString -> Either String UserAccountCreate
    decodeUserAccountCreate = eitherDecode
    decodeUserAccountUpdate :: BL8.ByteString -> Either String UserAccountUpdate
    decodeUserAccountUpdate = eitherDecode
    decodeArtistReleaseUpsert :: BL8.ByteString -> Either String ArtistReleaseUpsert
    decodeArtistReleaseUpsert = eitherDecode
    decodeBrainEntryCreate :: BL8.ByteString -> Either String BrainEntryCreate
    decodeBrainEntryCreate = eitherDecode
    decodeBrainEntryUpdate :: BL8.ByteString -> Either String BrainEntryUpdate
    decodeBrainEntryUpdate = eitherDecode
    isLeft (Left _) = True
    isLeft (Right _) = False
    isRight (Right _) = True
    isRight (Left _) = False

type AdminTestM = ReaderT Env (ExceptT ServerError IO)

seedHandlerFor :: AuthedUser -> Maybe T.Text -> AdminTestM NoContent
seedHandlerFor user rawToken =
    case adminServer user of
        seedHandler
            :<|> _dropdowns
            :<|> _users
            :<|> _communications
            :<|> _artists
            :<|> _logs
            :<|> _activity
            :<|> _emailTest
            :<|> _brain
            :<|> _rag
            :<|> _social ->
                seedHandler rawToken

mkUser :: [RoleEnum] -> AuthedUser
mkUser roles =
    AuthedUser
        { auPartyId = toSqlKey 1
        , auRoles = roles
        , auModules = modulesForRoles roles
        , auApiTokenId = Nothing
        , auSessionWitness = Nothing
        }

expectBadRequestContaining :: Show a => String -> Either ServerError a -> Expectation
expectBadRequestContaining expectedMessage =
    either
        (\err -> do
            errHTTPCode err `shouldBe` 400
            BL8.unpack (errBody err) `shouldContain` expectedMessage)
        (\value -> expectationFailure
            ("Expected bad request containing " <> show expectedMessage <> ", got " <> show value))

runAdminTest :: AdminTestM a -> IO (Either ServerError a)
runAdminTest action = runExceptT (runReaderT action dummyEnv)

runAdminTestWith :: Env -> AdminTestM a -> IO (Either ServerError a)
runAdminTestWith env action = runExceptT (runReaderT action env)

dummyEnv :: Env
dummyEnv =
    Env
        { envPool = error "envPool should be unused in ServerAdminSpec"
        , envConfig = error "envConfig should be unused in ServerAdminSpec"
        }

withWhatsAppAdminPool :: (ConnectionPool -> IO a) -> IO a
withWhatsAppAdminPool action =
    withSystemTempFile "tdf-admin-whatsapp.sqlite" $ \dbPath handle -> do
        hClose handle
        pool <- runStdoutLoggingT $ createSqlitePool (T.pack dbPath) 1
        runSqlPool initializeWhatsAppAdminSchema pool
        action pool

initializeWhatsAppAdminSchema :: SqlPersistT IO ()
initializeWhatsAppAdminSchema = do
    rawExecute "PRAGMA foreign_keys = ON" []
    rawExecute
        "CREATE TABLE IF NOT EXISTS \"whats_app_message\" (\
        \\"id\" INTEGER PRIMARY KEY,\
        \\"external_id\" VARCHAR NOT NULL,\
        \\"sender_id\" VARCHAR NOT NULL,\
        \\"sender_name\" VARCHAR NULL,\
        \\"party_id\" INTEGER NULL,\
        \\"actor_party_id\" INTEGER NULL,\
        \\"phone_e164\" VARCHAR NULL,\
        \\"contact_email\" VARCHAR NULL,\
        \\"text\" VARCHAR NULL,\
        \\"direction\" VARCHAR NOT NULL,\
        \\"ad_external_id\" VARCHAR NULL,\
        \\"ad_name\" VARCHAR NULL,\
        \\"campaign_external_id\" VARCHAR NULL,\
        \\"campaign_name\" VARCHAR NULL,\
        \\"metadata\" VARCHAR NULL,\
        \\"reply_status\" VARCHAR NOT NULL,\
        \\"hold_reason\" VARCHAR NULL,\
        \\"hold_required_fields\" VARCHAR NULL,\
        \\"last_attempt_at\" TIMESTAMP NULL,\
        \\"attempt_count\" INTEGER NOT NULL,\
        \\"replied_at\" TIMESTAMP NULL,\
        \\"reply_text\" VARCHAR NULL,\
        \\"reply_error\" VARCHAR NULL,\
        \\"delivery_status\" VARCHAR NOT NULL,\
        \\"delivery_updated_at\" TIMESTAMP NULL,\
        \\"delivery_error\" VARCHAR NULL,\
        \\"transport_payload\" VARCHAR NULL,\
        \\"status_payload\" VARCHAR NULL,\
        \\"source\" VARCHAR NULL,\
        \\"resend_of_message_id\" INTEGER NULL,\
        \\"created_at\" TIMESTAMP NOT NULL,\
        \CONSTRAINT \"unique_whats_app_message\" UNIQUE (\"external_id\")\
        \)"
        []

initializeAdminUsersSchema :: SqlPersistT IO ()
initializeAdminUsersSchema = do
    rawExecute "PRAGMA foreign_keys = ON" []
    rawExecute
        "CREATE TABLE IF NOT EXISTS \"party\" (\
        \\"id\" INTEGER PRIMARY KEY,\
        \\"legal_name\" VARCHAR NULL,\
        \\"display_name\" VARCHAR NOT NULL,\
        \\"is_org\" BOOLEAN NOT NULL,\
        \\"tax_id\" VARCHAR NULL,\
        \\"primary_email\" VARCHAR NULL,\
        \\"primary_phone\" VARCHAR NULL,\
        \\"whatsapp\" VARCHAR NULL,\
        \\"instagram\" VARCHAR NULL,\
        \\"emergency_contact\" VARCHAR NULL,\
        \\"notes\" VARCHAR NULL,\
        \\"stripe_customer_id\" VARCHAR NULL,\
        \\"country_code\" VARCHAR NULL,\
        \\"country_id\" VARCHAR NULL,\
        \\"created_at\" TIMESTAMP NOT NULL\
        \)"
        []
    rawExecute
        "CREATE TABLE IF NOT EXISTS \"user_credential\" (\
        \\"id\" INTEGER PRIMARY KEY,\
        \\"party_id\" INTEGER NOT NULL,\
        \\"username\" VARCHAR NOT NULL,\
        \\"password_hash\" VARCHAR NOT NULL,\
        \\"active\" BOOLEAN NOT NULL,\
        \CONSTRAINT \"unique_credential_username\" UNIQUE (\"username\"),\
        \FOREIGN KEY(\"party_id\") REFERENCES \"party\"(\"id\")\
        \)"
        []

initializeArtistPromotionSchema :: SqlPersistT IO ()
initializeArtistPromotionSchema = do
    rawExecute "PRAGMA foreign_keys = ON" []
    rawExecute
        "CREATE TABLE IF NOT EXISTS \"party\" (\
        \\"id\" INTEGER PRIMARY KEY,\
        \\"legal_name\" VARCHAR NULL,\
        \\"display_name\" VARCHAR NOT NULL,\
        \\"is_org\" BOOLEAN NOT NULL,\
        \\"tax_id\" VARCHAR NULL,\
        \\"primary_email\" VARCHAR NULL,\
        \\"primary_phone\" VARCHAR NULL,\
        \\"whatsapp\" VARCHAR NULL,\
        \\"instagram\" VARCHAR NULL,\
        \\"emergency_contact\" VARCHAR NULL,\
        \\"notes\" VARCHAR NULL,\
        \\"stripe_customer_id\" VARCHAR NULL,\
        \\"country_code\" VARCHAR NULL,\
        \\"country_id\" VARCHAR NULL,\
        \\"created_at\" TIMESTAMP NOT NULL\
        \)"
        []
    rawExecute
        "CREATE TABLE IF NOT EXISTS \"user_locale_preferences\" (\
        \\"id\" INTEGER PRIMARY KEY,\
        \\"user_id\" INTEGER NOT NULL UNIQUE,\
        \\"locale\" VARCHAR NOT NULL,\
        \\"currency\" VARCHAR NOT NULL,\
        \\"timezone\" VARCHAR NOT NULL,\
        \\"country_code\" VARCHAR NULL,\
        \\"locale_id\" VARCHAR NULL,\
        \\"currency_id\" VARCHAR NULL,\
        \\"country_id\" VARCHAR NULL,\
        \\"updated_at\" TIMESTAMP NOT NULL,\
        \FOREIGN KEY(\"user_id\") REFERENCES \"party\"(\"id\")\
        \)"
        []
    rawExecute
        "CREATE TABLE IF NOT EXISTS \"artist_profile\" (\
        \\"id\" INTEGER PRIMARY KEY,\
        \\"artist_party_id\" INTEGER NOT NULL,\
        \\"slug\" VARCHAR NULL,\
        \\"bio\" VARCHAR NULL,\
        \\"city\" VARCHAR NULL,\
        \\"country_code\" VARCHAR NULL,\
        \\"country_id\" VARCHAR NULL,\
        \\"hero_image_url\" VARCHAR NULL,\
        \\"spotify_artist_id\" VARCHAR NULL,\
        \\"spotify_url\" VARCHAR NULL,\
        \\"youtube_channel_id\" VARCHAR NULL,\
        \\"youtube_url\" VARCHAR NULL,\
        \\"website_url\" VARCHAR NULL,\
        \\"featured_video_url\" VARCHAR NULL,\
        \\"genres\" VARCHAR NULL,\
        \\"highlights\" VARCHAR NULL,\
        \\"stripe_account_id\" VARCHAR NULL,\
        \\"created_at\" TIMESTAMP NOT NULL,\
        \\"updated_at\" TIMESTAMP NULL,\
        \CONSTRAINT \"unique_artist_profile\" UNIQUE (\"artist_party_id\"),\
        \FOREIGN KEY(\"artist_party_id\") REFERENCES \"party\"(\"id\") ON DELETE CASCADE\
        \)"
        []
    rawExecute
        "CREATE TABLE IF NOT EXISTS \"artist_promo_slot\" (\
        \\"id\" INTEGER PRIMARY KEY,\
        \\"artist_party_id\" INTEGER NOT NULL,\
        \\"day\" DATE NOT NULL,\
        \\"start_time\" TIME NOT NULL,\
        \\"medium\" VARCHAR NOT NULL,\
        \\"program\" VARCHAR NOT NULL,\
        \\"interviewer_host\" VARCHAR NOT NULL,\
        \\"band_members\" VARCHAR NOT NULL,\
        \\"status\" VARCHAR NULL,\
        \\"notes\" VARCHAR NULL,\
        \\"created_at\" TIMESTAMP NOT NULL,\
        \\"updated_at\" TIMESTAMP NOT NULL,\
        \FOREIGN KEY(\"artist_party_id\") REFERENCES \"party\"(\"id\") ON DELETE CASCADE\
        \)"
        []

seedWhatsAppAdminMessage :: UTCTime -> T.Text -> T.Text -> ME.WhatsAppMessage
seedWhatsAppAdminMessage now externalId direction =
    ME.WhatsAppMessage
        { ME.whatsAppMessageExternalId = externalId
        , ME.whatsAppMessageSenderId = "+593999000111"
        , ME.whatsAppMessageSenderName = Just "Ada"
        , ME.whatsAppMessagePartyId = Nothing
        , ME.whatsAppMessageActorPartyId = Nothing
        , ME.whatsAppMessagePhoneE164 = Just "+593999000111"
        , ME.whatsAppMessageContactEmail = Nothing
        , ME.whatsAppMessageText = Just "Original message"
        , ME.whatsAppMessageDirection = direction
        , ME.whatsAppMessageAdExternalId = Nothing
        , ME.whatsAppMessageAdName = Nothing
        , ME.whatsAppMessageCampaignExternalId = Nothing
        , ME.whatsAppMessageCampaignName = Nothing
        , ME.whatsAppMessageMetadata = Nothing
        , ME.whatsAppMessageReplyStatus =
            if direction == "incoming" then "pending" else "sent"
        , ME.whatsAppMessageHoldReason = Nothing
        , ME.whatsAppMessageHoldRequiredFields = Nothing
        , ME.whatsAppMessageLastAttemptAt = Nothing
        , ME.whatsAppMessageAttemptCount = 0
        , ME.whatsAppMessageRepliedAt = Nothing
        , ME.whatsAppMessageReplyText = Nothing
        , ME.whatsAppMessageReplyError = Nothing
        , ME.whatsAppMessageDeliveryStatus =
            if direction == "incoming" then "received" else "sent"
        , ME.whatsAppMessageDeliveryUpdatedAt = Nothing
        , ME.whatsAppMessageDeliveryError = Nothing
        , ME.whatsAppMessageTransportPayload = Nothing
        , ME.whatsAppMessageStatusPayload = Nothing
        , ME.whatsAppMessageSource = Just "server_admin_spec_seed"
        , ME.whatsAppMessageResendOfMessageId = Nothing
        , ME.whatsAppMessageCreatedAt = now
        }

logsHandlersFor :: AuthedUser -> (Maybe Int -> AdminTestM [LogEntryDTO]) :<|> AdminTestM NoContent
logsHandlersFor user =
    case adminServer user of
        _seed
            :<|> _dropdowns
            :<|> _users
            :<|> _communications
            :<|> _artists
            :<|> logsRouter
            :<|> _activity
            :<|> _emailTest
            :<|> _brain
            :<|> _rag
            :<|> _social ->
                logsRouter

usersHandlersFor
    :: AuthedUser
    -> (Maybe Bool -> AdminTestM [UserAccountDTO])
        :<|> (UserAccountCreate -> AdminTestM UserAccountDTO)
        :<|> (Int64 -> AdminTestM UserAccountDTO :<|> (UserAccountUpdate -> AdminTestM UserAccountDTO))
usersHandlersFor user =
    case adminServer user of
        _seed
            :<|> _dropdowns
            :<|> usersRouter
            :<|> _communications
            :<|> _artists
            :<|> _logs
            :<|> _activity
            :<|> _emailTest
            :<|> _brain
            :<|> _rag
            :<|> _social ->
                usersRouter

dropdownsHandlersFor
    :: T.Text
    -> AuthedUser
    -> (Maybe Bool -> AdminTestM [DropdownOptionDTO])
        :<|> (DropdownOptionCreate -> AdminTestM DropdownOptionDTO)
        :<|> (T.Text -> DropdownOptionUpdate -> AdminTestM DropdownOptionDTO)
dropdownsHandlersFor category user =
    case adminServer user of
        _seed
            :<|> dropdownsRouter
            :<|> _users
            :<|> _communications
            :<|> _artists
            :<|> _logs
            :<|> _activity
            :<|> _emailTest
            :<|> _brain
            :<|> _rag
            :<|> _social ->
                dropdownsRouter category

artistsHandlersFor
    :: AuthedUser
    -> (AdminTestM [ArtistProfileDTO]
        :<|> (ArtistProfileUpsert -> AdminTestM ArtistProfileDTO))
        :<|> ((ArtistReleaseUpsert -> AdminTestM ArtistReleaseDTO)
              :<|> (Int64 -> ArtistReleaseUpsert -> AdminTestM ArtistReleaseDTO))
        :<|> (Int64 -> ConnectOnboardingLinkRequest -> AdminTestM ConnectOnboardingLinkResponse)
        :<|> (Int64 -> ConnectOnboardingLinkRequest -> AdminTestM ConnectOnboardingLinkResponse)
        :<|> (Int64
            -> ((Day -> AdminTestM [ArtistPromoSlotDTO])
            :<|> (ArtistPromoSlotUpsert -> AdminTestM ArtistPromoSlotDTO)
            :<|> (Int64 -> ArtistPromoSlotUpsert -> AdminTestM ArtistPromoSlotDTO)
            :<|> (Int64 -> AdminTestM NoContent)
            :<|> (Day -> AdminTestM ArtistPromoDayReportDTO)
            :<|> (Day
                -> AdminTestM
                    (Headers '[Header "Content-Disposition" T.Text] BL8.ByteString))))
artistsHandlersFor user =
    case adminServer user of
        _seed
            :<|> _dropdowns
            :<|> _users
            :<|> _communications
            :<|> artistsRouter
            :<|> _logs
            :<|> _activity
            :<|> _emailTest
            :<|> _brain
            :<|> _rag
            :<|> _social ->
                case artistsRouter of
                    profilesRouter
                        :<|> releasesRouter
                        :<|> connectRouter
                        :<|> connectByPartyRouter
                        :<|> promotionsRouter
                        :<|> _enrichmentRouter ->
                            profilesRouter
                                :<|> releasesRouter
                                :<|> connectRouter
                                :<|> connectByPartyRouter
                                :<|> promotionsRouter

enrichmentOverviewHandlerFor
    :: AuthedUser
    -> Maybe T.Text
    -> Maybe Int64
    -> AdminTestM ArtistEnrichmentOverviewDTO
enrichmentOverviewHandlerFor user =
    case adminServer user of
        _seed
            :<|> _dropdowns
            :<|> _users
            :<|> _communications
            :<|> artistsRouter
            :<|> _logs
            :<|> _activity
            :<|> _emailTest
            :<|> _brain
            :<|> _rag
            :<|> _social ->
                case artistsRouter of
                    _profiles
                        :<|> _releases
                        :<|> _connect
                        :<|> _connectByParty
                        :<|> _promotions
                        :<|> enrichmentRouter ->
                            case enrichmentRouter of
                                overviewHandler :<|> _rest -> overviewHandler

communicationsHandlersFor
    :: AuthedUser
    -> (Int64 -> Maybe Int -> AdminTestM UserCommunicationHistoryDTO)
        :<|> (Int64 -> AdminWhatsAppSendRequest -> AdminTestM AdminWhatsAppSendResponse)
        :<|> (Int64 -> AdminWhatsAppResendRequest -> AdminTestM AdminWhatsAppSendResponse)
        :<|> (AdminEmailBroadcastRequest -> AdminTestM AdminEmailBroadcastResponse)
communicationsHandlersFor user =
    case adminServer user of
        _seed
            :<|> _dropdowns
            :<|> _users
            :<|> communicationsRouter
            :<|> _artists
            :<|> _logs
            :<|> _activity
            :<|> _emailTest
            :<|> _brain
            :<|> _rag
            :<|> _social ->
                communicationsRouter

socialHandlersFor
    :: AuthedUser
    -> (SocialUnholdRequest -> AdminTestM Value)
        :<|> AdminTestM Value
        :<|> (Maybe T.Text -> Maybe Int -> AdminTestM Value)
        :<|> (Int64 -> SocialDeliveryDesignation -> AdminTestM Value)
domoCancelHandlerFor :: AuthedUser -> T.Text -> DomoQuoteCancelRequest -> AdminTestM Value
domoCancelHandlerFor user =
    case adminServer user of
        _seed
            :<|> _dropdowns
            :<|> _users
            :<|> _communications
            :<|> _artists
            :<|> _logs
            :<|> _activity
            :<|> _emailTest
            :<|> _brain
            :<|> _rag
            :<|> _social
            :<|> domoCancel
            :<|> _recordsIngestion ->
                domoCancel

socialHandlersFor user =
    case adminServer user of
        _seed
            :<|> _dropdowns
            :<|> _users
            :<|> _communications
            :<|> _artists
            :<|> _logs
            :<|> _activity
            :<|> _emailTest
            :<|> _brain
            :<|> _rag
            :<|> socialRouter
            :<|> _domo
            :<|> _recordsIngestion ->
                socialRouter
