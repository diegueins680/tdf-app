{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module TDF.WhatsApp.History
  ( WhatsAppContactSnapshot(..)
  , IncomingWhatsAppRecord(..)
  , OutgoingWhatsAppRecord(..)
  , WhatsAppDeliveryUpdate(..)
  , normalizeWhatsAppPhone
  , normalizeWhatsAppDeliveryStatus
  , phoneLookupAliases
  , cleanMaybeText
  , isWhatsAppTemplatePlaceholder
  , resolvePartyPhones
  , messageBelongsToParty
  , resolveWhatsAppContactSnapshot
  , recordIncomingWhatsAppMessage
  , receiveIncomingWhatsAppMessage
  , recordOutgoingWhatsAppMessage
  , applyWhatsAppDeliveryUpdate
  ) where

import           Control.Applicative ((<|>))
import           Data.Aeson (Value, encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import           Data.Char
  ( GeneralCategory(Format, LineSeparator, ParagraphSeparator)
  , generalCategory
  , isControl
  , isSpace
  )
import           Data.List (nub)
import           Data.Maybe (catMaybes, isJust, fromMaybe)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.Time (UTCTime, defaultTimeLocale, formatTime)
import           Database.Persist
import           Database.Persist.Sql (SqlPersistT, fromSqlKey)

import           TDF.Models
import qualified TDF.ModelsExtra as ME
import           TDF.WhatsApp.Client (SendTextResult(..))

-- Invariants:
-- 1. Every inbound/outbound WhatsApp attempt creates exactly one whatsapp_message row.
-- 2. Message content is immutable after insert; only delivery and reply summaries evolve.
-- 3. Every send/status transition writes an audit_log row to preserve the operator trail.

data WhatsAppContactSnapshot = WhatsAppContactSnapshot
  { wcsPartyId     :: Maybe PartyId
  , wcsDisplayName :: Maybe Text
  , wcsEmail       :: Maybe Text
  , wcsPhoneE164   :: Maybe Text
  } deriving (Show)

data IncomingWhatsAppRecord = IncomingWhatsAppRecord
  { iwrExternalId         :: Text
  , iwrSenderId           :: Text
  , iwrSenderName         :: Maybe Text
  , iwrText               :: Text
  , iwrAdExternalId       :: Maybe Text
  , iwrAdName             :: Maybe Text
  , iwrCampaignExternalId :: Maybe Text
  , iwrCampaignName       :: Maybe Text
  , iwrMetadata           :: Maybe Text
  , iwrTransportPayload   :: Maybe Text
  , iwrSource             :: Maybe Text
  } deriving (Show)

-- | True for the body stored for a template send, @[template name/language]@.
-- Template senders record this placeholder instead of the delivered text, so
-- it must never be sent to a recipient as a message.
isWhatsAppTemplatePlaceholder :: Text -> Bool
isWhatsAppTemplatePlaceholder rawBody =
  "[template " `T.isPrefixOf` body && "]" `T.isSuffixOf` body && not (T.any (== '\n') body)
  where
    body = T.strip rawBody

data OutgoingWhatsAppRecord = OutgoingWhatsAppRecord
  { owrRecipientPhone    :: Text
  , owrRecipientPartyId  :: Maybe PartyId
  , owrRecipientName     :: Maybe Text
  , owrRecipientEmail    :: Maybe Text
  , owrActorPartyId      :: Maybe PartyId
  , owrBody              :: Text
  , owrSource            :: Maybe Text
  , owrReplyToMessageId  :: Maybe (Key ME.WhatsAppMessage)
  , owrReplyToExternalId :: Maybe Text
  , owrResendOfMessageId :: Maybe (Key ME.WhatsAppMessage)
  , owrMetadata          :: Maybe Text
  } deriving (Show)

data WhatsAppDeliveryUpdate = WhatsAppDeliveryUpdate
  { wduExternalId    :: Text
  , wduStatus        :: Text
  , wduRecipientId   :: Maybe Text
  , wduOccurredAt    :: Maybe UTCTime
  , wduDeliveryError :: Maybe Text
  , wduStatusPayload :: Maybe Text
  } deriving (Show)

normalizeWhatsAppPhone :: Text -> Maybe Text
normalizeWhatsAppPhone raw =
  let trimmed = T.strip raw
      onlyDigits = T.filter isAsciiDigit trimmed
      digitCount = T.length onlyDigits
      plusCount = T.count "+" trimmed
      plusIndex = T.findIndex (== '+') trimmed
      firstDigitIndex = T.findIndex isAsciiDigit trimmed
      allowedPhoneChar ch =
        isAsciiDigit ch || ch == ' ' || ch `elem` ("+-()." :: String)
      hasUnsafeWhitespace =
        T.any (\ch -> isControl ch || (isSpace ch && ch /= ' ')) raw
      hasInvalidChars = T.any (not . allowedPhoneChar) trimmed
      plusIsValid =
        case plusIndex of
          Nothing -> True
          Just idx ->
            case firstDigitIndex of
              Nothing -> False
              Just digitIdx -> plusCount == 1 && idx == 0 && digitIdx == 1
  in
    if T.null onlyDigits
        || digitCount < 8
        || digitCount > 15
        || hasUnsafeWhitespace
        || hasInvalidChars
        || not plusIsValid
      then Nothing
      else Just ("+" <> onlyDigits)

isAsciiDigit :: Char -> Bool
isAsciiDigit ch = ch >= '0' && ch <= '9'

resolveWhatsAppContactSnapshot
  :: Maybe PartyId
  -> Maybe Text
  -> SqlPersistT IO WhatsAppContactSnapshot
resolveWhatsAppContactSnapshot mPartyId mPhone = do
  let normalizedPhone = mPhone >>= normalizeWhatsAppPhone
  mParty <- case mPartyId of
    Just partyId -> getEntity partyId
    Nothing ->
      case normalizedPhone of
        Nothing -> pure Nothing
        Just phoneVal ->
          let aliases = phoneLookupAliases phoneVal
          in if null aliases
               then pure Nothing
               else selectUniquePartyByPhoneAliases aliases
  let displayNameVal =
        case mParty of
          Nothing -> Nothing
          Just ent -> cleanMaybeText (Just (partyDisplayName (entityVal ent)))
      emailVal =
        case mParty of
          Nothing -> Nothing
          Just ent -> cleanMaybeText (partyPrimaryEmail (entityVal ent))
      storedPhone =
        case mParty of
          Nothing -> Nothing
          Just ent ->
            normalizeWhatsAppPhone =<<
              (cleanMaybeText (partyWhatsapp (entityVal ent))
                <|> cleanMaybeText (partyPrimaryPhone (entityVal ent)))
  pure WhatsAppContactSnapshot
    { wcsPartyId = entityKey <$> mParty
    , wcsDisplayName = displayNameVal
    , wcsEmail = emailVal
    , wcsPhoneE164 = normalizedPhone <|> storedPhone
    }

recordIncomingWhatsAppMessage
  :: UTCTime
  -> IncomingWhatsAppRecord
  -> SqlPersistT IO (Entity ME.WhatsAppMessage)
recordIncomingWhatsAppMessage now record = snd <$> receiveIncomingWhatsAppMessage now record

-- | Like 'recordIncomingWhatsAppMessage', and also says whether this call
-- stored the message (True) or found it already stored (False). Providers
-- deliver a message more than once; whatever a message asks for is done by the
-- call that stored it.
receiveIncomingWhatsAppMessage
  :: UTCTime
  -> IncomingWhatsAppRecord
  -> SqlPersistT IO (Bool, Entity ME.WhatsAppMessage)
receiveIncomingWhatsAppMessage now IncomingWhatsAppRecord{..} = do
  snapshot <- resolveWhatsAppContactSnapshot Nothing (Just iwrSenderId)
  let senderId = nonEmptyOr "unknown" iwrSenderId
  externalId <-
    maybe
      (allocateGeneratedWhatsAppExternalId (generatedIncomingWhatsAppExternalIdBase senderId now))
      pure
      (normalizeStoredWhatsAppExternalId iwrExternalId)
  let
      senderName = cleanMaybeText iwrSenderName <|> wcsDisplayName snapshot
      bodyVal = cleanMaybeText (Just iwrText)
      metadataVal = cleanMaybeText iwrMetadata
      payloadVal = cleanMaybeText iwrTransportPayload
      sourceVal = cleanMaybeText iwrSource <|> Just "webhook_inbound"
  mExisting <- getBy (ME.UniqueWhatsAppMessage externalId)
  case mExisting of
    Just (Entity key existing) -> do
      -- Duplicate webhook deliveries may enrich contact identity, but must not
      -- rewrite the immutable inbound message payload captured on first insert.
      let updates = catMaybes
            [ if isBlankMaybe (ME.whatsAppMessageSenderName existing)
                then setOptionalFieldUpdate ME.WhatsAppMessageSenderName senderName
                else Nothing
            , if isBlankMaybe (ME.whatsAppMessagePhoneE164 existing)
                then setOptionalFieldUpdate ME.WhatsAppMessagePhoneE164 (wcsPhoneE164 snapshot)
                else Nothing
            , if isBlankMaybe (ME.whatsAppMessageContactEmail existing)
                then setOptionalFieldUpdate ME.WhatsAppMessageContactEmail (wcsEmail snapshot)
                else Nothing
            , if isNothingMaybe (ME.whatsAppMessagePartyId existing)
                then setOptionalFieldUpdate ME.WhatsAppMessagePartyId (wcsPartyId snapshot)
                else Nothing
            ]
      if null updates
        then pure ()
        else update key updates
      (,) False <$> getJustEntity key
    Nothing -> do
      key <- insert ME.WhatsAppMessage
        { ME.whatsAppMessageExternalId = externalId
        , ME.whatsAppMessageSenderId = senderId
        , ME.whatsAppMessageSenderName = senderName
        , ME.whatsAppMessagePartyId = wcsPartyId snapshot
        , ME.whatsAppMessageActorPartyId = Nothing
        , ME.whatsAppMessagePhoneE164 = wcsPhoneE164 snapshot
        , ME.whatsAppMessageContactEmail = wcsEmail snapshot
        , ME.whatsAppMessageText = bodyVal
        , ME.whatsAppMessageDirection = "incoming"
        , ME.whatsAppMessageAdExternalId = cleanMaybeText iwrAdExternalId
        , ME.whatsAppMessageAdName = cleanMaybeText iwrAdName
        , ME.whatsAppMessageCampaignExternalId = cleanMaybeText iwrCampaignExternalId
        , ME.whatsAppMessageCampaignName = cleanMaybeText iwrCampaignName
        , ME.whatsAppMessageMetadata = metadataVal
        , ME.whatsAppMessageReplyStatus = "pending"
        , ME.whatsAppMessageHoldReason = Nothing
        , ME.whatsAppMessageHoldRequiredFields = Nothing
        , ME.whatsAppMessageLastAttemptAt = Nothing
        , ME.whatsAppMessageAttemptCount = 0
        , ME.whatsAppMessageRepliedAt = Nothing
        , ME.whatsAppMessageReplyText = Nothing
        , ME.whatsAppMessageReplyError = Nothing
        , ME.whatsAppMessageDeliveryStatus = "received"
        , ME.whatsAppMessageDeliveryUpdatedAt = Just now
        , ME.whatsAppMessageDeliveryError = Nothing
        , ME.whatsAppMessageTransportPayload = payloadVal
        , ME.whatsAppMessageStatusPayload = Nothing
        , ME.whatsAppMessageSource = sourceVal
        , ME.whatsAppMessageResendOfMessageId = Nothing
        , ME.whatsAppMessageCreatedAt = now
        }
      entity <- getJustEntity key
      writeAuditEntry now Nothing "whatsapp_message" key "received" $
        object
          [ "direction" .= ("incoming" :: Text)
          , "phoneE164" .= wcsPhoneE164 snapshot
          , "source" .= sourceVal
          ]
      pure (True, entity)

recordOutgoingWhatsAppMessage
  :: UTCTime
  -> OutgoingWhatsAppRecord
  -> Either Text SendTextResult
  -> SqlPersistT IO (Entity ME.WhatsAppMessage)
recordOutgoingWhatsAppMessage now OutgoingWhatsAppRecord{..} sendResult = do
  snapshot <- resolveWhatsAppContactSnapshot owrRecipientPartyId (Just owrRecipientPhone)
  let recipientPhoneE164 = normalizeWhatsAppPhone owrRecipientPhone <|> wcsPhoneE164 snapshot
      recipientPhone = fromMaybe "unknown" recipientPhoneE164
      fallbackExternalId = generatedWhatsAppExternalIdBase recipientPhone now
      providedExternalId = case sendResult of
        Left _ -> Nothing
        Right resp -> sendTextMessageId resp >>= normalizeStoredWhatsAppExternalId
      missingProviderMessageId =
        case sendResult of
          Right _ -> providedExternalId == Nothing
          Left _ -> False
  externalId <- maybe (allocateGeneratedWhatsAppExternalId fallbackExternalId) pure providedExternalId
  let
      isFailure =
        case sendResult of
          Left _ -> True
          Right _ -> missingProviderMessageId
      deliveryStatus = if isFailure then "failed" else "sent"
      deliveryError =
        case sendResult of
          Left err -> cleanMaybeText (Just err)
          Right _ | missingProviderMessageId ->
            Just "WhatsApp provider response did not include a usable message id"
          Right _ -> Nothing
      transportPayload =
        case sendResult of
          Left _ -> Nothing
          Right resp -> Just (encodeValueText (sendTextPayload resp))
      senderName = cleanMaybeText owrRecipientName <|> wcsDisplayName snapshot
      contactEmail = cleanMaybeText owrRecipientEmail <|> wcsEmail snapshot
      partyId = owrRecipientPartyId <|> wcsPartyId snapshot
      sourceVal = cleanMaybeText owrSource
      bodyVal = cleanMaybeText (Just owrBody)
      hasReplyTarget = isJust owrReplyToMessageId || isJust (cleanMaybeText owrReplyToExternalId)
      messageKind
        | isJust owrResendOfMessageId = "resend"
        | hasReplyTarget = "reply"
        | otherwise = "notify"
      auditAction = messageKind <> if isFailure then "_failed" else "_sent"
  key <- insert ME.WhatsAppMessage
    { ME.whatsAppMessageExternalId = externalId
    , ME.whatsAppMessageSenderId = recipientPhone
    , ME.whatsAppMessageSenderName = senderName
    , ME.whatsAppMessagePartyId = partyId
    , ME.whatsAppMessageActorPartyId = owrActorPartyId
    , ME.whatsAppMessagePhoneE164 = recipientPhoneE164
    , ME.whatsAppMessageContactEmail = contactEmail
    , ME.whatsAppMessageText = bodyVal
    , ME.whatsAppMessageDirection = "outgoing"
    , ME.whatsAppMessageAdExternalId = Nothing
    , ME.whatsAppMessageAdName = Nothing
    , ME.whatsAppMessageCampaignExternalId = Nothing
    , ME.whatsAppMessageCampaignName = Nothing
    , ME.whatsAppMessageMetadata = cleanMaybeText owrMetadata
    , ME.whatsAppMessageReplyStatus = if isFailure then "error" else "sent"
    , ME.whatsAppMessageHoldReason = Nothing
    , ME.whatsAppMessageHoldRequiredFields = Nothing
    , ME.whatsAppMessageLastAttemptAt = Just now
    , ME.whatsAppMessageAttemptCount = 1
    , ME.whatsAppMessageRepliedAt = Nothing
    , ME.whatsAppMessageReplyText = Nothing
    , ME.whatsAppMessageReplyError = Nothing
    , ME.whatsAppMessageDeliveryStatus = deliveryStatus
    , ME.whatsAppMessageDeliveryUpdatedAt = Just now
    , ME.whatsAppMessageDeliveryError = deliveryError
    , ME.whatsAppMessageTransportPayload = transportPayload
    , ME.whatsAppMessageStatusPayload = Nothing
    , ME.whatsAppMessageSource = sourceVal
    , ME.whatsAppMessageResendOfMessageId = owrResendOfMessageId
    , ME.whatsAppMessageCreatedAt = now
    }
  applyReplyOutcome now bodyVal sendResult owrReplyToMessageId (cleanMaybeText owrReplyToExternalId)
  entity <- getJustEntity key
  writeAuditEntry now owrActorPartyId "whatsapp_message" key auditAction $
    object
      [ "direction" .= ("outgoing" :: Text)
      , "source" .= sourceVal
      , "deliveryStatus" .= deliveryStatus
      , "phoneE164" .= recipientPhone
      , "replyToMessageId" .= fmap (T.pack . show . fromSqlKey) owrReplyToMessageId
      , "resendOfMessageId" .= fmap (T.pack . show . fromSqlKey) owrResendOfMessageId
      ]
  pure entity

generatedWhatsAppExternalIdBase :: Text -> UTCTime -> Text
generatedWhatsAppExternalIdBase recipientPhone now =
  safeBase <> "-out-" <> T.pack (formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now)
  where
    safeBase = fromMaybe "unknown" (normalizeWhatsAppPhone recipientPhone)

generatedIncomingWhatsAppExternalIdBase :: Text -> UTCTime -> Text
generatedIncomingWhatsAppExternalIdBase senderId now =
  safeBase <> "-in-" <> T.pack (formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now)
  where
    safeBase = fromMaybe "unknown" (normalizeWhatsAppPhone senderId)

normalizeStoredWhatsAppExternalId :: Text -> Maybe Text
normalizeStoredWhatsAppExternalId raw =
  let externalId = T.strip raw
  in if T.null externalId
        || T.length externalId > 512
        || T.any isUnsafeStoredWhatsAppExternalIdChar externalId
       then Nothing
       else Just externalId

isUnsafeStoredWhatsAppExternalIdChar :: Char -> Bool
isUnsafeStoredWhatsAppExternalIdChar ch =
  isSpace ch
    || isControl ch
    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

normalizeWhatsAppDeliveryStatus :: Text -> Text
normalizeWhatsAppDeliveryStatus raw =
  let status = T.toLower (T.strip raw)
  in if T.null status
        || T.length status > maxWhatsAppDeliveryStatusChars
        || T.any (not . isWhatsAppDeliveryStatusChar) status
       then "unknown"
       else status

maxWhatsAppDeliveryStatusChars :: Int
maxWhatsAppDeliveryStatusChars = 64

isWhatsAppDeliveryStatusChar :: Char -> Bool
isWhatsAppDeliveryStatusChar ch =
  isAsciiLower ch || isAsciiDigit ch || ch == '_' || ch == '-'

isAsciiLower :: Char -> Bool
isAsciiLower ch = ch >= 'a' && ch <= 'z'

allocateGeneratedWhatsAppExternalId :: Text -> SqlPersistT IO Text
allocateGeneratedWhatsAppExternalId baseExternalId = go (0 :: Int)
  where
    go suffix = do
      let candidate =
            if suffix == 0
              then baseExternalId
              else baseExternalId <> "-" <> T.pack (show (suffix + 1))
      mExisting <- getBy (ME.UniqueWhatsAppMessage candidate)
      case mExisting of
        Nothing -> pure candidate
        Just _ -> go (suffix + 1)

applyWhatsAppDeliveryUpdate
  :: UTCTime
  -> WhatsAppDeliveryUpdate
  -> SqlPersistT IO (Maybe (Entity ME.WhatsAppMessage))
applyWhatsAppDeliveryUpdate now WhatsAppDeliveryUpdate{..} = do
  let mExternalId = normalizeStoredWhatsAppExternalId wduExternalId
      statusVal = normalizeWhatsAppDeliveryStatus wduStatus
      updateTs = wduOccurredAt <|> Just now
  case mExternalId of
    Nothing -> pure Nothing
    Just externalId -> do
      mRow <- getBy (ME.UniqueWhatsAppMessage externalId)
      case mRow of
        Nothing -> pure Nothing
        Just (Entity key row) -> do
          snapshot <- resolveWhatsAppContactSnapshot (ME.whatsAppMessagePartyId row) wduRecipientId
          let recipientPhone = (wduRecipientId >>= normalizeWhatsAppPhone) <|> wcsPhoneE164 snapshot
              updates = catMaybes
                [ Just (ME.WhatsAppMessageDeliveryStatus =. statusVal)
                , Just (ME.WhatsAppMessageDeliveryUpdatedAt =. updateTs)
                , Just (ME.WhatsAppMessageDeliveryError =. cleanMaybeText wduDeliveryError)
                , setOptionalFieldUpdate ME.WhatsAppMessageStatusPayload (cleanMaybeText wduStatusPayload)
                , if isNothingMaybe (ME.whatsAppMessagePartyId row)
                    then setOptionalFieldUpdate ME.WhatsAppMessagePartyId (wcsPartyId snapshot)
                    else Nothing
                , if isBlankMaybe (ME.whatsAppMessagePhoneE164 row)
                    then setOptionalFieldUpdate ME.WhatsAppMessagePhoneE164 recipientPhone
                    else Nothing
                , if isBlankMaybe (ME.whatsAppMessageContactEmail row)
                    then setOptionalFieldUpdate ME.WhatsAppMessageContactEmail (wcsEmail snapshot)
                    else Nothing
                , if isBlankMaybe (ME.whatsAppMessageSenderName row)
                    then setOptionalFieldUpdate ME.WhatsAppMessageSenderName (wcsDisplayName snapshot)
                    else Nothing
                ]
          update key updates
          entity <- getJustEntity key
          writeAuditEntry now Nothing "whatsapp_message" key "delivery_status_updated" $
            object
              [ "deliveryStatus" .= statusVal
              , "deliveryUpdatedAt" .= updateTs
              , "deliveryError" .= cleanMaybeText wduDeliveryError
              ]
          pure (Just entity)

applyReplyOutcome
  :: UTCTime
  -> Maybe Text
  -> Either Text SendTextResult
  -> Maybe (Key ME.WhatsAppMessage)
  -> Maybe Text
  -> SqlPersistT IO ()
applyReplyOutcome now bodyVal sendResult mReplyToKey mReplyToExternalId =
  case mReplyToKey of
    Just replyKey -> do
      mReplyTarget <- get replyKey
      case mReplyTarget of
        Just replyTarget
          | ME.whatsAppMessageDirection replyTarget == "incoming" ->
              update replyKey (replyUpdates sendResult bodyVal now)
        _ -> pure ()
    Nothing ->
      case mReplyToExternalId of
        Nothing -> pure ()
        Just extId ->
          updateWhere
            [ ME.WhatsAppMessageExternalId ==. extId
            , ME.WhatsAppMessageDirection ==. "incoming"
            ]
            (replyUpdates sendResult bodyVal now)

replyUpdates
  :: Either Text SendTextResult
  -> Maybe Text
  -> UTCTime
  -> [Update ME.WhatsAppMessage]
replyUpdates sendResult bodyVal now =
  case sendResult of
    Left err ->
      [ ME.WhatsAppMessageReplyStatus =. "error"
      , ME.WhatsAppMessageReplyError =. cleanMaybeText (Just err)
      , ME.WhatsAppMessageLastAttemptAt =. Just now
      ]
    Right _ ->
      [ ME.WhatsAppMessageReplyStatus =. "sent"
      , ME.WhatsAppMessageRepliedAt =. Just now
      , ME.WhatsAppMessageReplyText =. bodyVal
      , ME.WhatsAppMessageReplyError =. Nothing
      , ME.WhatsAppMessageLastAttemptAt =. Just now
      ]

writeAuditEntry
  :: UTCTime
  -> Maybe PartyId
  -> Text
  -> Key ME.WhatsAppMessage
  -> Text
  -> Value
  -> SqlPersistT IO ()
writeAuditEntry now actorId entity key action diffValue =
  insert_ AuditLog
    { auditLogActorId = actorId
    , auditLogEntity = entity
    , auditLogEntityId = T.pack (show (fromSqlKey key))
    , auditLogAction = action
    , auditLogDiff = Just (encodeValueText diffValue)
    , auditLogCreatedAt = now
    }

phoneLookupAliases :: Text -> [Text]
phoneLookupAliases phoneVal =
  nub
    [ phoneVal
    , T.dropWhile (== '+') phoneVal
    ]

cleanMaybeText :: Maybe Text -> Maybe Text
cleanMaybeText Nothing = Nothing
cleanMaybeText (Just raw) =
  let trimmed = T.strip raw
  in if T.null trimmed then Nothing else Just trimmed

resolvePartyPhones :: Party -> [Text]
resolvePartyPhones party =
  nub (catMaybes
    [ partyWhatsapp party >>= normalizeWhatsAppPhone
    , partyPrimaryPhone party >>= normalizeWhatsAppPhone
    ])

messageBelongsToParty :: PartyId -> [Text] -> ME.WhatsAppMessage -> Bool
messageBelongsToParty partyKey phones msg =
  ME.whatsAppMessagePartyId msg == Just partyKey
    || maybe False (`elem` phones) (ME.whatsAppMessagePhoneE164 msg)
    || ME.whatsAppMessageSenderId msg `elem` concatMap phoneLookupAliases phones

selectUniquePartyByPhoneAliases :: [Text] -> SqlPersistT IO (Maybe (Entity Party))
selectUniquePartyByPhoneAliases aliases = do
  parties <-
    selectList
      ([PartyWhatsapp <-. map Just aliases] ||. [PartyPrimaryPhone <-. map Just aliases])
      [Asc PartyId, LimitTo 2]
  case parties of
    [party] -> pure (Just party)
    _ -> pure Nothing

setOptionalFieldUpdate :: PersistField typ => EntityField record (Maybe typ) -> Maybe typ -> Maybe (Update record)
setOptionalFieldUpdate field = fmap (\value -> field =. Just value)

encodeValueText :: Value -> Text
encodeValueText = TE.decodeUtf8 . BL.toStrict . encode

isBlankMaybe :: Maybe Text -> Bool
isBlankMaybe = maybe True T.null . cleanMaybeText

isNothingMaybe :: Maybe a -> Bool
isNothingMaybe Nothing = True
isNothingMaybe (Just _) = False

nonEmptyOr :: Text -> Text -> Text
nonEmptyOr fallback raw =
  case cleanMaybeText (Just raw) of
    Just value -> value
    Nothing -> fallback
