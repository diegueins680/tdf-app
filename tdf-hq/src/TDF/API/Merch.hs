{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeOperators #-}

module TDF.API.Merch where

import           Data.Aeson (FromJSON(..), ToJSON(..), Options(..), Value, genericParseJSON, genericToJSON)
import           Data.Char (toLower)
import           Data.Int (Int64)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time (UTCTime)
import           Data.UUID (UUID)
import           GHC.Generics (Generic)
import           Servant
import           Servant.Multipart
  ( FileData, FromMultipart(..), Input(..), MultipartData(..), MultipartForm
  , Tmp, fdInputName
  )
import           Text.Read (readMaybe)

import           TDF.API.Types (DatafastCheckoutDTO, PaypalCreateDTO, strictObjectOptions)
import           TDF.Commerce.DatafastBuyer (DatafastCheckoutRequest)
import           TDF.Commerce.DatafastClientIP (DatafastClientRequest)

merchOptions :: Int -> Options
merchOptions prefixLength = strictObjectOptions
  { fieldLabelModifier = lowerFirst . drop prefixLength
  }
  where
    lowerFirst [] = []
    lowerFirst (first:rest) = toLower first : rest

data MerchStoreApplicationRequest = MerchStoreApplicationRequest
  { msaProfileId       :: UUID
  , msaSlug            :: Text
  , msaDisplayName     :: Text
  , msaDescription     :: Maybe Text
  , msaApplicationNote :: Text
  } deriving (Show, Generic)
instance FromJSON MerchStoreApplicationRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchStoreApplicationRequest where toJSON = genericToJSON (merchOptions 3)

data MerchStoreUpdateRequest = MerchStoreUpdateRequest
  { msuDisplayName   :: Text
  , msuDescription   :: Maybe Text
  , msuCoverImageUrl :: Maybe Text
  , msuLogoImageUrl  :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchStoreUpdateRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchStoreUpdateRequest where toJSON = genericToJSON (merchOptions 3)

data MerchStoreReviewRequest = MerchStoreReviewRequest
  { msrDecision        :: Text
  , msrReviewerNotes   :: Text
  , msrCommissionBps   :: Maybe Int
  , msrCommissionReason :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchStoreReviewRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchStoreReviewRequest where toJSON = genericToJSON (merchOptions 3)

-- | Staff issues a single-use merchant invitation (MKT-BRAND-INVITE-001).
-- The pilot commission and its length travel together or not at all.
data MerchMerchantInvitationCreateRequest = MerchMerchantInvitationCreateRequest
  { mmcInviteeLabel       :: Text
  , mmcExpiresInDays      :: Maybe Int
  , mmcPilotCommissionBps :: Maybe Int
  , mmcPilotDays          :: Maybe Int
  } deriving (Show, Generic)
instance FromJSON MerchMerchantInvitationCreateRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchMerchantInvitationCreateRequest where toJSON = genericToJSON (merchOptions 3)

data MerchMerchantInvitationRedeemRequest = MerchMerchantInvitationRedeemRequest
  { mmrToken :: Text
  } deriving (Show, Generic)
instance FromJSON MerchMerchantInvitationRedeemRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchMerchantInvitationRedeemRequest where toJSON = genericToJSON (merchOptions 3)

data MerchMemberPermissions = MerchMemberPermissions
  { mmpCatalog     :: Bool
  , mmpStock       :: Bool
  , mmpOrders      :: Bool
  , mmpFulfillment :: Bool
  , mmpFinance     :: Bool
  , mmpSettings    :: Bool
  } deriving (Show, Generic)
instance FromJSON MerchMemberPermissions where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchMemberPermissions where toJSON = genericToJSON (merchOptions 3)

data MerchMemberInviteRequest = MerchMemberInviteRequest
  { mmiPartyId    :: Int64
  , mmiPermissions :: MerchMemberPermissions
  } deriving (Show, Generic)
instance FromJSON MerchMemberInviteRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchMemberInviteRequest where toJSON = genericToJSON (merchOptions 3)

data MerchMemberUpdateRequest = MerchMemberUpdateRequest
  { mmuStatus      :: Text
  , mmuPermissions :: Maybe MerchMemberPermissions
  , mmuReason      :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchMemberUpdateRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchMemberUpdateRequest where toJSON = genericToJSON (merchOptions 3)

data MerchPolicyRequest = MerchPolicyRequest
  { mprShippingPolicy :: Text
  , mprReturnPolicy   :: Text
  , mprPreorderPolicy :: Maybe Text
  , mprSupportEmail   :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchPolicyRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchPolicyRequest where toJSON = genericToJSON (merchOptions 3)

data MerchShippingZoneRequest = MerchShippingZoneRequest
  { mszName                 :: Text
  , mszCountryCode          :: Text
  , mszSubdivisionCodes     :: [Text]
  , mszDeliveryMethod       :: Text
  , mszRateMinor            :: Int64
  , mszFreeShippingMinMinor :: Maybe Int64
  , mszEstimatedMinDays     :: Maybe Int
  , mszEstimatedMaxDays     :: Maybe Int
  , mszActive               :: Bool
  } deriving (Show, Generic)
instance FromJSON MerchShippingZoneRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchShippingZoneRequest where toJSON = genericToJSON (merchOptions 3)

data MerchVariantRequest = MerchVariantRequest
  { mvrId             :: Maybe UUID
  , mvrSku            :: Text
  , mvrName           :: Text
  , mvrOptionValues   :: Value
  , mvrPriceMinor     :: Int64
  , mvrCompareAtPriceMinor :: Maybe Int64
  , mvrCurrency       :: Text
  , mvrWeightGrams    :: Int
  , mvrCustomsDescription :: Maybe Text
  , mvrStockMode      :: Text
  , mvrStockOnHand    :: Int
  , mvrReorderThreshold :: Int
  , mvrActive         :: Bool
  } deriving (Show, Generic)
instance FromJSON MerchVariantRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchVariantRequest where toJSON = genericToJSON (merchOptions 3)

data MerchProductRequest = MerchProductRequest
  { mpuSlug             :: Text
  , mpuName             :: Text
  , mpuDescription      :: Text
  , mpuCategory         :: Text
  , mpuVisibility       :: Text
  , mpuAvailabilityMode :: Text
  , mpuPreorderReleaseAt :: Maybe Text
  , mpuPublishAt        :: Maybe Text
  , mpuUnpublishAt      :: Maybe Text
  , mpuBuyerLimit       :: Maybe Int
  , mpuPolicyId         :: Maybe UUID
  , mpuLeadTimeDays     :: Maybe Int
  , mpuVariants         :: [MerchVariantRequest]
  } deriving (Show, Generic)
instance FromJSON MerchProductRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchProductRequest where toJSON = genericToJSON (merchOptions 3)

data MerchStockRequest = MerchStockRequest
  { msqStockOnHand     :: Int
  , msqReorderThreshold :: Int
  , msqActive          :: Bool
  , msqVersion         :: Int64
  } deriving (Show, Generic)
instance FromJSON MerchStockRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchStockRequest where toJSON = genericToJSON (merchOptions 3)

data MerchStatusRequest = MerchStatusRequest
  { mstStatus :: Text
  , mstReason :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchStatusRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchStatusRequest where toJSON = genericToJSON (merchOptions 3)

data MerchCartCreateRequest = MerchCartCreateRequest
  { mccStoreSlug :: Text
  } deriving (Show, Generic)
instance FromJSON MerchCartCreateRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchCartCreateRequest where toJSON = genericToJSON (merchOptions 3)

data MerchCartItemRequest = MerchCartItemRequest
  { mciVariantId :: UUID
  , mciQuantity  :: Int
  } deriving (Show, Generic)
instance FromJSON MerchCartItemRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchCartItemRequest where toJSON = genericToJSON (merchOptions 3)

data MerchRecipientRequest = MerchRecipientRequest
  { mrrName         :: Text
  , mrrEmail        :: Text
  , mrrPhone        :: Maybe Text
  , mrrCountryCode  :: Text
  , mrrSubdivision  :: Maybe Text
  , mrrCity         :: Text
  , mrrAddressLine1 :: Text
  , mrrAddressLine2 :: Maybe Text
  , mrrPostalCode   :: Maybe Text
  , mrrDeliveryNote :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchRecipientRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchRecipientRequest where toJSON = genericToJSON (merchOptions 3)

data MerchCheckoutRequest = MerchCheckoutRequest
  { mcoRecipient      :: MerchRecipientRequest
  , mcoShippingZoneId :: UUID
  , mcoCreateAccount  :: Maybe Bool
  , mcoLocale         :: Maybe Text
  , mcoDiscountCode   :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchCheckoutRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchCheckoutRequest where toJSON = genericToJSON (merchOptions 3)

-- | MKT-MERCH-DISCOUNT-001. Terms are fixed at creation.
data MerchDiscountCodeRequest = MerchDiscountCodeRequest
  { mdcCode             :: Text
  , mdcKind             :: Text
  , mdcPercentBps       :: Maybe Int
  , mdcAmountMinor      :: Maybe Int64
  , mdcStartsAt         :: Maybe UTCTime
  , mdcEndsAt           :: Maybe UTCTime
  , mdcMaxRedemptions   :: Maybe Int
  , mdcMinSubtotalMinor :: Maybe Int64
  } deriving (Show, Generic)
instance FromJSON MerchDiscountCodeRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchDiscountCodeRequest where toJSON = genericToJSON (merchOptions 3)

newtype MerchDiscountCodeStateRequest = MerchDiscountCodeStateRequest
  { mdsActive :: Bool
  } deriving (Show, Generic)
instance FromJSON MerchDiscountCodeStateRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchDiscountCodeStateRequest where toJSON = genericToJSON (merchOptions 3)

-- | MKT-MERCH-PAYOUT-001. Who invoices the buyer and which account TDF pays.
data MerchPayoutProfileRequest = MerchPayoutProfileRequest
  { mppTaxRegime :: Text
  , mppTaxId :: Text
  , mppLegalName :: Text
  , mppBankName :: Text
  , mppAccountType :: Text
  , mppAccountNumber :: Text
  , mppAccountHolderName :: Text
  , mppAccountHolderId :: Text
  , mppSellerOfRecordAccepted :: Bool
  } deriving (Show, Generic)
instance FromJSON MerchPayoutProfileRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchPayoutProfileRequest where toJSON = genericToJSON (merchOptions 3)

-- | MKT-MERCH-TRANSFER-001. The reference of the transfer the buyer made.
newtype MerchBankTransferEvidenceRequest = MerchBankTransferEvidenceRequest
  { mbeCustomerReference :: Text
  } deriving (Show, Generic)
instance FromJSON MerchBankTransferEvidenceRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchBankTransferEvidenceRequest where toJSON = genericToJSON (merchOptions 3)

-- | MKT-MERCH-TRANSFER-001. Staff decision on a reported transfer.
data MerchBankTransferReviewRequest = MerchBankTransferReviewRequest
  { mbrAction :: Text
  , mbrNotes :: Text
  } deriving (Show, Generic)
instance FromJSON MerchBankTransferReviewRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchBankTransferReviewRequest where toJSON = genericToJSON (merchOptions 3)

-- | MKT-MERCH-FEE-001. The processor's cost of one paid store order, read by
-- staff from the provider's statement. 'mpfEvidenceReference' names where it
-- was read (statement or batch reference).
data MerchProcessorFeeRequest = MerchProcessorFeeRequest
  { mpfAmountMinor       :: Int64
  , mpfEvidenceReference :: Text
  , mpfNote              :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchProcessorFeeRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchProcessorFeeRequest where toJSON = genericToJSON (merchOptions 3)

-- | MKT-MERCH-REFUND-EXEC-001. A refund identifier staff found in the
-- provider's panel for a refund whose outcome is unknown. A candidate to read
-- back, never proof.
newtype MerchRefundProviderReferenceRequest = MerchRefundProviderReferenceRequest
  { mrpProviderRefundId :: Text
  } deriving (Show, Generic)
instance FromJSON MerchRefundProviderReferenceRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchRefundProviderReferenceRequest where toJSON = genericToJSON (merchOptions 3)

-- | MKT-MERCH-REFUND-EXEC-001. The receipt of a refund made outside TDF.
data MerchRefundEvidenceForm = MerchRefundEvidenceForm
  { mrefFile              :: FileData Tmp
  , mrefRefundedAt        :: Text
  , mrefExternalReference :: Text
  , mrefNotes             :: Maybe Text
  }

instance FromMultipart Tmp MerchRefundEvidenceForm where
  fromMultipart multipart = do
    case [name | Input name _ <- inputs multipart, name `notElem` ["refundedAt","externalReference","notes"]] of
      name:_ -> Left ("Unexpected field: " <> T.unpack name)
      [] -> Right ()
    file <- case files multipart of
      [single] | fdInputName single == "file" -> Right single
      [] -> Left "Missing file field: file"
      _ -> Left "Exactly one file field named file is accepted"
    refundedAt <- one "refundedAt" >>= maybe (Left "Missing field: refundedAt") Right
    externalReference <- one "externalReference" >>= maybe (Left "Missing field: externalReference") Right
    notes <- one "notes"
    if T.null (T.strip refundedAt) || T.length refundedAt > 80
      then Left "refundedAt must contain 1 to 80 characters"
      else if T.length (T.strip externalReference) < 3 || T.length (T.strip externalReference) > 160
        then Left "externalReference must contain 3 to 160 characters"
        else if maybe False (\value -> T.length value < 3 || T.length value > 2000) (T.strip <$> notes)
          then Left "notes must contain 3 to 2000 characters when provided"
          else Right MerchRefundEvidenceForm
            { mrefFile = file
            , mrefRefundedAt = T.strip refundedAt
            , mrefExternalReference = T.strip externalReference
            , mrefNotes = T.strip <$> notes
            }
    where
      one field = case [value | Input name value <- inputs multipart, name == field] of
        [] -> Right Nothing
        [value] -> Right (Just value)
        _ -> Left ("Duplicate field: " <> T.unpack field)

-- | MKT-MERCH-FEE-001 and MKT-MERCH-REFUND-EXEC-001, strict administrators
-- only. Mounted at the end of 'MerchProtectedAPI'.
type MerchRefundExecutionAPI =
       "admin" :> "orders" :> Capture "orderId" UUID :> "processor-fee"
         :> ReqBody '[JSON] MerchProcessorFeeRequest :> Post '[JSON] Value
  :<|> "admin" :> "refunds" :> Capture "refundId" UUID :> "execute" :> Post '[JSON] Value
  :<|> "admin" :> "refunds" :> Capture "refundId" UUID :> "reconcile" :> Post '[JSON] Value
  :<|> "admin" :> "refunds" :> Capture "refundId" UUID :> "provider-reference"
         :> ReqBody '[JSON] MerchRefundProviderReferenceRequest :> Post '[JSON] Value
  :<|> "admin" :> "refunds" :> Capture "refundId" UUID :> "manual-evidence"
         :> Header "Idempotency-Key" Text :> MultipartForm Tmp MerchRefundEvidenceForm :> Post '[JSON] Value

-- | MKT-MERCH-PAYPAL-001. The PayPal order the buyer approved. It must be the
-- one bound to the store order; the amount is never read from the buyer.
newtype MerchPaypalCaptureRequest = MerchPaypalCaptureRequest
  { mpcPaypalOrderId :: Text
  } deriving (Show, Generic)
instance FromJSON MerchPaypalCaptureRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchPaypalCaptureRequest where toJSON = genericToJSON (merchOptions 3)

-- | The version of the payout details the verifier read. Verification applies
-- to that version only, never to details saved after the read.
newtype MerchPayoutProfileVerifyRequest = MerchPayoutProfileVerifyRequest
  { mpvExpectedVersion :: Int64
  } deriving (Show, Generic)
instance FromJSON MerchPayoutProfileVerifyRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchPayoutProfileVerifyRequest where toJSON = genericToJSON (merchOptions 3)

newtype MerchDiscountPreviewRequest = MerchDiscountPreviewRequest
  { mdpCode :: Text
  } deriving (Show, Generic)
instance FromJSON MerchDiscountPreviewRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchDiscountPreviewRequest where toJSON = genericToJSON (merchOptions 3)

-- | MKT-MERCH-GALLERY-001. Every current photo of the product, in the order wanted.
newtype MerchImageOrderRequest = MerchImageOrderRequest
  { mioImageIds :: [UUID]
  } deriving (Show, Generic)
instance FromJSON MerchImageOrderRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchImageOrderRequest where toJSON = genericToJSON (merchOptions 3)

data MerchIssueRequest = MerchIssueRequest
  { mirIssueType :: Text
  , mirMessage   :: Text
  } deriving (Show, Generic)
instance FromJSON MerchIssueRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchIssueRequest where toJSON = genericToJSON (merchOptions 3)

data MerchCancellationRequest = MerchCancellationRequest
  { mcrReason :: Text
  } deriving (Show, Generic)
instance FromJSON MerchCancellationRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchCancellationRequest where toJSON = genericToJSON (merchOptions 3)

data MerchIssueTriageRequest = MerchIssueTriageRequest
  { mitStatus         :: Text
  , mitPublicResponse :: Maybe Text
  , mitInternalNotes  :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchIssueTriageRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchIssueTriageRequest where toJSON = genericToJSON (merchOptions 3)

data MerchRefundRequest = MerchRefundRequest
  { mreIssueId    :: UUID
  , mreAmountMinor :: Maybe Int64
  , mreReasonCode :: Text
  , mreNote       :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchRefundRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchRefundRequest where toJSON = genericToJSON (merchOptions 3)

data MerchRefundReviewRequest = MerchRefundReviewRequest
  { mrvDecision   :: Text
  , mrvReviewNote :: Text
  } deriving (Show, Generic)
instance FromJSON MerchRefundReviewRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchRefundReviewRequest where toJSON = genericToJSON (merchOptions 3)

data MerchFulfillmentRequest = MerchFulfillmentRequest
  { mfrStatus         :: Text
  , mfrPublicNote     :: Maybe Text
  , mfrPrivateNote    :: Maybe Text
  , mfrCarrier        :: Maybe Text
  , mfrTrackingNumber :: Maybe Text
  , mfrTrackingUrl    :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchFulfillmentRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchFulfillmentRequest where toJSON = genericToJSON (merchOptions 3)

data MerchSettlementRequest = MerchSettlementRequest
  { mseStoreId      :: UUID
  , msePeriodStart  :: Text
  , msePeriodEnd    :: Text
  , mseOrderIds     :: [UUID]
  , mseReviewNotes  :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON MerchSettlementRequest where parseJSON = genericParseJSON (merchOptions 3)
instance ToJSON MerchSettlementRequest where toJSON = genericToJSON (merchOptions 3)

data MerchSettlementPaymentForm = MerchSettlementPaymentForm
  { mspfFile              :: FileData Tmp
  , mspfPaidAt            :: Text
  , mspfExternalReference :: Text
  , mspfNotes             :: Maybe Text
  }

instance FromMultipart Tmp MerchSettlementPaymentForm where
  fromMultipart multipart = do
    rejectUnexpected multipart
    file <- singleFile "file" multipart
    paidAt <- requiredInput "paidAt" multipart
    externalReference <- requiredInput "externalReference" multipart
    notes <- optionalInput "notes" multipart
    if T.null (T.strip paidAt) || T.length paidAt > 80
      then Left "paidAt must contain 1 to 80 characters"
      else if T.length (T.strip externalReference) < 3 || T.length (T.strip externalReference) > 160
        then Left "externalReference must contain 3 to 160 characters"
        else if maybe False (\value -> T.length value < 3 || T.length value > 2000) (T.strip <$> notes)
          then Left "notes must contain 3 to 2000 characters when provided"
          else Right MerchSettlementPaymentForm
            { mspfFile = file
            , mspfPaidAt = T.strip paidAt
            , mspfExternalReference = T.strip externalReference
            , mspfNotes = T.strip <$> notes
            }
    where
      requiredInput field mp =
        case [value | Input name value <- inputs mp, name == field] of
          [value] -> Right value
          [] -> Left ("Missing field: " <> T.unpack field)
          _ -> Left ("Duplicate field: " <> T.unpack field)
      optionalInput field mp =
        case [value | Input name value <- inputs mp, name == field] of
          [] -> Right Nothing
          [value] -> Right (Just value)
          _ -> Left ("Duplicate field: " <> T.unpack field)
      singleFile field mp =
        case [file | file <- files mp, fdInputName file == field] of
          [file] -> Right file
          [] -> Left ("Missing file field: " <> T.unpack field)
          _ -> Left ("Duplicate file field: " <> T.unpack field)
      rejectUnexpected mp =
        case [name | Input name _ <- inputs mp, name `notElem` ["paidAt","externalReference","notes"]] of
          name:_ -> Left ("Unexpected field: " <> T.unpack name)
          [] -> case [fdInputName file | file <- files mp, fdInputName file /= "file"] of
            name:_ -> Left ("Unexpected file field: " <> T.unpack name)
            [] -> Right ()

data MerchImageUploadForm = MerchImageUploadForm
  { miuFile      :: FileData Tmp
  , miuAltText   :: Text
  , miuSortOrder :: Int
  }

instance FromMultipart Tmp MerchImageUploadForm where
  fromMultipart multipart = do
    rejectUnexpected multipart
    file <- singleFile "file" multipart
    altText <- requiredInput "altText" multipart
    sortOrderText <- requiredInput "sortOrder" multipart
    sortOrder <- maybe (Left "sortOrder must be a non-negative integer") Right
      (readMaybe (T.unpack sortOrderText))
    if T.null (T.strip altText) || T.length altText > 500
      then Left "altText must contain 1 to 500 characters"
      else if sortOrder < 0
        then Left "sortOrder must be a non-negative integer"
        else Right MerchImageUploadForm
          { miuFile = file
          , miuAltText = T.strip altText
          , miuSortOrder = sortOrder
          }
    where
      requiredInput field mp =
        case [value | Input name value <- inputs mp, name == field] of
          [value] -> Right value
          [] -> Left ("Missing field: " <> T.unpack field)
          _ -> Left ("Duplicate field: " <> T.unpack field)
      singleFile field mp =
        case [file | file <- files mp, fdInputName file == field] of
          [file] -> Right file
          [] -> Left ("Missing file field: " <> T.unpack field)
          _ -> Left ("Duplicate file field: " <> T.unpack field)
      rejectUnexpected mp =
        case [name | Input name _ <- inputs mp, name `notElem` ["altText","sortOrder"]] of
          name:_ -> Left ("Unexpected field: " <> T.unpack name)
          [] -> case [fdInputName file | file <- files mp, fdInputName file /= "file"] of
            name:_ -> Left ("Unexpected file field: " <> T.unpack name)
            [] -> Right ()

type MerchPublicAPI =
       "merch" :> "capabilities" :> Get '[JSON] Value
  :<|> "merch" :> "storefronts"
         :> QueryParam "q" Text :> QueryParam "category" Text
         :> QueryParam "limit" Int :> QueryParam "offset" Int
         :> Get '[JSON] [Value]
  :<|> "merch" :> "storefronts" :> Capture "storeSlug" Text :> Get '[JSON] Value
  :<|> "merch" :> "storefronts" :> Capture "storeSlug" Text
         :> "products" :> Capture "productSlug" Text :> Get '[JSON] Value
  :<|> "merch" :> "carts" :> ReqBody '[JSON] MerchCartCreateRequest :> PostCreated '[JSON] Value
  :<|> "merch" :> "carts" :> Capture "cartId" UUID :> Header "X-Cart-Lookup-Token" Text :> Get '[JSON] Value
  :<|> "merch" :> "carts" :> Capture "cartId" UUID :> "items"
         :> Header "X-Cart-Lookup-Token" Text :> ReqBody '[JSON] MerchCartItemRequest :> Put '[JSON] Value
  :<|> "merch" :> "carts" :> Capture "cartId" UUID :> "items" :> Capture "variantId" UUID
         :> Header "X-Cart-Lookup-Token" Text :> Delete '[JSON] Value
  :<|> "merch" :> "carts" :> Capture "cartId" UUID :> "checkout"
         :> Header "X-Cart-Lookup-Token" Text :> Header "Idempotency-Key" Text
         :> ReqBody '[JSON] MerchCheckoutRequest :> Post '[JSON] Value
  :<|> "merch" :> "orders" :> Capture "orderId" UUID
         :> Header "X-Order-Lookup-Token" Text :> Get '[JSON] Value
  :<|> "merch" :> "orders" :> Capture "orderId" UUID :> "issues"
         :> Header "X-Order-Lookup-Token" Text :> Header "Idempotency-Key" Text
         :> ReqBody '[JSON] MerchIssueRequest :> PostCreated '[JSON] Value
  :<|> "merch" :> "orders" :> Capture "orderId" UUID :> "cancel"
         :> Header "X-Order-Lookup-Token" Text :> Header "Idempotency-Key" Text
         :> ReqBody '[JSON] MerchCancellationRequest :> Post '[JSON] Value
  :<|> "merch" :> "carts" :> Capture "cartId" UUID :> "discount-preview"
         :> Header "X-Cart-Lookup-Token" Text
         :> ReqBody '[JSON] MerchDiscountPreviewRequest :> Post '[JSON] Value
  :<|> "merch" :> "orders" :> Capture "orderId" UUID :> "bank-transfer"
         :> Header "X-Order-Lookup-Token" Text :> Post '[JSON] Value
  :<|> "merch" :> "orders" :> Capture "orderId" UUID :> "bank-transfer" :> "evidence"
         :> Header "X-Order-Lookup-Token" Text
         :> ReqBody '[JSON] MerchBankTransferEvidenceRequest :> Post '[JSON] Value
  :<|> "merch" :> "orders" :> Capture "orderId" UUID :> "paypal" :> "create"
         :> Header "X-Order-Lookup-Token" Text :> Post '[JSON] PaypalCreateDTO
  :<|> "merch" :> "orders" :> Capture "orderId" UUID :> "paypal" :> "capture"
         :> Header "X-Order-Lookup-Token" Text
         :> ReqBody '[JSON] MerchPaypalCaptureRequest :> Post '[JSON] Value
  :<|> "merch" :> "orders" :> Capture "orderId" UUID :> "datafast" :> "checkout"
         :> Header "X-Order-Lookup-Token" Text
         :> ReqBody '[JSON] DatafastCheckoutRequest
         :> DatafastClientRequest :> Post '[JSON] DatafastCheckoutDTO
  :<|> "merch" :> "orders" :> Capture "orderId" UUID :> "datafast" :> "status"
         :> Header "X-Order-Lookup-Token" Text
         :> QueryParam' '[Required] "resourcePath" Text :> Get '[JSON] Value

type MerchProtectedAPI = "merch" :>
  (    "favorites" :> Capture "productId" UUID :> Put '[JSON] NoContent
  :<|> "favorites" :> Capture "productId" UUID :> Delete '[JSON] NoContent
  :<|> "seller" :> "stores" :> Get '[JSON] [Value]
  :<|> "seller" :> "applications" :> Header "Idempotency-Key" Text
         :> ReqBody '[JSON] MerchStoreApplicationRequest :> PostCreated '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID
         :> ReqBody '[JSON] MerchStoreUpdateRequest :> Put '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "members" :> Get '[JSON] [Value]
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "members"
         :> Header "Idempotency-Key" Text :> ReqBody '[JSON] MerchMemberInviteRequest :> PostCreated '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "members" :> Capture "memberId" UUID
         :> ReqBody '[JSON] MerchMemberUpdateRequest :> Patch '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "policies"
         :> ReqBody '[JSON] MerchPolicyRequest :> PostCreated '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "shipping-zones"
         :> ReqBody '[JSON] MerchShippingZoneRequest :> PostCreated '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "products" :> Get '[JSON] [Value]
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "products"
         :> Header "Idempotency-Key" Text :> ReqBody '[JSON] MerchProductRequest :> PostCreated '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "products" :> Capture "productId" UUID
         :> ReqBody '[JSON] MerchProductRequest :> Put '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "products" :> Capture "productId" UUID
         :> "status" :> ReqBody '[JSON] MerchStatusRequest :> Patch '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "products" :> Capture "productId" UUID
         :> "images" :> MultipartForm Tmp MerchImageUploadForm :> PostCreated '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "variants" :> Capture "variantId" UUID
         :> "stock" :> ReqBody '[JSON] MerchStockRequest :> Patch '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "orders"
         :> QueryParam "status" Text :> Get '[JSON] [Value]
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "issues"
         :> QueryParam "status" Text :> Get '[JSON] [Value]
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "issues" :> Capture "issueId" UUID
         :> ReqBody '[JSON] MerchIssueTriageRequest :> Patch '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "orders" :> Capture "orderId" UUID
         :> "fulfillment" :> ReqBody '[JSON] MerchFulfillmentRequest :> Patch '[JSON] Value
  :<|> "admin" :> "stores" :> QueryParam "status" Text :> Get '[JSON] [Value]
  :<|> "admin" :> "stores" :> Capture "storeId" UUID :> "review"
         :> ReqBody '[JSON] MerchStoreReviewRequest :> Post '[JSON] Value
  :<|> "admin" :> "products" :> QueryParam "status" Text :> Get '[JSON] [Value]
  :<|> "admin" :> "products" :> Capture "productId" UUID :> "review"
         :> ReqBody '[JSON] MerchStatusRequest :> Post '[JSON] Value
  :<|> "admin" :> "issues" :> QueryParam "status" Text :> Get '[JSON] [Value]
  :<|> "admin" :> "issues" :> Capture "issueId" UUID
         :> ReqBody '[JSON] MerchIssueTriageRequest :> Patch '[JSON] Value
  :<|> "admin" :> "refunds" :> QueryParam "status" Text :> Get '[JSON] [Value]
  :<|> "admin" :> "orders" :> Capture "orderId" UUID :> "refunds"
         :> Header "Idempotency-Key" Text :> ReqBody '[JSON] MerchRefundRequest :> PostCreated '[JSON] Value
  :<|> "admin" :> "refunds" :> Capture "refundId" UUID :> "status"
         :> ReqBody '[JSON] MerchRefundReviewRequest :> Patch '[JSON] Value
  :<|> "admin" :> "disputes" :> Get '[JSON] [Value]
  :<|> "admin" :> "settlements" :> ReqBody '[JSON] MerchSettlementRequest :> PostCreated '[JSON] Value
  :<|> "admin" :> "settlements" :> Capture "settlementId" UUID :> "status"
         :> ReqBody '[JSON] MerchStatusRequest :> Patch '[JSON] Value
  :<|> "admin" :> "settlements" :> QueryParam "status" Text :> Get '[JSON] [Value]
  :<|> "admin" :> "stores" :> Capture "storeId" UUID :> "settlement-orders" :> Get '[JSON] [Value]
  :<|> "admin" :> "settlements" :> Capture "settlementId" UUID :> "payment-evidence"
         :> Header "Idempotency-Key" Text :> MultipartForm Tmp MerchSettlementPaymentForm :> Post '[JSON] Value
  :<|> "seller" :> "invitation" :> Get '[JSON] Value
  :<|> "seller" :> "invitation" :> "redeem"
         :> ReqBody '[JSON] MerchMerchantInvitationRedeemRequest :> Post '[JSON] Value
  :<|> "admin" :> "merchant-invitations" :> Get '[JSON] [Value]
  :<|> "admin" :> "merchant-invitations"
         :> ReqBody '[JSON] MerchMerchantInvitationCreateRequest :> PostCreated '[JSON] Value
  :<|> "admin" :> "merchant-invitations" :> Capture "invitationId" UUID :> "revoke"
         :> Post '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "products" :> Capture "productId" UUID
         :> "images" :> "order" :> ReqBody '[JSON] MerchImageOrderRequest :> Put '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "products" :> Capture "productId" UUID
         :> "images" :> Capture "imageId" UUID :> Delete '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "discount-codes" :> Get '[JSON] [Value]
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "discount-codes"
         :> ReqBody '[JSON] MerchDiscountCodeRequest :> PostCreated '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "discount-codes" :> Capture "codeId" UUID
         :> ReqBody '[JSON] MerchDiscountCodeStateRequest :> Patch '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "payout-profile" :> Get '[JSON] Value
  :<|> "seller" :> "stores" :> Capture "storeId" UUID :> "payout-profile"
         :> ReqBody '[JSON] MerchPayoutProfileRequest :> Put '[JSON] Value
  :<|> "admin" :> "stores" :> Capture "storeId" UUID :> "payout-profile" :> Get '[JSON] Value
  :<|> "admin" :> "stores" :> Capture "storeId" UUID :> "payout-profile" :> "verify"
         :> ReqBody '[JSON] MerchPayoutProfileVerifyRequest :> Post '[JSON] Value
  :<|> "admin" :> "bank-transfers" :> QueryParam "status" Text :> Get '[JSON] [Value]
  :<|> "admin" :> "orders" :> Capture "orderId" UUID :> "bank-transfer" :> "review"
         :> ReqBody '[JSON] MerchBankTransferReviewRequest :> Post '[JSON] Value
  :<|> MerchRefundExecutionAPI
  )
