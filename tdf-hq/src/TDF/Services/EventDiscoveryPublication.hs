{-# LANGUAGE OverloadedStrings #-}

-- Publication evidence and source eligibility shared by import and reconciliation.
module TDF.Services.EventDiscoveryPublication
  ( approvedResearchSale
  , isDraftSourceStatus
  , isMaterializationDraftSourceStatus
  , matchesResearchApproval
  , metadataObject
  , normalizeImportedSourceStatus
  , recordSaleSighting
  , sourceRefIsActive
  ) where

import Data.Aeson (Value(..), decodeStrict')
import qualified Data.Aeson.KeyMap as AesonKeyMap
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime)
import Database.Persist (toPersistValue, update, (=.))
import Database.Persist.Sql (Single(..), SqlPersistT, rawSql)

import qualified TDF.Models.SocialEventsModels as Social
import qualified TDF.SocialEventLifecycle as EventLifecycle

-- A receipt applies only to the reviewed revision. A pilot publication alone
-- contains no individual approver and cannot confer this exception.
matchesResearchApproval :: Text -> Maybe Text -> Bool
matchesResearchApproval currentHash snapshot =
  let fields = metadataObject snapshot
   in case AesonKeyMap.lookup "publicationApprovedByPartyId" fields of
        Just (String actor) -> not (T.null (T.strip actor))
          && AesonKeyMap.lookup "erCandidateContentHash" fields == Just (String currentHash)
        _ -> False

-- Called under the event lock. This can maintain a live sale only. It cannot
-- publish a draft, restore a hidden listing, or reactivate a missing source.
approvedResearchSale :: UTCTime -> Social.SocialEvent -> Social.ExternalEventRef
  -> SqlPersistT IO Bool
approvedResearchSale now row ref
  | Social.socialEventStartTime row < now
    || not (sourceRefIsActive ref)
    || Social.externalEventRefSourceStatus ref /= "on_sale"
    || AesonKeyMap.lookup "isPublic" metadata /= Just (Bool True) = pure False
  | otherwise = do
      receipts <- rawSql
        "SELECT c.content_hash, h.after_value FROM event_research_candidate c \
        \JOIN event_research_change h ON h.candidate_id=c.id AND h.event_id=c.event_id \
        \  AND h.external_id=c.external_id AND h.action='materialized' AND h.result='published' \
        \JOIN social_event e ON e.id=c.event_id AND e.start_time=c.start_time \
        \JOIN workflow_state w ON w.id=e.workflow_state_id AND w.code='on_sale' AND w.active \
        \JOIN workflow_definition d ON d.id=w.workflow_id AND d.code=? AND d.active \
        \WHERE c.event_id=? AND c.provider=? AND c.external_id=? \
        \  AND c.review_state='draft' AND c.confidence='high' \
        \  AND COALESCE(c.purchase_url,c.source_url)=?"
        [ toPersistValue EventLifecycle.socialEventWorkflowCode
        , toPersistValue (Social.externalEventRefEventId ref)
        , toPersistValue (Social.externalEventRefProvider ref)
        , toPersistValue (Social.externalEventRefExternalId ref)
        , toPersistValue (Social.externalEventRefSourceUrl ref)
        ]
      pure $ any (\(Single hash, Single snapshot) -> matchesResearchApproval hash snapshot) receipts
  where
    metadata = metadataObject (Social.socialEventMetadata row)

recordSaleSighting :: UTCTime -> Social.ExternalEventRefId -> SqlPersistT IO ()
recordSaleSighting now refKey =
  update refKey
    [ Social.ExternalEventRefLastSeenAt =. now
    , Social.ExternalEventRefMissingRuns =. 0
    ]

sourceRefIsActive :: Social.ExternalEventRef -> Bool
sourceRefIsActive ref =
  Social.externalEventRefMissingRuns ref < 2
    && not (isDraftSourceStatus (Social.externalEventRefSourceStatus ref))
    && normalizedStatus
      `notElem`
        [ "cancelled"
        , "canceled"
        , "completed"
        , "missing"
        , "removed"
        , Social.externalEventRefSuppressedStatus
        , "unavailable"
        ]
  where
    normalizedStatus =
      T.toCaseFold (T.strip (Social.externalEventRefSourceStatus ref))

isDraftSourceStatus :: Text -> Bool
isDraftSourceStatus rawStatus =
  let normalized = T.toCaseFold (T.strip rawStatus)
   in T.isPrefixOf "draft:" normalized
        || T.isPrefixOf "materialization_draft:" normalized

isMaterializationDraftSourceStatus :: Text -> Bool
isMaterializationDraftSourceStatus =
  T.isPrefixOf "materialization_draft:" . T.toCaseFold . T.strip

normalizeImportedSourceStatus :: Text -> Text
normalizeImportedSourceStatus rawStatus
  | normalized `elem` ["onsale", "on_sale", "confirmed"] = "on_sale"
  | normalized `elem` ["live", "announced", "postponed"] = normalized
  | otherwise = "announced"
  where
    normalized = T.toCaseFold (T.strip rawStatus)

metadataObject :: Maybe Text -> AesonKeyMap.KeyMap Value
metadataObject value = case value >>= decodeStrict' . TE.encodeUtf8 of
  Just (Object fields) -> fields
  _ -> AesonKeyMap.empty
