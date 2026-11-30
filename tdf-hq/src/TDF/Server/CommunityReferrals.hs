{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeOperators #-}

module TDF.Server.CommunityReferrals (communityReferralsServer) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask)
import Data.Text (Text)
import Data.UUID (toText)
import Data.UUID.V4 (nextRandom)
import Database.Persist (toPersistValue)
import Database.Persist.Sql (Single(..), fromSqlKey, rawSql, runSqlPool)
import Database.Persist.Types (PersistValue(PersistBool, PersistText))
import Servant
import qualified TDF.API as Api
import TDF.Auth (AuthedUser(..), hasStrictAdminAccess)
import TDF.DB (Env(..))
import TDF.DTO (CommunityReferralClaim(..), CommunityReferralSummary(..))

type AppM = ReaderT Env Handler

communityReferralsServer :: AuthedUser -> ServerT Api.CommunityReferralsAPI AppM
communityReferralsServer user = issueCode :<|> claim :<|> summary
  where
    party = toPersistValue (fromSqlKey (auPartyId user))

    issueCode :: AppM Text
    issueCode = do
      Env pool _ <- ask
      code <- liftIO (toText <$> nextRandom)
      rows <- liftIO $ flip runSqlPool pool $ rawSql
        "INSERT INTO community_referral_code (owner_party_id, code) VALUES (?, ?::uuid) \
        \ON CONFLICT (owner_party_id) DO UPDATE SET owner_party_id = EXCLUDED.owner_party_id \
        \RETURNING code::text" [party, PersistText code]
      case rows of
        [Single stored] -> pure stored
        _ -> throwError err503

    claim :: CommunityReferralClaim -> AppM NoContent
    claim CommunityReferralClaim{..} = do
      unless consentToAttribution $
        throwError err400 { errBody = "Explicit consent to referral attribution is required" }
      Env pool _ <- ask
      rows <- liftIO $ flip runSqlPool pool $ rawSql
        "SELECT claim_community_referral(?, ?::uuid, ?)"
        [party, PersistText (toText referralToken), PersistBool consentToAttribution]
      case rows of
        [Single True] -> pure NoContent
        _ -> throwError err409 { errBody = "Referral cannot be attributed" }

    summary :: AppM CommunityReferralSummary
    summary = do
      unless (hasStrictAdminAccess user) $ throwError err403
      Env pool _ <- ask
      rows <- liftIO $ flip runSqlPool pool $ rawSql
        "SELECT referred_accounts, activated_accounts FROM community_referral_summary" []
      case rows of
        [(Single referred, Single activated)] -> pure (CommunityReferralSummary referred activated)
        _ -> throwError err503
