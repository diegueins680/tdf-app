{-# LANGUAGE OverloadedStrings #-}
module TDF.TrialFollowUpSpec (spec) where

import Control.Exception (try)
import Control.Monad (void)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.UUID as UUID
import Database.Persist.Sql (ConnectionPool, rawExecute, runSqlPool, toSqlKey)
import Servant (NoContent, ServerError, errHTTPCode, (:<|>)(..))
import Test.Hspec
import TDF.Auth (AuthedUser(..), modulesForRoles)
import TDF.Models (RoleEnum(..))
import TDF.Trials.API
import TDF.Trials.Server (AppM, privateTrialsServer)

handlers :: Int64 -> [RoleEnum] ->
  (AppM [TrialQueueItem], Int -> AppM TrialContactDetail,
   Int -> UUID.UUID -> TrialFollowUpInput -> AppM NoContent)
handlers who roles =
  let actor = AuthedUser (toSqlKey who) roles (modulesForRoles roles) Nothing Nothing
      _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _
        :<|> _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _
        :<|> _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _ :<|> _
        :<|> mine :<|> detail :<|> save = privateTrialsServer actor
  in (mine, detail, save)

spec :: SpecWith ConnectionPool
spec = it "keeps trial follow-up with the currently assigned teacher on reassignment" $ \pool -> do
  let (mineA, detailA, saveA) = handlers 900102 [Teacher]
      (mineB, detailB, saveB) = handlers 900103 [Teacher]
      (_, detailStaff, _) = handlers 900103 [Admin]
      run action = runSqlPool action pool
      denied action = do
        result <- try (run (void action)) :: IO (Either ServerError ())
        either errHTTPCode (const 0) result `shouldBe` 404
      req = 900120
      messages action = map message . followUp <$> run (action req)
      note :: Text
      note = "Llamada confirmada\nCoordinar horario"
  run $ rawExecute "INSERT INTO trial_request(id,party_id,subject_id,pref1_start,pref1_end,status,created_at) VALUES (900120,900101,900101,now(),now()+interval '1 hour','Requested',now())" []
  denied (detailA req)
  contactEmail <$> run (detailStaff req) `shouldReturn` Just "trial-identity@example.test"
  run $ rawExecute "UPDATE trial_request SET status='Assigned',assigned_teacher_id=900102 WHERE id=900120" []
  map requestId <$> run mineA `shouldReturn` [req]
  map requestId <$> run mineB `shouldReturn` []
  denied (detailB req)
  denied (saveB req UUID.nil (TrialFollowUpInput note))
  void $ run (saveA req UUID.nil (TrialFollowUpInput note))
  void $ run (saveA req UUID.nil (TrialFollowUpInput note))
  messages detailA `shouldReturn` [note]
  run $ rawExecute "UPDATE trial_request SET assigned_teacher_id=900103 WHERE id=900120" []
  map requestId <$> run mineA `shouldReturn` []
  map requestId <$> run mineB `shouldReturn` [req]
  denied (detailA req)
  denied (saveA req UUID.nil (TrialFollowUpInput note))
  messages detailB `shouldReturn` [note]
