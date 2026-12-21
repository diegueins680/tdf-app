{-# LANGUAGE OverloadedStrings #-}
module TDF.CredentialLifecycleSpec (spec) where

import Crypto.BCrypt (hashPasswordUsingPolicy, slowerBcryptHashingPolicy)
import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Async (withAsync, wait)
import Control.Exception (finally)
import Control.Monad (forM_, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Logger (runNoLoggingT)
import qualified Data.ByteString.Char8 as BS
import Data.Bifunctor (first)
import Data.Either (isLeft, isRight)
import Data.Int (Int64)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Pool (destroyAllResources)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import Data.Time (getCurrentTime)
import Data.UUID.V4 (nextRandom)
import Database.Persist (Entity(..), toPersistValue)
import Database.Persist.Postgresql (createPostgresqlPool)
import Database.Persist.Sql (ConnectionPool, Single(..), SqlPersistT, rawExecute, rawSql, runSqlPool, transactionUndo)
import System.Environment (lookupEnv)
import System.Timeout (timeout)
import Test.Hspec
import TDF.Auth (lockCredentialForSession, revokeInteractiveSessions)
import TDF.DTO (LoginResponse, LoginRequest(..))
import TDF.Models (PartyId, UserCredentialId, UserCredential(..))
import TDF.ServerAuth
  ( AppleProfile(..), GoogleProfile(..), SessionTokenTtl(..), SignupDbError(SignupEmailExists)
  , completeGoogleLogin, completeAppleLogin, providerAccountEmailInUseError
  , runAccountCreationTx, runSignupDb
  )

-- This starts after provider cryptographic verification. No provider request is
-- made, and the database is the same fully migrated synthetic HTTP fixture.
spec :: Spec
spec = describe "credential-lifecycle-postgresql" $ do
  configured <- runIO (lookupEnv "TDF_CREDENTIAL_LIFECYCLE_DATABASE_URL")
  routingOverrides <- runIO (traverse lookupEnv ["PGHOSTADDR", "PGSERVICE", "PGSERVICEFILE"])
  case configured of
    Nothing -> it "requires the isolated fully migrated integration runner" $
      pendingWith "Run scripts/test-credential-lifecycle.sh"
    Just _ | any (maybe False (not . null)) routingOverrides ->
      it "refuses inherited libpq routing overrides" $
        expectationFailure "Unset PGHOSTADDR, PGSERVICE and PGSERVICEFILE for the isolated runner"
    Just connection | not (safeConnection connection) ->
      it "refuses a non-disposable database" $ expectationFailure "Use the isolated integration runner"
    Just connection -> beforeAll (runNoLoggingT (createPostgresqlPool (BS.pack connection) 4)) $
      afterAll destroyAllResources $ do
        it "revalidates a bound Google credential after disable wins the lock" $ \pool -> do
          (_, credential, profile) <- fixture pool
          ready <- newEmptyMVar
          release <- newEmptyMVar
          label <- observerLabel
          withAsync (runSqlPool (do
            disable credential
            liftIO (putMVar ready () >> takeMVar release)) pool) $ \disabling ->
            (do
              within (takeMVar ready)
              withAsync (runSqlPool (observeAs label >> google profile) pool) $ \login ->
                (do
                  waitBlocked pool label
                  putMVar release ()
                  within (wait disabling)
                  within (wait login) >>= (`shouldSatisfy` isLeft)
                  activeGoogleCount pool credential `shouldReturn` 0
                ) `finally` void (tryPutMVar release ())
              ) `finally` void (tryPutMVar release ())
        it "revokes a Google session when disable follows committed issuance" $ \pool -> do
          (_, credential, profile) <- fixture pool
          ready <- newEmptyMVar
          release <- newEmptyMVar
          label <- observerLabel
          withAsync (runSqlPool (do
            result <- google profile
            liftIO (putMVar ready () >> takeMVar release)
            pure result) pool) $ \loggingIn ->
            (do
              within (takeMVar ready)
              withAsync (runSqlPool (observeAs label >> disable credential) pool) $ \disabling ->
                (do
                  waitBlocked pool label
                  putMVar release ()
                  within (wait loggingIn) >>= (`shouldSatisfy` isRight)
                  within (wait disabling)
                  activeGoogleCount pool credential `shouldReturn` 0
                ) `finally` void (tryPutMVar release ())
              ) `finally` void (tryPutMVar release ())


        it "revalidates a bound Apple credential after disable wins the lock" $ \pool -> do
          (_, credential, profile) <- appleFixture pool
          ready <- newEmptyMVar
          release <- newEmptyMVar
          label <- observerLabel
          withAsync (runSqlPool (do
            disable credential
            liftIO (putMVar ready () >> takeMVar release)) pool) $ \disabling ->
            (do
              within (takeMVar ready)
              withAsync (runSqlPool (observeAs label >> apple profile) pool) $ \login ->
                (do
                  waitBlocked pool label
                  putMVar release ()
                  within (wait disabling)
                  within (wait login) >>= (`shouldSatisfy` isLeft)
                  activeAppleCount pool credential `shouldReturn` 0
                ) `finally` void (tryPutMVar release ())
              ) `finally` void (tryPutMVar release ())
        it "revokes an Apple session when disable follows committed issuance" $ \pool -> do
          (_, credential, profile) <- appleFixture pool
          ready <- newEmptyMVar
          release <- newEmptyMVar
          label <- observerLabel
          withAsync (runSqlPool (do
            result <- apple profile
            liftIO (putMVar ready () >> takeMVar release)
            pure result) pool) $ \loggingIn ->
            (do
              within (takeMVar ready)
              withAsync (runSqlPool (observeAs label >> disable credential) pool) $ \disabling ->
                (do
                  waitBlocked pool label
                  putMVar release ()
                  within (wait loggingIn) >>= (`shouldSatisfy` isRight)
                  within (wait disabling)
                  activeAppleCount pool credential `shouldReturn` 0
                ) `finally` void (tryPutMVar release ())
              ) `finally` void (tryPutMVar release ())
        it "issues Apple sessions with the configured database-clock window even without a repeated email claim" $ \pool -> do
          (partyId, _, profile) <- appleFixture pool
          runSqlPool (apple profile) pool >>= (`shouldSatisfy` isRight)
          rows <- runSqlPool (rawSql
            "SELECT expires_at_epoch-issued_at_epoch, issued_at_epoch<=floor(extract(epoch FROM clock_timestamp()))::bigint, expires_at_epoch>floor(extract(epoch FROM clock_timestamp()))::bigint FROM api_token WHERE party_id=? AND active AND label LIKE 'apple-login:%'"
            [toPersistValue partyId] :: SqlPersistT IO [(Single Int64, Single Bool, Single Bool)]) pool
          rows `shouldBe` [(Single 3600, Single True, Single True)]
        it "refuses unbound Apple account creation without explicit current-terms consent before any account effect" $ \pool -> do
          profile <- unboundAppleProfile
          runSqlPool (apple profile) pool >>= (`shouldSatisfy` isLeft)
          bindings <- runSqlPool (rawSql
            "SELECT count(*) FROM auth_provider_identity WHERE issuer=? AND subject=?"
            [toPersistValue (apIssuer profile), toPersistValue (apSubject profile)] :: SqlPersistT IO [Single Int64]) pool
          bindings `shouldBe` [Single 0]
          parties <- runSqlPool (rawSql "SELECT count(*) FROM party WHERE primary_email=?"
            [toPersistValue (apEmail profile)] :: SqlPersistT IO [Single Int64]) pool
          parties `shouldBe` [Single 0]
        it "creates exactly one consented Apple customer with a private-data-safe display name on replay" $ \pool -> do
          profile <- unboundAppleProfile
          let create = completeAppleLogin (SessionTokenTtl 3600) (Just True)
                (Just "tdf-account-terms-v1") (Just False) Nothing Nothing profile
          runSqlPool create pool >>= (`shouldSatisfy` isRight)
          runSqlPool create pool >>= (`shouldSatisfy` isRight)
          parties <- runSqlPool (rawSql "SELECT display_name FROM party WHERE primary_email=?"
            [toPersistValue (apEmail profile)] :: SqlPersistT IO [Single Text]) pool
          parties `shouldBe` [Single "Cuenta TDF"]
          roles <- runSqlPool (rawSql
            "SELECT role.code FROM party_security_role grantrow JOIN security_role role ON role.id=grantrow.role_id JOIN party p ON p.id=grantrow.party_id WHERE p.primary_email=? AND grantrow.active ORDER BY role.code"
            [toPersistValue (apEmail profile)] :: SqlPersistT IO [Single Text]) pool
          roles `shouldBe` [Single "customer"]
        it "links an unbound Apple subject only after correct existing-account password proof" $ \pool -> do
          (_, credential, googleProfile) <- fixture pool
          profile <- unboundAppleProfile
          hashed <- hashPasswordUsingPolicy slowerBcryptHashingPolicy "synthetic-apple-link-password"
          passwordHash <- maybe (fail "Synthetic password hash unavailable") pure hashed
          runSqlPool (rawExecute "UPDATE user_credential SET password_hash=? WHERE id=?"
            [toPersistValue (TE.decodeUtf8 passwordHash), toPersistValue credential]) pool
          let link password = completeAppleLogin (SessionTokenTtl 3600) Nothing Nothing Nothing Nothing
                (Just (LoginRequest (gpSubject googleProfile) password)) profile
          runSqlPool (link "incorrect-synthetic-password") pool >>= (`shouldSatisfy` isLeft)
          rowsBefore <- runSqlPool (rawSql
            "SELECT count(*) FROM auth_provider_identity WHERE issuer=? AND subject=?"
            [toPersistValue (apIssuer profile), toPersistValue (apSubject profile)] :: SqlPersistT IO [Single Int64]) pool
          rowsBefore `shouldBe` [Single 0]
          runSqlPool (link "synthetic-apple-link-password") pool >>= (`shouldSatisfy` isRight)
          rowsAfter <- runSqlPool (rawSql
            "SELECT credential_id FROM auth_provider_identity WHERE issuer=? AND subject=?"
            [toPersistValue (apIssuer profile), toPersistValue (apSubject profile)] :: SqlPersistT IO [Single UserCredentialId]) pool
          rowsAfter `shouldBe` [Single credential]
        it "refuses a second account for an unbound Google subject whose email already signs in, before any account effect" $ \pool -> do
          (_, _, boundProfile) <- fixture pool
          subject <- ("synthetic-google-second-" <>) . UUID.toText <$> nextRandom
          let sameEmail = GoogleProfile "https://accounts.google.com" subject
                (T.toUpper (gpEmail boundProfile)) Nothing Nothing
              countParties = runSqlPool (rawSql
                "SELECT count(*) FROM party WHERE lower(primary_email)=lower(?)"
                [toPersistValue (gpEmail boundProfile)] :: SqlPersistT IO [Single Int64]) pool
              refusal = Left (providerAccountEmailInUseError "Google")
          before <- countParties
          -- The refusal precedes the consent prompt, so no client offers creation.
          runSqlPool (google sameEmail) pool >>= \result -> void result `shouldBe` refusal
          runSqlPool (completeGoogleLogin (SessionTokenTtl 3600) (Just True)
            (Just "tdf-account-terms-v1") (Just False) Nothing Nothing sameEmail) pool
            >>= \result -> void result `shouldBe` refusal
          countParties `shouldReturn` before
          bindings <- runSqlPool (rawSql
            "SELECT count(*) FROM auth_provider_identity WHERE issuer=? AND subject=?"
            [toPersistValue (gpIssuer sameEmail), toPersistValue subject] :: SqlPersistT IO [Single Int64]) pool
          bindings `shouldBe` [Single 0]
        it "gives a connected account without a picture its Google picture, and never replaces a chosen one" $ \pool -> do
          (partyId, _, profile) <- fixture pool
          let avatar = runSqlPool (rawSql
                "SELECT avatar_url FROM fan_profile WHERE fan_party_id=?"
                [toPersistValue partyId] :: SqlPersistT IO [Single (Maybe Text)]) pool
              googlePicture = "https://lh3.googleusercontent.com/a/synthetic-first=s96-c"
              laterPicture = "https://lh3.googleusercontent.com/a/synthetic-later=s96-c"
          -- No fan profile yet: sign-in does not create one just for the picture.
          runSqlPool (google profile { gpPicture = Just googlePicture }) pool >>= (`shouldSatisfy` isRight)
          avatar `shouldReturn` []
          runSqlPool (rawExecute
            "INSERT INTO fan_profile(fan_party_id,display_name,avatar_url,created_at) VALUES (?,'Synthetic fan','  ',now())"
            [toPersistValue partyId]) pool
          runSqlPool (google profile { gpPicture = Just googlePicture }) pool >>= (`shouldSatisfy` isRight)
          avatar `shouldReturn` [Single (Just googlePicture)]
          -- A later Google picture does not replace the one already on the profile.
          runSqlPool (google profile { gpPicture = Just laterPicture }) pool >>= (`shouldSatisfy` isRight)
          avatar `shouldReturn` [Single (Just googlePicture)]
          runSqlPool (rawExecute
            "UPDATE fan_profile SET avatar_url='https://cdn.example.test/chosen.jpg' WHERE fan_party_id=?"
            [toPersistValue partyId]) pool
          runSqlPool (google profile { gpPicture = Just laterPicture }) pool >>= (`shouldSatisfy` isRight)
          avatar `shouldReturn` [Single (Just "https://cdn.example.test/chosen.jpg")]
        it "still creates an Apple account when only a contact without a login shares the email" $ \pool -> do
          profile <- unboundAppleProfile
          guest <- runSqlPool (rawSql
            "INSERT INTO party(display_name,is_org,primary_email,created_at) \
            \ VALUES ('Synthetic guest contact',false,?,now()) RETURNING id"
            [toPersistValue (apEmail profile)] :: SqlPersistT IO [Single PartyId]) pool
          runSqlPool (completeAppleLogin (SessionTokenTtl 3600) (Just True)
            (Just "tdf-account-terms-v1") (Just False) Nothing Nothing profile) pool
            >>= (`shouldSatisfy` isRight)

          withoutCredentials <- runSqlPool (rawSql
            "SELECT p.id FROM party p LEFT JOIN user_credential c ON c.party_id=p.id \
            \ WHERE p.primary_email=? AND c.id IS NULL"
            [toPersistValue (apEmail profile)] :: SqlPersistT IO [Single PartyId]) pool
          withoutCredentials `shouldBe` guest

        describe "concurrent account creation" $ do
          let methods = [WithGoogle, WithApple, WithPassword]
          forM_ [(a, b) | a <- methods, b <- methods] $ \(winner, waiter) ->
            it (show winner <> " commits before " <> show waiter) $ \pool ->
              checkConcurrentSignup pool winner waiter False
          it "allows a waiting password signup after an Apple creation rolls back" $ \pool ->
            checkConcurrentSignup pool WithApple WithPassword True

data SignupMethod = WithGoogle | WithApple | WithPassword deriving (Eq, Show)

signupAttempt :: SignupMethod -> Text -> Text -> SqlPersistT IO (Either Text ())
signupAttempt method email subject = do
  let ttl = SessionTokenTtl 3600
      terms = "tdf-account-terms-v1"
  case method of
    WithGoogle -> fmap void $ completeGoogleLogin ttl (Just True) (Just terms) Nothing Nothing
      Nothing (GoogleProfile "https://accounts.google.com" subject email Nothing Nothing)
    WithApple -> fmap void $ completeAppleLogin ttl (Just True) (Just terms) Nothing Nothing
      Nothing (AppleProfile "https://appleid.apple.com" subject (Just email) Nothing)
    WithPassword -> do
      now <- liftIO getCurrentTime
      result <- runSignupDb ttl (T.toLower (T.strip email)) "test-only-password"
        "Synthetic customer" Nothing [] Nothing Nothing terms Nothing now
      pure (first (T.pack . show) (void result))

signupRefusal :: SignupMethod -> Text
signupRefusal WithGoogle = providerAccountEmailInUseError "Google"
signupRefusal WithApple = providerAccountEmailInUseError "Apple"
signupRefusal WithPassword = T.pack (show SignupEmailExists)

checkConcurrentSignup :: ConnectionPool -> SignupMethod -> SignupMethod -> Bool -> IO ()
checkConcurrentSignup pool winner waiter rollBackFirst = do
  suffix <- UUID.toText <$> nextRandom
  let email = suffix <> "@example.test"
  ready <- newEmptyMVar
  release <- newEmptyMVar
  label <- observerLabel
  let createFirst = runAccountCreationTx pool $ do
        result <- signupAttempt winner email ("first-" <> suffix)
        liftIO $ do
          putMVar ready result
          takeMVar release
        when rollBackFirst transactionUndo
      createSecond = runAccountCreationTx pool $ do
        observeAs label
        signupAttempt waiter (" " <> T.toUpper email <> " ") ("second-" <> suffix)
  withAsync createFirst $ \a -> do
    within (takeMVar ready) `shouldReturn` Right ()
    withAsync createSecond $ \b -> flip finally (void (tryPutMVar release ())) $ do
      waitBlocked pool label
      putMVar release ()
      within (wait a)
      within (wait b) `shouldReturn` (if rollBackFirst then Right () else Left (signupRefusal waiter))
  -- A refusal must leave behind neither a Party, a session, nor an identity binding.
  let committed = if rollBackFirst then waiter else winner
  effects <- runSqlPool (rawSql
    "SELECT count(DISTINCT p.id), count(DISTINCT c.id), count(DISTINCT t.id), count(i.subject) \
    \ FROM party p LEFT JOIN user_credential c ON c.party_id=p.id \
    \ LEFT JOIN api_token t ON t.party_id=p.id \
    \ LEFT JOIN auth_provider_identity i ON i.credential_id=c.id \
    \ WHERE lower(trim(p.primary_email))=?"
    [toPersistValue email] :: SqlPersistT IO [(Single Int64, Single Int64, Single Int64, Single Int64)]) pool
  effects `shouldBe` [(Single 1, Single 1, Single 1, Single (if committed == WithPassword then 0 else 1))]

safeConnection :: String -> Bool
safeConnection value = not (any (`elem` value) ['?', '#'])
  && "_test" `isSuffixOf` value && any (`isPrefixOf` value)
  ["postgresql://127.0.0.1/", "postgresql://localhost/",
   "postgresql://postgres:postgres@postgres:5432/"]

within :: IO a -> IO a
within action = timeout 20000000 action >>= maybe (fail "Credential lifecycle barrier timed out") pure

-- PostgreSQL truncates application_name at 63 bytes. Keep the entire unique
-- UUID inside that bound so overlapping test runs cannot satisfy our barrier.
observerLabel :: IO Text
observerLabel = ("tdf_google_" <>) . UUID.toText <$> nextRandom

observeAs :: Text -> SqlPersistT IO ()
observeAs label = do
  _ <- rawSql "SELECT set_config('application_name', ?, true)"
    [toPersistValue label] :: SqlPersistT IO [Single Text]
  pure ()

waitBlocked :: ConnectionPool -> Text -> IO ()
waitBlocked pool label = within loop
  where
    loop = do
      rows <- runSqlPool (rawSql
        "SELECT count(*) FROM pg_stat_activity WHERE datname=current_database() AND application_name=? AND wait_event_type='Lock'"
        [toPersistValue label] :: SqlPersistT IO [Single Int64]) pool
      if rows == [Single 1] then pure () else threadDelay 10000 >> loop

disable :: UserCredentialId -> SqlPersistT IO ()
disable credentialId = do
  current <- lockCredentialForSession credentialId
  case current of
    Nothing -> liftIO (fail "Synthetic credential disappeared")
    Just (Entity _ credential) -> do
      rawExecute "UPDATE user_credential SET active=false WHERE id=?" [toPersistValue credentialId]
      revokeInteractiveSessions (userCredentialPartyId credential)

google :: GoogleProfile -> SqlPersistT IO (Either Text LoginResponse)
google = completeGoogleLogin (SessionTokenTtl 3600) Nothing Nothing Nothing Nothing Nothing

activeGoogleCount :: ConnectionPool -> UserCredentialId -> IO Int64
activeGoogleCount pool credential = do
  rows <- runSqlPool (rawSql
    "SELECT count(*) FROM api_token t JOIN user_credential c ON c.party_id=t.party_id WHERE c.id=? AND t.active AND t.label LIKE 'google-login:%'"
    [toPersistValue credential]) pool
  case rows of
    [Single count] -> pure count
    _ -> fail "Expected one token count"

fixture :: ConnectionPool -> IO (PartyId, UserCredentialId, GoogleProfile)
fixture pool = do
  subject <- ("synthetic-google-lifecycle-" <>) . UUID.toText <$> nextRandom
  runSqlPool (do
    parties <- rawSql
      "INSERT INTO party(display_name,is_org,primary_email,created_at) VALUES (?,false,'google-lifecycle@example.test',now()) RETURNING id"
      [toPersistValue subject]
    partyId <- case parties of
      [Single key] -> pure key
      _ -> liftIO (fail "Expected synthetic Party")
    credentials <- rawSql
      "INSERT INTO user_credential(party_id,username,password_hash,active) VALUES (?,?,'synthetic-unused-password',true) RETURNING id"
      [toPersistValue partyId,toPersistValue subject]
    credential <- case credentials of
      [Single key] -> pure key
      _ -> liftIO (fail "Expected synthetic credential")
    rawExecute
      "INSERT INTO party_security_role(party_id,role_id,approval_mode,active) SELECT ?,id,'bootstrap',true FROM security_role WHERE code='admin' AND active"
      [toPersistValue partyId]
    rawExecute
      "INSERT INTO auth_provider_identity(issuer,subject,credential_id,verification_method) VALUES ('https://accounts.google.com',?,?,'new-account')"
      [toPersistValue subject,toPersistValue credential]
    pure (partyId, credential, GoogleProfile "https://accounts.google.com" subject
      "google-lifecycle@example.test" Nothing Nothing)) pool

apple :: AppleProfile -> SqlPersistT IO (Either Text LoginResponse)
apple = completeAppleLogin (SessionTokenTtl 3600) Nothing Nothing Nothing Nothing Nothing

activeAppleCount :: ConnectionPool -> UserCredentialId -> IO Int64
activeAppleCount pool credential = do
  rows <- runSqlPool (rawSql
    "SELECT count(*) FROM api_token t JOIN user_credential c ON c.party_id=t.party_id WHERE c.id=? AND t.active AND t.label LIKE 'apple-login:%'"
    [toPersistValue credential] :: SqlPersistT IO [Single Int64]) pool
  case rows of
    [Single count] -> pure count
    _ -> fail "Expected one Apple token count"

appleFixture :: ConnectionPool -> IO (PartyId, UserCredentialId, AppleProfile)
appleFixture pool = do
  (partyId, credential, googleProfile) <- fixture pool
  runSqlPool (rawExecute
    "INSERT INTO auth_provider_identity(issuer,subject,credential_id,verification_method) VALUES ('https://appleid.apple.com',?,?,'new-account')"
    [toPersistValue (gpSubject googleProfile),toPersistValue credential]) pool
  pure (partyId, credential, AppleProfile "https://appleid.apple.com"
    (gpSubject googleProfile) Nothing Nothing)

unboundAppleProfile :: IO AppleProfile
unboundAppleProfile = do
  subject <- ("synthetic-apple-" <>) . UUID.toText <$> nextRandom
  pure (AppleProfile "https://appleid.apple.com" subject
    (Just (subject <> "@example.test")) Nothing)
