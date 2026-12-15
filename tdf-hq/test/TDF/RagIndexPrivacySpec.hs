{-# LANGUAGE OverloadedStrings #-}
module TDF.RagIndexPrivacySpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_, void)
import Data.String (fromString)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import qualified Database.PostgreSQL.Simple as PG
import Control.Monad.Logger (runNoLoggingT)
import qualified Data.ByteString.Char8 as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Pool (destroyAllResources)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, addDays, getCurrentTime, utctDay)
import qualified TDF.Courses.Production as ProductionCourse
import Database.Persist.Postgresql (createPostgresqlPoolModified)
import Database.Persist.Sql
  (ConnectionPool, PersistValue(..), rawExecute, rawSql, runSqlPool, Single(..), SqlPersistT)
import Database.PostgreSQL.Simple (SqlError, sqlState)
import System.Environment (lookupEnv)
import Test.Hspec
import TDF.Config (AppConfig(..), loadConfig)
import TDF.RagStore (ensureRagIndex, refreshRagIndexWith, retrieveRagContext, retrieveRagContextWith)
import TDF.Test.DisposablePostgres (isDisposablePostgresUrl)

spec :: Spec
spec = describe "rag-index-privacy-postgresql" $ do
  it "rejects ambiguous or redirected database authority before connecting" $ do
    map (isDisposablePostgresUrl True)
      [ "postgresql://127.0.0.1:password@external.example/production_test"
      , "postgresql://localhost:5432/fixture_test?host=external.example"
      , "postgresql://127.0.0.1:5432/a/fixture_test"
      , "postgresql://external.example/fixture_test"
      , "postgresql://localhost:0/fixture_test"
      , "postgresql://localhost:65536/fixture_test"
      , "postgresql://localhost/%70roduction_test"
      , "postgresql://localhost/production"
      , "postgresql://localhost/fixture_test#ignored"
      , " postgresql://localhost/fixture_test"
      , "https://localhost/fixture_test"
      ] `shouldBe` replicate 11 False
  it "accepts parsed authenticated loopback URLs and both PostgreSQL schemes" $ do
    map (isDisposablePostgresUrl False)
      [ "postgresql://127.0.0.1:55439/tdf_rag_index_privacy_test"
      , "postgresql://postgres:postgres@localhost:5432/tdf_rag_index_privacy_test"
      , "postgres://localhost/tdf_rag_index_privacy_test"
      , "postgres://user:pa%40ss@127.0.0.1:5432/orders-local_test"
      ] `shouldBe` replicate 4 True
  it "admits the CI service hostname only with explicit CI authority" $ do
    let service = "postgres://postgres:postgres@postgres:5432/tdf_rag_index_privacy_test"
    isDisposablePostgresUrl False service `shouldBe` False
    isDisposablePostgresUrl True service `shouldBe` True
  ci <- runIO (lookupEnv "CI")
  configured <- runIO (lookupEnv "TDF_RAG_INDEX_DATABASE_URL")
  overrides <- runIO (traverse lookupEnv ["PGHOSTADDR", "PGSERVICE", "PGSERVICEFILE"])
  case configured of
    Nothing -> it "requires the isolated migrated PostgreSQL runner" $
      pendingWith "Run scripts/test-rag-index-privacy.sh"
    Just _ | any (maybe False (not . null)) overrides ->
      it "refuses inherited libpq routing overrides" $
        expectationFailure "Unset inherited libpq routing overrides"
    Just connection | not (isDisposablePostgresUrl (ci == Just "true") connection) ->
      it "refuses a non-disposable database" $
        expectationFailure "Use the isolated integration runner"
    Just connection -> around (withFixture connection) $ do
      it "embeds only course payloads and replaces legacy chunks" $ \pool -> do
        publicCourse pool
        cfg <- testConfig
        sent <- newIORef []
        result <- refreshRagIndexWith (\inputs -> do
          writeIORef sent inputs
          pure (Right (vectors inputs))) cfg pool
        result `shouldSatisfy` either (const False) (> 0)
        inputs <- readIORef sent
        T.unwords inputs `shouldSatisfy` T.isInfixOf "PUBLIC_COURSE_SENTINEL"
        T.unwords inputs `shouldSatisfy` (not . T.isInfixOf "PRIVATE_")
        rows <- indexRows pool
        rows `shouldSatisfy` (not . null)
        map fst rows `shouldSatisfy` all (== "course")
        T.unwords (map snd rows) `shouldSatisfy` (not . T.isInfixOf "PRIVATE_")

      it "omits stored URLs rejected by public metadata, including instructor avatars" $ \pool -> do
        publicCourse pool
        cfg <- testConfig
        forM_
          [ "http://example.com/PRIVATE_URL"
          , "https://localhost/PRIVATE_URL"
          , "javascript:PRIVATE_URL"
          , "https://example.com/#PRIVATE_URL"
          , "https://example.com/%2fPRIVATE_URL"
          , "https://example.com/%0aPRIVATE_URL"
          , "https://user:PRIVATE_URL@example.com/"
          ] $ \url -> do
            storedUrls pool [url, url, url, url]
            sent <- newIORef []
            result <- refreshRagIndexWith (\inputs -> do
              writeIORef sent inputs
              pure (Right (vectors inputs))) cfg pool
            result `shouldSatisfy` either (const False) (> 0)
            inputs <- T.unwords <$> readIORef sent
            inputs `shouldSatisfy` T.isInfixOf "PUBLIC_COURSE_SENTINEL"
            inputs `shouldSatisfy` (not . T.isInfixOf "PRIVATE_URL")
            rows <- indexRows pool
            T.unwords (map snd rows) `shouldSatisfy` (not . T.isInfixOf "PRIVATE_URL")
        let publicUrls =
              [ "https://maps.example.com/public-location"
              , "https://wa.me/593991234567"
              , "https://tdf.example.com/public-course"
              , "https://cdn.example.com/public-avatar.png"
              ]
        storedUrls pool (map (\url -> " " <> url <> " ") publicUrls)
        sent <- newIORef []
        _ <- refreshRagIndexWith (\inputs -> do
          writeIORef sent inputs
          pure (Right (vectors inputs))) cfg pool
        inputs <- T.unwords <$> readIORef sent
        forM_ publicUrls $ \url -> inputs `shouldSatisfy` T.isInfixOf url

      it "filters unreachable slugs before taking the newest 50 public courses" $ \pool -> do
        publicCourse pool
        forM_ (["", " padded ", "---", "curso/privado", "ma\241ana", T.replicate 97 "a"]
          <> ["UPPERCASE-" <> T.pack (show n) | n <- [1..51 :: Int]]) $ \slug ->
            runSqlPool (rawExecute
              "INSERT INTO course(slug,title,price_cents,currency,capacity,updated_at) \
              \VALUES (?,'PRIVATE_UNREACHABLE_COURSE',100,'USD',1,now()+interval '1 day')"
              [PersistText slug]) pool
        cfg <- testConfig
        sent <- newIORef []
        result <- refreshRagIndexWith (\inputs -> do
          writeIORef sent inputs
          pure (Right (vectors inputs))) cfg pool
        result `shouldBe` Right 1
        inputs <- T.unwords <$> readIORef sent
        inputs `shouldSatisfy` T.isInfixOf "PUBLIC_COURSE_SENTINEL"
        inputs `shouldSatisfy` (not . T.isInfixOf "PRIVATE_UNREACHABLE_COURSE")

      it "never calls the embedding adapter for an unreachable-only corpus" $ \pool -> do
        runSqlPool (rawExecute
          "INSERT INTO course(slug,title,price_cents,currency,capacity,updated_at) \
          \VALUES ('UPPERCASE','PRIVATE_UNREACHABLE_COURSE',100,'USD',1,now())" []) pool
        cfg <- testConfig
        refreshRagIndexWith (\_ -> do
          expectationFailure "Unreachable-only corpus must not reach the embedding adapter"
          pure (Left "unexpected adapter call")) cfg pool `shouldReturn` Right 0
        indexRows pool `shouldReturn` []

      it "sanitizes current course URLs when reading an existing public index entry" $ \pool -> do
        publicCourse pool
        cfg <- testConfig
        _ <- refreshRagIndexWith (pure . Right . vectors) cfg pool
        storedUrls pool (replicate 4 "https://localhost/PRIVATE_CURRENT_URL")
        docs <- retrieveRagContext cfg pool "synthetic course query"
        docs `shouldSatisfy` (not . null)
        T.unwords docs `shouldSatisfy` T.isInfixOf "PUBLIC_COURSE_SENTINEL"
        T.unwords docs `shouldSatisfy` (not . T.isInfixOf "PRIVATE_CURRENT_URL")

      it "rejects unreachable identities even when a course-kind index row ranks them" $ \pool -> do
        runSqlPool (do
          rawExecute
            "INSERT INTO course(slug,title,price_cents,currency,capacity,updated_at) \
            \VALUES ('UPPERCASE','PRIVATE_UNREACHABLE_COURSE',100,'USD',1,now())" []
          rawExecute
            "INSERT INTO rag_chunk(source,source_id,chunk_index,content,metadata,embedding) \
            \VALUES ('course','UPPERCASE',0,'PRIVATE_CACHED','{}', \
            \('[' || repeat('0,',1535) || '1]')::vector)" []
          ) pool
        cfg <- testConfig
        retrieveRagContext cfg pool "synthetic course query" `shouldReturn` []

      it "replaces an empty public corpus without calling the embedding adapter" $ \pool -> do
        cfg <- testConfig
        refreshRagIndexWith (\_ -> do
          expectationFailure "Empty public corpus must not reach an embedding provider"
          pure (Left "unexpected adapter call")) cfg pool `shouldReturn` Right 0
        indexRows pool `shouldReturn` []

      it "filters retired production cohorts before the newest-50 provider limit" $ \pool -> do
        publicCourse pool
        today <- utctDay <$> getCurrentTime
        let threshold = scheduledStart today
        forM_ [1..51 :: Int] $ \n ->
          cohortCourse pool ("produccion-musical-retired-" <> T.pack (show n))
            "PRIVATE_RETIRED_COHORT" [addDays (-1) threshold, addDays 40 threshold]
        cohortCourse pool "produccion-musical-missing" "PRIVATE_NO_SESSION" []
        cohortCourse pool "produccion-musical-current" "PUBLIC_CURRENT_COHORT" [threshold]
        cfg <- testConfig
        sent <- newIORef []
        result <- refreshRagIndexWith (\inputs -> do
          writeIORef sent inputs
          pure (Right (vectors inputs))) cfg pool
        result `shouldBe` Right 2
        inputs <- T.unwords <$> readIORef sent
        inputs `shouldSatisfy` T.isInfixOf "PUBLIC_COURSE_SENTINEL"
        inputs `shouldSatisfy` T.isInfixOf "PUBLIC_CURRENT_COHORT"
        inputs `shouldSatisfy` (not . T.isInfixOf "PRIVATE_")

      it "never embeds a retired, missing-session or production-alias-only corpus" $ \pool -> do
        today <- utctDay <$> getCurrentTime
        cohortCourse pool "produccion-musical-retired" "PRIVATE_RETIRED" [today]
        cohortCourse pool "produccion-musical-missing" "PRIVATE_MISSING" []
        cohortCourse pool "produccion-musical" "PRIVATE_ALIAS" [scheduledStart today]
        cohortCourse pool "configured-production" "PRIVATE_CONFIGURED_ALIAS" [scheduledStart today]
        cfg <- testConfig
        refreshRagIndexWith (\_ -> do
          expectationFailure "Retired or alias course rows must not reach the adapter"
          pure (Left "unexpected adapter call"))
          (cfg { courseDefaultSlug = "configured-production" }) pool `shouldReturn` Right 0
        indexRows pool `shouldReturn` []

      it "stops returning a cohort after its first session loses the public lead time" $ \pool -> do
        today <- utctDay <$> getCurrentTime
        cohortCourse pool "produccion-musical-current" "PUBLIC_CURRENT_COHORT" [scheduledStart today]
        cfg <- testConfig
        _ <- refreshRagIndexWith (pure . Right . vectors) cfg pool
        docs <- retrieveRagContext cfg pool "synthetic cohort query"
        T.unwords docs `shouldSatisfy` T.isInfixOf "PUBLIC_CURRENT_COHORT"
        runSqlPool (rawExecute "UPDATE course_session_model SET date=?"
          [PersistDay (addDays (-1) (scheduledStart today))]) pool
        retrieveRagContext cfg pool "synthetic cohort query" `shouldReturn` []

      it "rejects cached production aliases with future stored sessions" $ \pool -> do
        today <- utctDay <$> getCurrentTime
        forM_ ["produccion-musical", "configured-production"] $ \slug -> do
          cohortCourse pool slug "PRIVATE_ALIAS_METADATA" [scheduledStart today]
          runSqlPool (rawExecute
            "INSERT INTO rag_chunk(source,source_id,chunk_index,content,metadata,embedding) \
            \VALUES ('course',?,0,'PRIVATE_ALIAS_CACHED','{}', \
            \('[' || repeat('0,',1535) || '1]')::vector)" [PersistText slug]) pool
        cfg <- testConfig
        retrieveRagContext (cfg { courseDefaultSlug = "configured-production" }) pool
          "synthetic cohort query" `shouldReturn` []

      forM_ [("spaces", " Produccion-Musical-Current "),
             ("tabs", "\tPRODUCCION-MUSICAL-CURRENT\n"),
             ("Unicode spaces", "\x2003\&Produccion-Musical-Current\x2003")] $
        \(variant, legacy) ->
          it ("never embeds a production collision normalized with " <> variant) $ \pool -> do
            today <- utctDay <$> getCurrentTime
            cohortCourse pool "produccion-musical-current" "PRIVATE_SHADOWED_CANONICAL"
              [scheduledStart today]
            cohortCourse pool legacy "PUBLIC_LEGACY_WINNER" [scheduledStart today]
            runSqlPool (rawExecute
              "UPDATE course SET updated_at=now()+interval '2 days' WHERE slug=?"
              [PersistText legacy]) pool
            cfg <- testConfig
            refreshRagIndexWith (\_ -> do
              expectationFailure "An ambiguous production identity reached the embedding adapter"
              pure (Left "unexpected adapter call")) cfg pool `shouldReturn` Right 0
            indexRows pool `shouldReturn` []

      it "filters production collisions before the newest-50 provider limit" $ \pool -> do
        publicCourse pool
        today <- utctDay <$> getCurrentTime
        forM_ [1..51 :: Int] $ \n -> do
          let slug = "produccion-musical-collision-" <> T.pack (show n)
          cohortCourse pool slug "PRIVATE_SHADOWED_CANONICAL" [scheduledStart today]
          cohortCourse pool (" " <> T.toUpper slug <> " ") "PRIVATE_LEGACY_ROW"
            [scheduledStart today]
        cfg <- testConfig
        sent <- newIORef []
        result <- refreshRagIndexWith (\inputs -> do
          writeIORef sent inputs
          pure (Right (vectors inputs))) cfg pool
        result `shouldBe` Right 1
        inputs <- T.unwords <$> readIORef sent
        inputs `shouldSatisfy` T.isInfixOf "PUBLIC_COURSE_SENTINEL"
        inputs `shouldSatisfy` (not . T.isInfixOf "PRIVATE_")

      it "rejects a cached production identity after a normalized collision appears" $ \pool -> do
        today <- utctDay <$> getCurrentTime
        cohortCourse pool "produccion-musical-current" "PUBLIC_CURRENT_COHORT" [scheduledStart today]
        cfg <- testConfig
        _ <- refreshRagIndexWith (pure . Right . vectors) cfg pool
        docs <- retrieveRagContext cfg pool "synthetic cohort query"
        T.unwords docs `shouldSatisfy` T.isInfixOf "PUBLIC_CURRENT_COHORT"
        cohortCourse pool " Produccion-Musical-Current " "PRIVATE_LEGACY_ROW" [scheduledStart today]
        retrieveRagContext cfg pool "synthetic cohort query" `shouldReturn` []

      it "recovers an unambiguous production identity without blocking ordinary course aliases" $
        \pool -> do
          publicCourse pool
          cohortCourse pool " PUBLIC-COURSE " "PRIVATE_ORDINARY_ALIAS" []
          today <- utctDay <$> getCurrentTime
          cohortCourse pool "produccion-musical-current" "PUBLIC_CURRENT_COHORT" [scheduledStart today]
          cohortCourse pool " Produccion-Musical-Current " "PRIVATE_LEGACY_ROW" [scheduledStart today]
          cfg <- testConfig
          sent <- newIORef []
          let refresh = refreshRagIndexWith (\inputs -> do
                writeIORef sent inputs
                pure (Right (vectors inputs))) cfg pool
          refresh `shouldReturn` Right 1
          runSqlPool (rawExecute
            "DELETE FROM course WHERE slug=' Produccion-Musical-Current '" []) pool
          refresh `shouldReturn` Right 2
          inputs <- T.unwords <$> readIORef sent
          inputs `shouldSatisfy` T.isInfixOf "PUBLIC_CURRENT_COHORT"
          inputs `shouldSatisfy` T.isInfixOf "PUBLIC_COURSE_SENTINEL"
          inputs `shouldSatisfy` (not . T.isInfixOf "PRIVATE_")

      it "purges legacy chunks even when the remaining public index is fresh" $ \pool -> do
        cfg <- testConfig
        runSqlPool (rawExecute
          "UPDATE rag_chunk SET metadata=jsonb_build_object('embeddingSpace','local-v1'::text) WHERE source='course'" []) pool
        ensureRagIndex cfg pool `shouldReturn` Right False
        indexRows pool `shouldReturn` [("course", "PUBLIC_PREVIOUS_INDEX")]

      it "waits the refresh interval after local fallback for the configured Venice model" $ \pool -> do
        local <- testConfig
        let cfg = local { openAiApiKey = Just "synthetic", openAiEmbedModel = "text-embedding-qwen3-8b" }
        runSqlPool (rawExecute
          "UPDATE rag_chunk SET metadata=jsonb_build_object('embeddingSpace','local-v1'::text, 'requestedSpace','venice:text-embedding-qwen3-8b'::text) WHERE source='course'" []) pool
        ensureRagIndex cfg pool `shouldReturn` Right False
        runSqlPool (rawExecute "UPDATE rag_chunk SET updated_at=now()-interval '2 days'" []) pool
        ensureRagIndex cfg pool `shouldReturn` Right True

      it "ranks a local fallback index with a local query vector after Venice recovers" $ \pool -> do
        publicCourse pool
        local <- testConfig
        let cfg = local { openAiApiKey = Just "synthetic", openAiEmbedModel = "text-embedding-qwen3-8b" }
            space = "venice:text-embedding-qwen3-8b"
            recovered inputs = pure (Right (space, vectors inputs))
        ensureRagIndex local pool `shouldReturn` Right True
        runSqlPool (rawExecute
          "UPDATE rag_chunk SET metadata=metadata || jsonb_build_object('requestedSpace','venice:text-embedding-qwen3-8b'::text) WHERE source='course'" []) pool
        fallbackDocs <- retrieveRagContextWith recovered cfg pool "synthetic course query"
        T.unwords fallbackDocs `shouldSatisfy` T.isInfixOf "PUBLIC_COURSE_SENTINEL"
        runSqlPool (rawExecute
          "UPDATE rag_chunk SET metadata=metadata || jsonb_build_object('embeddingSpace','venice:text-embedding-qwen3-8b'::text) WHERE source='course'" []) pool
        providerDocs <- retrieveRagContextWith recovered cfg pool "synthetic course query"
        T.unwords providerDocs `shouldSatisfy` T.isInfixOf "PUBLIC_COURSE_SENTINEL"
        runSqlPool (rawExecute
          "UPDATE rag_chunk SET metadata=metadata || jsonb_build_object('embeddingSpace','other-space'::text) WHERE source='course'" []) pool
        retrieveRagContextWith recovered cfg pool "synthetic course query" `shouldReturn` []

      it "rebuilds a fresh index lacking the configured embedding space" $ \pool -> do
        publicCourse pool
        cfg <- testConfig
        ensureRagIndex cfg pool `shouldReturn` Right True
        docs <- retrieveRagContext cfg pool "synthetic course query"
        T.unwords docs `shouldSatisfy` T.isInfixOf "PUBLIC_COURSE_SENTINEL"
        ensureRagIndex cfg pool `shouldReturn` Right False

      it "purges legacy chunks before rejecting invalid embedding configuration" $ \pool -> do
        cfg <- testConfig
        result <- refreshRagIndexWith (\_ -> do
          expectationFailure "Invalid configuration must not reach the provider"
          pure (Left "unexpected adapter call"))
          (cfg { openAiEmbedModel = "invalid-synthetic-model" }) pool
        result `shouldSatisfy` either (const True) (const False)
        indexRows pool `shouldReturn` [("course", "PUBLIC_PREVIOUS_INDEX")]

      it "refuses provider admission when legacy cleanup fails" $ \pool -> do
        publicCourse pool
        cfg <- testConfig
        previousRows <- indexRows pool
        called <- newIORef False
        runSqlPool (do
          rawExecute
            "CREATE FUNCTION reject_cleanup() RETURNS trigger LANGUAGE plpgsql AS $$ \
            \BEGIN RAISE EXCEPTION 'synthetic cleanup refusal'; END $$" []
          rawExecute
            "CREATE TRIGGER reject_cleanup BEFORE DELETE ON rag_chunk \
            \FOR EACH ROW EXECUTE FUNCTION reject_cleanup()" []
          ) pool
        refreshRagIndexWith (\inputs -> do
          writeIORef called True
          pure (Right (vectors inputs))) cfg pool
          `shouldThrow` (\err -> sqlState (err :: SqlError) == "P0001")
        readIORef called `shouldReturn` False
        indexRows pool `shouldReturn` previousRows

      it "preserves the previous public index and purges legacy chunks on provider refusal" $ \pool -> do
        publicCourse pool
        cfg <- testConfig
        previousRows <- filter ((== "course") . fst) <$> indexRows pool
        refreshRagIndexWith (\_ -> pure (Left "synthetic provider refusal")) cfg pool
          `shouldReturn` Left "synthetic provider refusal"
        indexRows pool `shouldReturn` previousRows

      it "preserves the previous public index on an incomplete embedding response" $ \pool -> do
        publicCourse pool
        cfg <- testConfig
        previousRows <- filter ((== "course") . fst) <$> indexRows pool
        refreshRagIndexWith (\_ -> pure (Right [])) cfg pool
          `shouldReturn` Left "Embedding response size mismatch"
        indexRows pool `shouldReturn` previousRows

      it "rolls back public replacement while retaining legacy cleanup on insertion failure" $ \pool -> do
        publicCourse pool
        cfg <- testConfig
        previousRows <- filter ((== "course") . fst) <$> indexRows pool
        runSqlPool (rawExecute
          "ALTER TABLE rag_chunk ADD CONSTRAINT synthetic_refusal CHECK (source_id <> 'public-course')"
          []) pool
        refreshRagIndexWith (pure . Right . vectors) cfg pool
          `shouldThrow` (\err -> sqlState (err :: SqlError) == "23514")
        indexRows pool `shouldReturn` previousRows

vectors :: [Text] -> [[Double]]
vectors = map (const (1 : replicate 1535 0))

testConfig :: IO AppConfig
testConfig = do
  cfg <- loadConfig
  pure cfg { openAiApiKey = Nothing, openAiEmbedModel = "text-embedding-3-small", ragChunkWords = 1000,
             ragChunkOverlap = 0 }

-- A nonce schema survives pool connection replacement on SQL errors. Each
-- connection restores its search_path; no shared fixture rows are changed.
withFixture :: String -> ActionWith ConnectionPool -> IO ()
withFixture connection action = do
  suffix <- T.replace "-" "" . UUID.toText <$> UUID.nextRandom
  let schema = "rag_index_fixture_" <> T.unpack suffix
      query = fromString :: String -> PG.Query
  bracket (PG.connectPostgreSQL (BS.pack connection)) PG.close $ \admin ->
    bracket
      (PG.execute_ admin (query ("CREATE SCHEMA " <> schema)))
      (\_ -> void (PG.execute_ admin (query ("DROP SCHEMA " <> schema <> " CASCADE")))) $
      \_ -> bracket
        (runNoLoggingT (createPostgresqlPoolModified
          (\conn -> void (PG.execute_ conn (query ("SET search_path TO " <> schema <> ", public"))))
          (BS.pack connection) 1))
        destroyAllResources $ \pool -> do
          runSqlPool (do
            rawExecute "CREATE TABLE course (LIKE public.course INCLUDING DEFAULTS)" []
            rawExecute
              ("CREATE TABLE course_session_model "
                <> "(LIKE public.course_session_model INCLUDING DEFAULTS)")
              []
            rawExecute "CREATE TABLE rag_chunk (LIKE public.rag_chunk INCLUDING DEFAULTS)" []
            rawExecute
              "CREATE TABLE studio_brain_entry (LIKE public.studio_brain_entry INCLUDING DEFAULTS)" []
            rawExecute
              "INSERT INTO studio_brain_entry(title,body,active) \
              \VALUES ('PRIVATE_TITLE','PRIVATE_STUDIO_NOTE',true)" []
            rawExecute
              "INSERT INTO rag_chunk(source,source_id,chunk_index,content,metadata,embedding) \
              \VALUES ('studio_brain','legacy',0,'PRIVATE_LEGACY_INDEX','{}', \
              \('[' || repeat('0,',1535) || '1]')::vector)" []
            rawExecute
              "INSERT INTO rag_chunk(source,source_id,chunk_index,content,metadata,embedding) \
              \VALUES ('course','previous-public',0,'PUBLIC_PREVIOUS_INDEX','{}', \
              \('[' || repeat('0,',1535) || '1]')::vector)" []
            ) pool
          action pool

publicCourse :: ConnectionPool -> IO ()
publicCourse = runSqlPool (rawExecute
  "INSERT INTO course(slug,title,price_cents,currency,capacity,updated_at) \
  \VALUES ('public-course','PUBLIC_COURSE_SENTINEL',15000,'USD',12,now())" [])

cohortCourse :: ConnectionPool -> Text -> Text -> [Day] -> IO ()
cohortCourse pool slug title dates = flip runSqlPool pool $ do
  rows <- rawSql
    "INSERT INTO course(slug,title,price_cents,currency,capacity,updated_at) \
    \VALUES (?,?,15000,'USD',12,now()+interval '1 day') RETURNING id"
    [PersistText slug, PersistText title] :: SqlPersistT IO [Single Int64]
  case rows of
    [Single courseId] -> forM_ dates $ \date -> rawExecute
      "INSERT INTO course_session_model(course_id,label,date) VALUES (?,'synthetic session',?)"
      [PersistInt64 courseId, PersistDay date]
    _ -> error "Synthetic course insert must return one identity"

storedUrls :: ConnectionPool -> [Text] -> IO ()
storedUrls pool urls = runSqlPool (rawExecute
  "UPDATE course SET location_map_url=?,whatsapp_cta_url=?,landing_url=?,instructor_avatar_url=? \
  \WHERE slug='public-course'" (map PersistText urls)) pool

indexRows :: ConnectionPool -> IO [(Text, Text)]
indexRows pool = do
  rows <- runSqlPool (rawSql "SELECT source,content FROM rag_chunk ORDER BY source,content" []) pool
  pure [(source, content) | (Single source, Single content) <- rows]

-- A start date on the published schedule that is still open for enrolment.
scheduledStart :: Day -> Day
scheduledStart = ProductionCourse.offeredProductionCourseStartDate
