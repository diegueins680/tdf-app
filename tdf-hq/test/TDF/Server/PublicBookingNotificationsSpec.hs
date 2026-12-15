{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
module TDF.Server.PublicBookingNotificationsSpec (spec) where

import Data.Time (UTCTime(..), fromGregorian, secondsToDiffTime)
import Database.Persist.Sql (toSqlKey)
import qualified Data.Text as T
import Test.Hspec
import TDF.Email (courseRegistrationAdminPath, publicCourseRegistrationStaffContent, publicTrialRequestReceivedContent, publicTrialRequestStaffContent)
import TDF.Server.PublicBookingNotifications (PublicCourseRegistration(..), courseAlertLabels, courseRegistrationAlert, courseStartLabel, parseAlertPartyIds, resolveAlertRecipients, trialPreferredTimeLabels)
import qualified TDF.ModelsExtra as ME
import qualified TDF.Routes.Courses as Courses
import qualified TDF.Trials.Models as Trials

spec :: Spec
spec = do
  alertRecipientsSpec
  trialRequestAlertSpec
  courseRegistrationAlertSpec

-- SCHOOL-PUBLIC-INTAKE-001
trialRequestAlertSpec :: Spec
trialRequestAlertSpec = describe "public trial request alert" $ do
  let at day hour minute = UTCTime (fromGregorian 2026 12 day) (secondsToDiffTime (hour * 3600 + minute * 60))
      request second third = Trials.TrialRequest
        { Trials.trialRequestPartyId = toSqlKey 594
        , Trials.trialRequestSubjectId = toSqlKey 2
        , Trials.trialRequestPref1Start = at 4 14 30
        , Trials.trialRequestPref1End = at 4 15 15
        , Trials.trialRequestPref2Start = second
        , Trials.trialRequestPref2End = fmap (const (at 5 1 0)) second
        , Trials.trialRequestPref3Start = third
        , Trials.trialRequestPref3End = Nothing
        , Trials.trialRequestNotes = Nothing
        , Trials.trialRequestStatus = "Requested"
        , Trials.trialRequestAssignedTeacherId = Nothing
        , Trials.trialRequestAssignedAt = Nothing
        , Trials.trialRequestCreatedAt = at 1 0 0
        }
  it "labels the only preferred time in Ecuador time" $
    trialPreferredTimeLabels (request Nothing Nothing) `shouldBe` ["2026-12-04 09:30 (hora Ecuador)"]
  it "keeps every preferred time in order, crossing the date line with the offset" $
    trialPreferredTimeLabels (request (Just (at 5 0 15)) (Just (at 7 22 0)))
      `shouldBe` ["2026-12-04 09:30 (hora Ecuador)", "2026-12-04 19:15 (hora Ecuador)", "2026-12-07 17:00 (hora Ecuador)"]
  it "tells the person the class is not confirmed and repeats what they asked for" $ do
    let (subject, _, body) = publicTrialRequestReceivedContent "Producción Musical" ["2026-12-04 09:30 (hora Ecuador)"] (Just "Tengo Ableton")
    subject `shouldBe` "Recibimos tu solicitud de clase de prueba - Producción Musical"
    body `shouldSatisfy` any (T.isInfixOf "aún no está confirmada")
    body `shouldSatisfy` elem "Materia: Producción Musical"
    body `shouldSatisfy` elem "Horario solicitado: 2026-12-04 09:30 (hora Ecuador)"
    drop (length body - 2) body `shouldBe` ["Tu mensaje:", "Tengo Ableton"]
  it "gives staff the person, the contact, every preferred time and where to answer" $ do
    let (subject, _, body) = publicTrialRequestStaffContent "https://tdf.example/escuela/trial-lessons" "DJ"
          ["a", "b"] "Ana Pérez" "ana@example.com · +593900000000" Nothing
    subject `shouldBe` "Nueva solicitud de clase de prueba: DJ · Ana Pérez"
    body `shouldSatisfy` elem "Horarios solicitados, en orden de preferencia:"
    filter (T.isPrefixOf "- ") body `shouldBe` ["- a", "- b"]
    body `shouldSatisfy` elem "Cliente: Ana Pérez"
    body `shouldSatisfy` elem "Contacto: ana@example.com · +593900000000"
    body `shouldSatisfy` elem "Mensaje: —"
    last body `shouldBe` "Ver solicitudes: https://tdf.example/escuela/trial-lessons"

-- COURSE-SIGNUP-STAFF-ALERT-001
courseRegistrationAlertSpec :: Spec
courseRegistrationAlertSpec = describe "public course registration alert" $ do
  it "starts at the earliest session at the course's start hour" $
    courseStartLabel 8 [fromGregorian 2026 12 26, fromGregorian 2026 12 19, fromGregorian 2027 1 2]
      `shouldBe` "2026-12-19 08:00 (hora Ecuador)"
  it "says so when the course has no session dates" $
    courseStartLabel 8 [] `shouldBe` "sin fechas publicadas"
  it "opens the registration's dossier in its course, with the slug encoded" $ do
    courseRegistrationAdminPath 25 "produccion-musical-dic-19-2026"
      `shouldBe` "/configuracion/inscripciones-curso?registration=25&slug=produccion-musical-dic-19-2026"
    courseRegistrationAdminPath 7 "a b&c" `shouldBe` "/configuracion/inscripciones-curso?registration=7&slug=a%20b%26c"
  let registration status = ME.CourseRegistration
        { ME.courseRegistrationCourseSlug = "produccion-musical-dic-19-2026"
        , ME.courseRegistrationPartyId = Nothing
        , ME.courseRegistrationFullName = Just "Ana Pérez"
        , ME.courseRegistrationEmail = Just "ana@example.com"
        , ME.courseRegistrationPhoneE164 = Just "+593900000000"
        , ME.courseRegistrationSource = "landing"
        , ME.courseRegistrationStatus = status
        , ME.courseRegistrationAdminNotes = Nothing
        , ME.courseRegistrationHowHeard = Nothing
        , ME.courseRegistrationUtmSource = Nothing
        , ME.courseRegistrationUtmMedium = Nothing
        , ME.courseRegistrationUtmCampaign = Nothing
        , ME.courseRegistrationUtmContent = Nothing
        , ME.courseRegistrationStripePaymentIntentId = Nothing
        , ME.courseRegistrationStripeSubscriptionId = Nothing
        , ME.courseRegistrationSubscriptionStatus = Nothing
        , ME.courseRegistrationCreatedAt = UTCTime (fromGregorian 2026 11 20) 0
        , ME.courseRegistrationUpdatedAt = UTCTime (fromGregorian 2026 11 20) 0
        }
  it "alerts from the saved registration whichever path saved it (lead, checkout or replay)" $ do
    let Just alert = courseRegistrationAlert 25 (registration "pending_payment")
          (Just ("Producción Musical", "2026-12-19 08:00 (hora Ecuador)"))
    pcrRegistrationId alert `shouldBe` 25
    pcrCourseSlug alert `shouldBe` "produccion-musical-dic-19-2026"
    pcrCourseTitle alert `shouldBe` "Producción Musical"
    pcrStartsAt alert `shouldBe` "2026-12-19 08:00 (hora Ecuador)"
    pcrCustomerName alert `shouldBe` Just "Ana Pérez"
    pcrCustomerEmail alert `shouldBe` Just "ana@example.com"
    pcrCustomerPhone alert `shouldBe` Just "+593900000000"
    pcrSource alert `shouldBe` "landing"
  it "falls back to the slug when the course metadata cannot load" $ do
    let Just alert = courseRegistrationAlert 25 (registration "held") Nothing
    pcrCourseTitle alert `shouldBe` "produccion-musical-dic-19-2026"
    pcrStartsAt alert `shouldBe` "fecha por confirmar"
  let cohort slugText titleText day = Courses.CourseMetadata
        { Courses.slug = slugText, Courses.title = titleText, Courses.subtitle = "", Courses.format = ""
        , Courses.duration = "", Courses.price = 150, Courses.currency = "USD", Courses.capacity = 12
        , Courses.remaining = 12, Courses.sessionStartHour = 8, Courses.sessionDurationHours = 4
        , Courses.locationLabel = "", Courses.locationMapUrl = "", Courses.daws = [], Courses.includes = []
        , Courses.instructorName = Nothing, Courses.instructorBio = Nothing, Courses.instructorAvatarUrl = Nothing
        , Courses.sessions = [Courses.CourseSession "Sesión 1" day], Courses.syllabus = []
        , Courses.whatsappCtaUrl = "", Courses.landingUrl = "", Courses.checkoutTerms = Nothing
        }
      closedSlug = "produccion-musical-nov-28-2026"
  it "names a closed cohort by its own metadata, not the course now on offer" $
    courseAlertLabels closedSlug (cohort closedSlug "Producción Musical (28 nov)" (fromGregorian 2026 11 28))
      `shouldBe` Just ("Producción Musical (28 nov)", "2026-11-28 08:00 (hora Ecuador)")
  it "refuses metadata a public lookup redirected to another cohort" $
    courseAlertLabels closedSlug (cohort "produccion-musical-dic-19-2026" "Producción Musical (19 dic)" (fromGregorian 2026 12 19))
      `shouldBe` Nothing
  it "does not alert for a cancelled registration" $
    fmap pcrRegistrationId (courseRegistrationAlert 25 (registration "Cancelled") Nothing) `shouldBe` Nothing
  it "tells staff the seat is unpaid and how to reach the person" $ do
    let (subject, _, body) = publicCourseRegistrationStaffContent "https://tdf.example/r" "Producción Musical"
          "2026-12-19 08:00 (hora Ecuador)" "Ana Pérez" "ana@example.com · +593900000000" "landing"
    subject `shouldBe` "Nueva inscripción al curso: Producción Musical · Ana Pérez"
    body `shouldSatisfy` any (T.isInfixOf "pendiente de pago")
    body `shouldSatisfy` elem "Inicio: 2026-12-19 08:00 (hora Ecuador)"
    body `shouldSatisfy` elem "Contacto: ana@example.com · +593900000000"
    last body `shouldBe` "Ver inscripción: https://tdf.example/r"

alertRecipientsSpec :: Spec
alertRecipientsSpec = describe "PUBLIC_BOOKING_ALERT_PARTY_IDS" $ do
  it "reads comma- and space-separated party ids in order without duplicates" $
    parseAlertPartyIds " 9, 43 ,57 9" `shouldBe` [9, 43, 57]
  it "ignores blank, non-numeric and non-positive entries" $
    parseAlertPartyIds "9,,abc,-4,0, 12x" `shouldBe` [9]
  it "yields no ids for an empty value so role recipients apply" $
    parseAlertPartyIds "  " `shouldBe` []
  it "accepts the largest PostgreSQL bigint and ignores overflow" $
    parseAlertPartyIds "9223372036854775807,9223372036854775808" `shouldBe` [maxBound]
  it "keeps known configured parties in order and skips missing ones" $ do
    let findParty key = pure (lookup key [(9 :: Int, 'a'), (43, 'b')])
    result <- resolveAlertRecipients findParty (fail "unexpected fallback") [43, 99, 9]
    result `shouldBe` [(43, 'b'), (9, 'a')]
  it "uses role recipients when every configured party is missing" $ do
    let findParty key = pure (lookup key [(9 :: Int, 'a')])
    result <- resolveAlertRecipients findParty (pure [9]) [98, 99]
    result `shouldBe` [(9, 'a')]
