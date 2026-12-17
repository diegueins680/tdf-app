{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
-- | Notifications a newly created public booking request sends
-- (BOOK-PUBLIC-INTAKE-001).
module TDF.Server.PublicBookingNotifications
  ( notifyPublicBookingRequest
  , notifyPublicTrialRequest
  , notifyPublicCourseRegistration
  , PublicCourseRegistration(..)
  , courseRegistrationAlert
  , courseAlertLabels
  , courseStartLabel
  , trialPreferredTimeLabels
  , resolveAlertRecipients
  , parseAlertPartyIds
  ) where

import           Control.Applicative ((<|>))
import           Control.Concurrent (forkIO)
import           Control.Exception (SomeException, displayException, try)
import           Control.Monad (forM_, mfilter, unless, void)
import           Data.Char (isDigit)
import           Data.Int (Int64)
import           Data.List (nub)
import           Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time (Day, TimeOfDay(..), UTCTime, getCurrentTime, hoursToTimeZone, utcToLocalTime)
import           Data.Time.Format (defaultTimeLocale, formatTime)
import           Database.Persist (PersistValue(PersistText), count, get, insert_, (==.))
import           Database.Persist.Sql (Single, SqlPersistT, rawSql, runSqlPool, toSqlKey)
import           System.Environment (lookupEnv)
import           System.IO (hPutStrLn, stderr)
import           Text.Read (readMaybe)

import           TDF.Catalog.Security (selectCanonicalPartyIdsByRole)
import           TDF.DB (Env(..))
import qualified TDF.DTO as DTO
import           TDF.Email (courseRegistrationAdminPath)
import qualified TDF.Email.Service as EmailSvc
import qualified TDF.LogBuffer as LogBuf
import qualified TDF.ModelsExtra as ME
import qualified TDF.Routes.Courses as Courses
import           TDF.Models (Party, PartyId)
import qualified TDF.Models as M
import qualified TDF.Trials.Models as Trials
import           TDF.WhatsApp.History (OutgoingWhatsAppRecord(..), recordOutgoingWhatsAppMessage)
import           TDF.WhatsApp.Transport (WhatsAppEnv, loadWhatsAppEnv, sendWhatsAppTemplateIO, sendWhatsAppTextIO)

-- | A public booking request must reach both sides: the customer gets a
-- receipt and studio staff (admin/manager/studio manager) get an in-app
-- notification, an email and a WhatsApp alert. Each delivery is best-effort,
-- and the external ones are sent off the request thread, so a mail or WhatsApp
-- outage or delay never turns an accepted request into an error for the
-- customer.
--
-- WhatsApp only delivers business-initiated free-form text inside an open
-- 24-hour window, so staff alerts use the approved template named by
-- WHATSAPP_STAFF_ALERT_TEMPLATE (body variables: 1 service, 2 customer,
-- 3 start, 4 contact; language WHATSAPP_STAFF_ALERT_TEMPLATE_LANGUAGE,
-- default es) when it is configured, and free-form text otherwise.
--
-- Staff recipients are the parties listed in PUBLIC_BOOKING_ALERT_PARTY_IDS
-- (comma-separated party ids) when it names at least one; otherwise every
-- active Admin, Manager and StudioManager.
notifyPublicBookingRequest :: Env -> DTO.BookingDTO -> Text -> Text -> Maybe Text -> IO ()
notifyPublicBookingRequest env booking customerName customerEmail mPhone = do
  let DTO.BookingDTO
        { DTO.bookingId = bookingKey
        , DTO.title = bookingTitle
        , DTO.serviceType = mServiceType
        , DTO.startsAt = bookingStart
        , DTO.notes = details
        , DTO.resources = bookingResources
        } = booking
      -- Only a request that was allocated rooms or resources occupies its slot.
      holdsSlot = not (null bookingResources)
      serviceLabel = fromMaybe bookingTitle mServiceType
      startLabel = ecuadorTimeLabel bookingStart
      contact = customerEmail <> maybe "" (" · " <>) mPhone
  deliverPublicRequestAlert env PublicRequestAlert
    { alertNotifType = "public_booking_request"
    , alertTargetType = "booking"
    , alertTargetId = fromIntegral bookingKey
    , alertTargetKey = Nothing
    , alertLogScope = "[Bookings]"
    , alertLogSubject = "booking " <> T.pack (show bookingKey)
    , alertOncePerTarget = False
    , alertServiceLabel = serviceLabel
    , alertStartLabel = startLabel
    , alertCustomerName = customerName
    , alertContact = contact
    , alertDetails = details
    , alertStaffHint = "Revisa la agenda en TDF HQ (/estudio/calendario)."
    , alertWhatsAppSource = "public_booking_request_staff_alert"
    , alertEmailStaff = \emailSvc staffName staffEmail ->
        EmailSvc.sendPublicBookingRequestStaff emailSvc staffName staffEmail
          serviceLabel startLabel customerName contact holdsSlot details
    , alertEmailCustomer = \emailSvc ->
        EmailSvc.sendPublicBookingRequestReceived emailSvc customerName customerEmail
          serviceLabel startLabel holdsSlot details
    }

-- | A trial class request made from the public site reaches both sides the
-- same way a booking request does (SCHOOL-PUBLIC-INTAKE-001): the person gets a
-- receipt, and staff get an in-app notification, an email and a WhatsApp
-- alert. It reads the saved request, so it must run after the request's
-- transaction commits. A request alerts once: a retried submission that
-- returns the saved request finds the staff notifications and sends nothing.
notifyPublicTrialRequest :: Env -> Int -> IO ()
notifyPublicTrialRequest env@Env{envPool = pool} requestId = do
  let requestKey = toSqlKey (fromIntegral requestId) :: Trials.TrialRequestId
  loaded <- try $ flip runSqlPool pool $ do
    mRequest <- get requestKey
    case mRequest of
      Nothing -> pure Nothing
      Just request -> do
        mParty <- get (Trials.trialRequestPartyId request)
        mSubject <- get (Trials.trialRequestSubjectId request)
        pure ((,,) request <$> mParty <*> mSubject)
  case loaded :: Either SomeException (Maybe (Trials.TrialRequest, Party, Trials.Subject)) of
    Left err -> warn ("load: " <> T.pack (displayException err))
    Right Nothing -> warn "request, person or subject not found"
    Right (Just (request, party, subject)) -> do
      let subjectName = Trials.subjectName subject
          customerName = M.partyDisplayName party
          mEmail = nonBlankText (M.partyPrimaryEmail party)
          mPhone = nonBlankText (M.partyWhatsapp party) <|> nonBlankText (M.partyPrimaryPhone party)
          contact = T.intercalate " · " (maybe [] pure mEmail <> maybe [] pure mPhone)
          preferredTimes = trialPreferredTimeLabels request
          startLabel = case preferredTimes of
            [] -> "sin horario"
            [only] -> only
            first : others -> first <> " (+" <> T.pack (show (length others)) <> " alternativas)"
          notes = nonBlankText (Trials.trialRequestNotes request)
      deliverPublicRequestAlert env PublicRequestAlert
        { alertNotifType = "public_trial_request"
        , alertTargetType = "trial_request"
        , alertTargetId = requestId
        , alertTargetKey = Nothing
        , alertLogScope = "[Trials]"
        , alertLogSubject = "trial request " <> T.pack (show requestId)
        , alertOncePerTarget = True
        , alertServiceLabel = "Clase de prueba · " <> subjectName
        , alertStartLabel = startLabel
        , alertCustomerName = customerName
        , alertContact = contact
        , alertDetails = notes
        , alertStaffHint = "Asigna profesor y confirma en TDF HQ (/escuela/trial-lessons)."
        , alertWhatsAppSource = "public_trial_request_staff_alert"
        , alertEmailStaff = \emailSvc staffName staffEmail ->
            EmailSvc.sendPublicTrialRequestStaff emailSvc staffName staffEmail
              subjectName preferredTimes customerName contact notes
        , alertEmailCustomer = \emailSvc -> forM_ mEmail $ \customerEmail ->
            EmailSvc.sendPublicTrialRequestReceived emailSvc customerName customerEmail
              subjectName preferredTimes notes
        }
  where
    warn detail = do
      let msg = "[Trials] Failed to alert (trial request " <> T.pack (show requestId) <> "): " <> detail
      hPutStrLn stderr (T.unpack msg)
      LogBuf.addLog LogBuf.LogWarning msg

-- | What a new course sign-up tells staff. The handler has all of it at hand
-- after the registration commits, so nothing is read again.
data PublicCourseRegistration = PublicCourseRegistration
  { pcrRegistrationId  :: Int
  , pcrCourseSlug            :: Text
  , pcrCourseTitle           :: Text
  , pcrStartsAt        :: Text
  , pcrCustomerName    :: Maybe Text
  , pcrCustomerEmail   :: Maybe Text
  , pcrCustomerPhone   :: Maybe Text
  , pcrSource          :: Text
  }

-- | A course sign-up reaches staff the way a trial class request does
-- (COURSE-SIGNUP-STAFF-ALERT-001): the staff recipients get an in-app
-- notification, an email and a WhatsApp alert, once per registration. The
-- person already got the course confirmation email from the handler, so no
-- receipt is sent here. It must run after the registration's transaction
-- commits; a keyed replay calls it again and finds the earlier alert.
notifyPublicCourseRegistration :: Env -> PublicCourseRegistration -> IO ()
notifyPublicCourseRegistration env registration =
  deliverPublicRequestAlert env PublicRequestAlert
    { alertNotifType = "public_course_registration"
    , alertTargetType = "course_registration"
    , alertTargetId = registrationId
    , alertTargetKey = Just slug
    , alertLogScope = "[Courses]"
    , alertLogSubject = "course registration " <> T.pack (show registrationId)
    , alertOncePerTarget = True
    , alertServiceLabel = "Curso · " <> title
    , alertStartLabel = startLabel
    , alertCustomerName = customerName
    , alertContact = contact
    , alertDetails = Nothing
    , alertStaffHint = "Confirma el cupo y el pago en TDF HQ (" <> courseRegistrationAdminPath registrationId slug <> ")."
    , alertWhatsAppSource = "public_course_registration_staff_alert"
    , alertEmailStaff = \emailSvc staffName staffEmail ->
        EmailSvc.sendPublicCourseRegistrationStaff emailSvc staffName staffEmail
          registrationId slug title startLabel customerName contact source
    , alertEmailCustomer = \_ -> pure ()
    }
  where
    PublicCourseRegistration
      { pcrRegistrationId = registrationId
      , pcrCourseSlug = slug
      , pcrCourseTitle = title
      , pcrStartsAt = startLabel
      , pcrCustomerName = mName
      , pcrCustomerEmail = mEmail
      , pcrCustomerPhone = mPhone
      , pcrSource = source
      } = registration
    contactParts = catMaybes [nonBlankText mEmail, nonBlankText mPhone]
    customerName = fromMaybe (fromMaybe "Sin nombre" (listToMaybe contactParts)) (nonBlankText mName)
    contact = if null contactParts then "sin contacto" else T.intercalate " · " contactParts

-- | The staff alert for a saved registration, whichever public path saved it
-- (lead, checkout, or a keyed replay of either). The course title and start
-- label come from the course metadata when it loads; otherwise the slug
-- stands in. A cancelled registration alerts no one.
courseRegistrationAlert :: Int -> ME.CourseRegistration -> Maybe (Text, Text) -> Maybe PublicCourseRegistration
courseRegistrationAlert registrationId registration mCourse
  | T.toLower (ME.courseRegistrationStatus registration) == "cancelled" = Nothing
  | otherwise = Just PublicCourseRegistration
      { pcrRegistrationId = registrationId
      , pcrCourseSlug = slug
      , pcrCourseTitle = maybe slug fst mCourse
      , pcrStartsAt = maybe "fecha por confirmar" snd mCourse
      , pcrCustomerName = ME.courseRegistrationFullName registration
      , pcrCustomerEmail = ME.courseRegistrationEmail registration
      , pcrCustomerPhone = ME.courseRegistrationPhoneE164 registration
      , pcrSource = ME.courseRegistrationSource registration
      }
  where
    slug = ME.courseRegistrationCourseSlug registration

-- | The title and start label of the cohort a registration was saved under.
-- Only metadata of that exact slug counts: public course lookups send a closed
-- production cohort to the one now on offer, and an alert retried after the
-- cohort closed must still name the course the person signed up for.
courseAlertLabels :: Text -> Courses.CourseMetadata -> Maybe (Text, Text)
courseAlertLabels savedSlug Courses.CourseMetadata
  { Courses.slug = metaSlug
  , Courses.title = metaTitle
  , Courses.sessionStartHour = startHour
  , Courses.sessions = metaSessions
  }
  | canonical metaSlug /= canonical savedSlug = Nothing
  | otherwise = Just
      ( metaTitle
      , courseStartLabel startHour (map (\Courses.CourseSession{ Courses.date = d } -> d) metaSessions)
      )
  where
    canonical = T.toLower . T.strip

-- | The course's first session in Ecuador time, from its session dates and
-- the hour sessions start.
courseStartLabel :: Int -> [Day] -> Text
courseStartLabel startHour days = case days of
  [] -> "sin fechas publicadas"
  _ -> T.pack (formatTime defaultTimeLocale "%Y-%m-%d" (minimum days))
         <> " " <> T.pack (formatTime defaultTimeLocale "%H:00" (TimeOfDay (max 0 (min 23 startHour)) 0 0))
         <> " (hora Ecuador)"

-- | The request's preferred start times in Ecuador time, in order of preference.
trialPreferredTimeLabels :: Trials.TrialRequest -> [Text]
trialPreferredTimeLabels request = map ecuadorTimeLabel $
  Trials.trialRequestPref1Start request
    : catMaybes [Trials.trialRequestPref2Start request, Trials.trialRequestPref3Start request]

ecuadorTimeLabel :: UTCTime -> Text
ecuadorTimeLabel time =
  T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M" (utcToLocalTime (hoursToTimeZone (-5)) time))
    <> " (hora Ecuador)"

nonBlankText :: Maybe Text -> Maybe Text
nonBlankText = mfilter (not . T.null) . fmap T.strip

-- | What differs between the kinds of public request that alert staff.
data PublicRequestAlert = PublicRequestAlert
  { alertNotifType      :: Text
  , alertTargetType     :: Text
  , alertTargetId       :: Int
  , alertTargetKey      :: Maybe Text
    -- ^ Extra typed identity the web link needs (a course slug), if any.
  , alertLogScope       :: Text
  , alertLogSubject     :: Text
  , alertOncePerTarget  :: Bool
    -- ^ Skip every delivery when staff were already notified about this target.
  , alertServiceLabel   :: Text
  , alertStartLabel     :: Text
  , alertCustomerName   :: Text
  , alertContact        :: Text
  , alertDetails        :: Maybe Text
  , alertStaffHint      :: Text
  , alertWhatsAppSource :: Text
  , alertEmailStaff     :: EmailSvc.EmailService -> Text -> Text -> IO ()
  , alertEmailCustomer  :: EmailSvc.EmailService -> IO ()
  }

deliverPublicRequestAlert :: Env -> PublicRequestAlert -> IO ()
deliverPublicRequestAlert Env{envPool = pool, envConfig = cfg} PublicRequestAlert
  { alertNotifType = notifType
  , alertTargetType = targetType
  , alertTargetId = targetId
  , alertTargetKey = targetKey
  , alertLogScope = logScope
  , alertLogSubject = logSubject
  , alertOncePerTarget = oncePerTarget
  , alertServiceLabel = serviceLabel
  , alertStartLabel = startLabel
  , alertCustomerName = customerName
  , alertContact = contact
  , alertDetails = details
  , alertStaffHint = staffHint
  , alertWhatsAppSource = whatsAppSource
  , alertEmailStaff = emailStaff
  , alertEmailCustomer = emailCustomer
  } = do
  now <- getCurrentTime
  let emailSvc = EmailSvc.mkEmailService cfg
      logFailure :: Text -> Either SomeException () -> IO ()
      logFailure label result = case result of
        Left err -> logWarning (label <> ": " <> T.pack (displayException err))
        Right () -> pure ()
      logWarning :: Text -> IO ()
      logWarning detail = do
        let msg = logScope <> " Failed to " <> detail <> " (" <> logSubject <> ")"
        hPutStrLn stderr (T.unpack msg)
        LogBuf.addLog LogBuf.LogWarning msg
  configuredRecipients <- maybe [] (parseAlertPartyIds . T.pack) <$> lookupEnv "PUBLIC_BOOKING_ALERT_PARTY_IDS"
  -- The lock and the check make a repeated call for the same target a no-op:
  -- the first call's staff notifications are the record that it was alerted.
  staffResult <- (try $ flip runSqlPool pool $ do
    alreadyAlerted <- if not oncePerTarget then pure False else do
      _ <- rawSql "SELECT 1::bigint FROM pg_advisory_xact_lock(hashtextextended(? || ':' || ?, 0))"
        [PersistText notifType, PersistText (T.pack (show targetId))] :: SqlPersistT IO [Single Int64]
      (> 0) <$> count
        [ M.NotificationNotifType ==. notifType
        , M.NotificationTargetType ==. Just targetType
        , M.NotificationTargetId ==. Just targetId
        ]
    if alreadyAlerted then pure Nothing else do
      staff <- resolveAlertRecipients get
        (nub . concat <$> mapM selectCanonicalPartyIdsByRole [M.Admin, M.Manager, M.StudioManager])
        (map toSqlKey configuredRecipients :: [PartyId])
      forM_ staff $ \(recipient, _) -> insert_ M.Notification
        { M.notificationRecipientPartyId = recipient
        , M.notificationNotifType = notifType
        , M.notificationTitle = "Nueva solicitud: " <> serviceLabel
        , M.notificationBody = customerName <> " · " <> startLabel <> " · " <> contact
        , M.notificationTargetType = Just targetType
        , M.notificationTargetId = Just targetId
        , M.notificationTargetKey = targetKey
        , M.notificationIsRead = False
        , M.notificationCreatedAt = now
        }
      pure (Just staff)) :: IO (Either SomeException (Maybe [(PartyId, Party)]))
  mStaff <- case staffResult of
    Left err -> do
      logFailure "notify staff in-app" (Left err)
      pure (Just [])
    Right rows -> pure rows
  forM_ mStaff $ \staff -> do
    let staffEmails =
          [ (M.partyDisplayName party, addr)
          | (_, party) <- staff
          , Just addr <- [nonBlank (M.partyPrimaryEmail party)]
          ]
        staffPhones =
          [ (partyKey, M.partyDisplayName party, phone)
          | (partyKey, party) <- staff
          , Just phone <- [nonBlank (M.partyWhatsapp party) <|> nonBlank (M.partyPrimaryPhone party)]
          ]
    -- Email and WhatsApp providers can be slow or down. They run after the
    -- response on their own thread, so the customer never waits on them and the
    -- web client's request deadline cannot turn an accepted booking into an error.
    void $ forkIO $ (>>= logFailure "deliver external alerts") $ try $ do
      forM_ (nubOrdOn (T.toLower . snd) staffEmails) $ \(staffName, staffEmail) ->
        try (emailStaff emailSvc staffName staffEmail)
          >>= logFailure ("email staff " <> staffEmail)
      try (emailCustomer emailSvc)
        >>= logFailure "email customer"
      unless (null staffPhones) $ do
        envResult <- try loadWhatsAppEnv :: IO (Either SomeException WhatsAppEnv)
        case envResult of
          Left err -> logFailure "load WhatsApp config" (Left err)
          Right waEnv -> do
            mTemplate <- lookupEnv "WHATSAPP_STAFF_ALERT_TEMPLATE"
            mLanguage <- lookupEnv "WHATSAPP_STAFF_ALERT_TEMPLATE_LANGUAGE"
            let template = mfilter (not . T.null) (T.strip . T.pack <$> mTemplate)
                language = fromMaybe "es" (mfilter (not . T.null) (T.strip . T.pack <$> mLanguage))
                singleLine = T.unwords . T.words
                textBody = T.intercalate "\n" $
                  [ "Nueva solicitud: " <> serviceLabel
                  , "Cliente: " <> customerName
                  , "Fecha: " <> startLabel
                  , "Contacto: " <> contact
                  ]
                  <> maybe [] (\ns -> ["", ns]) details
                  <> ["", staffHint]
            forM_ (nubOrdOn (\(_, _, phone) -> T.filter isDigit phone) staffPhones) $ \(partyKey, staffName, phone) -> do
              (sentBody, sendResult) <- case template of
                Just name -> do
                  res <- sendWhatsAppTemplateIO waEnv phone name language
                    (map singleLine [serviceLabel, customerName, startLabel, contact])
                  pure ("[template " <> name <> "/" <> language <> "]", res)
                Nothing -> do
                  res <- sendWhatsAppTextIO waEnv phone textBody
                  pure (textBody, res)
              case sendResult of
                Left err -> logWarning ("WhatsApp staff " <> staffName <> ": " <> err)
                Right _ -> pure ()
              try (void (flip runSqlPool pool (recordOutgoingWhatsAppMessage now OutgoingWhatsAppRecord
                  { owrRecipientPhone = phone
                  , owrRecipientPartyId = Just partyKey
                  , owrRecipientName = Just staffName
                  , owrRecipientEmail = Nothing
                  , owrActorPartyId = Nothing
                  , owrBody = sentBody
                  , owrSource = Just whatsAppSource
                  , owrReplyToMessageId = Nothing
                  , owrReplyToExternalId = Nothing
                  , owrResendOfMessageId = Nothing
                  , owrMetadata = Nothing
                  } sendResult)))
                >>= logFailure ("record WhatsApp staff alert " <> staffName)
  where
    nonBlank = mfilter (not . T.null) . fmap T.strip
    nubOrdOn :: Eq k => (a -> k) -> [a] -> [a]
    nubOrdOn key = go []
      where
        go _ [] = []
        go seen (x:xs)
          | key x `elem` seen = go seen xs
          | otherwise = x : go (key x : seen) xs

-- | Keep configured parties that exist. If none resolve, look up the role recipients.
resolveAlertRecipients
  :: Monad m => (key -> m (Maybe party)) -> m [key] -> [key] -> m [(key, party)]
resolveAlertRecipients lookupParty roleRecipients configured = do
  matches <- resolve configured
  if null matches then roleRecipients >>= resolve else pure matches
  where
    resolve keys = do
      parties <- mapM lookupParty keys
      pure [(key, party) | (key, Just party) <- zip keys parties]

-- | Party ids from PUBLIC_BOOKING_ALERT_PARTY_IDS: comma- or space-separated
-- positive integers, in order, without duplicates. Anything else is ignored,
-- so a malformed value falls back to the role-based recipients.
parseAlertPartyIds :: Text -> [Int64]
parseAlertPartyIds raw =
  nub
    [ n
    | token <- T.split (\c -> c == ',' || c == ' ' || c == ';') raw
    , let digits = T.strip token
    , not (T.null digits)
    , T.all isDigit digits
    , Just value <- [readMaybe (T.unpack digits) :: Maybe Integer]
    , value > 0, value <= toInteger (maxBound :: Int64)
    , let n = fromInteger value
    ]
