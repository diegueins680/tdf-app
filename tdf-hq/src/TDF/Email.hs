{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}
module TDF.Email
  ( generateTempPassword
  , sendWelcomeEmail
  , sendAccountCreatedEmail
  , accountCreatedEmailContent
  , sendPasswordResetEmail
  , passwordResetLink
  , passwordResetLinkWithLocale
  , passwordResetEmailContent
  , sendCourseRegistrationEmail
  , sendCoursePaymentReminderEmail
  , sendMarketplaceOrderEmail
  , sendTestEmail
  , sendTransactionalEmail
  , sendContractEmail
  , contractEmailContent
  , sendEngineerBookingEmail
  , sendPublicBookingRequestReceivedEmail
  , sendPublicBookingRequestStaffEmail
  , sendPublicTrialRequestReceivedEmail
  , sendPublicTrialRequestStaffEmail
  , publicTrialRequestReceivedContent
  , publicTrialRequestStaffContent
  , sendPublicCourseRegistrationStaffEmail
  , publicCourseRegistrationStaffContent
  , courseRegistrationAdminPath
  -- Ticketing system emails
  , sendTicketConfirmationEmail
  , sendTicketTransferNotificationEmail
  , sendWaitlistNotificationEmail
  , sendRefundConfirmationEmail
  , resolveRefundTimelineMessage
  ) where

import           Control.Exception        (SomeException, throwIO, try)
import           Control.Monad            (when)
import           Data.Char                (isAlphaNum, isControl)
import           Network.HTTP.Types.URI   (urlEncode)
import qualified Data.ByteString.Base64.URL  as B64
import           Data.Maybe              (fromMaybe)
import           Data.Text                (Text)
import qualified Data.Text                as T
import qualified Data.Text.Encoding       as TE
import qualified Data.Text.Lazy           as TL
import qualified Data.ByteString.Char8    as BS
import qualified Data.ByteString.Lazy     as BL
import           Network.Mail.Mime        ( Address(..)
                                          , Mail(..)
                                          , emptyMail
                                          , htmlPart
                                          , plainPart
                                          )
import qualified Network.Mail.Mime        as Mime
import qualified Network.Mail.SMTP        as SMTP
import           System.Entropy           (getEntropy)
import           System.IO                (stderr)

import           TDF.Config               (EmailConfig(..), defaultAppBase, resolveAppBase, isUndeliverableRecipient)
import           TDF.Email.Headers        (prepareOutgoingMail)
import           TDF.Internationalization (currencyDecimalPlaces, currencyDefinition, formatMoney)

generateTempPassword :: IO Text
generateTempPassword = do
  bytes <- getEntropy 24
  let raw = T.filter isAlphaNum . T.map replaceDash . decode $ bytes
      token = T.take 18 raw
  pure (ensureComplexity token)
  where
    decode = TE.decodeUtf8 . B64.encode
    replaceDash '-' = 'X'
    replaceDash '_' = 'Y'
    replaceDash c   = c
    ensureComplexity txt =
      let base = if T.length txt >= 12 then txt else txt <> "TDFRecords"
      in base <> "!1"

sendWelcomeEmail
  :: Maybe EmailConfig
  -> Text   -- ^ recipient name
  -> Text   -- ^ recipient email
  -> Text   -- ^ username
  -> Text   -- ^ password
  -> Maybe Text -- ^ optional app URL
  -> IO ()
sendWelcomeEmail Nothing _ _ _ _ _ =
  putStrLn "[Email] SMTP not configured; skipped temporary-access email."
sendWelcomeEmail (Just cfg) name email username password mAppUrl = do
  let subject   = "Tu acceso a TDF Records HQ"
      preheader = "Accede al panel con tu usuario y contraseña temporal."
      greeting  = if T.null name then "Hola," else "Hola " <> name <> ","
      urlLine   = mAppUrl
      bodyLines =
        [ "Se creó tu acceso a TDF Records HQ."
        , "Usuario: " <> username
        , "Contraseña temporal: " <> password
        , "Te recomendamos iniciar sesión y cambiar la contraseña inmediatamente."
        ]
      toAddr = Address (Just name) email
      mail = buildMail cfg toAddr subject preheader greeting bodyLines urlLine
  sendMailWithLogging cfg toAddr subject mail

-- | Copy for accounts created with a password the customer already knows.
-- Keeping credentials out of this function's arguments makes it harder to
-- accidentally include them in customer email or fallback logs.
accountCreatedEmailContent :: Text -> (Text, Text, Text, [Text])
accountCreatedEmailContent name =
  ( "Tu cuenta de TDF Records está lista"
  , "Ya puedes ingresar y continuar donde te quedaste."
  , if T.null name then "Hola," else "Hola " <> name <> ","
  , [ "Tu cuenta de TDF Records se creó correctamente."
    , "Ingresa con el correo y la contraseña que elegiste."
    , "Por seguridad, TDF nunca enviará ni mostrará tu contraseña."
    ]
  )

sendAccountCreatedEmail
  :: Maybe EmailConfig
  -> Text   -- ^ recipient name
  -> Text   -- ^ recipient email
  -> Maybe Text -- ^ optional app URL
  -> IO ()
sendAccountCreatedEmail Nothing _ _ _ =
  putStrLn "[Email] SMTP not configured; skipped account-created email."
sendAccountCreatedEmail (Just cfg) name email mAppUrl = do
  let (subject, preheader, greeting, bodyLines) = accountCreatedEmailContent name
      toAddr = Address (Just name) email
      mail = buildMail cfg toAddr subject preheader greeting bodyLines mAppUrl
  sendMailWithLogging cfg toAddr subject mail

sendPasswordResetEmail
  :: Maybe EmailConfig
  -> Text -> Text -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> IO ()
sendPasswordResetEmail Nothing _ _ _ _ _ _ =
  putStrLn "[Email] SMTP not configured; skipped password-reset email."
sendPasswordResetEmail (Just cfg) name email token mAppUrl redirect locale = do
  let resetLink = passwordResetLinkWithLocale mAppUrl token redirect locale
      language = passwordResetLocale locale
      (subject, preheader, greeting, bodyLines) = passwordResetEmailContent locale name token resetLink
      toAddr = Address (Just name) email
      cta = if language == "en" then "Reset password" else "Restablecer contraseña"
      mail = buildMailLocalized language cta cfg toAddr subject preheader greeting bodyLines (Just resetLink)
  sendMailWithLogging cfg toAddr subject mail

passwordResetLocale :: Maybe Text -> Text
passwordResetLocale Nothing = "es"
passwordResetLocale (Just raw)
  | T.takeWhile (\c -> c /= '-' && c /= '_') (T.toLower (T.strip raw)) == "es" = "es"
  | otherwise = "en"

passwordResetEmailContent :: Maybe Text -> Text -> Text -> Text -> (Text, Text, Text, [Text])
passwordResetEmailContent locale name token resetLink
  | passwordResetLocale locale == "en" =
      ( "Reset your TDF Records password"
      , "Use your token to reset your account password."
      , if T.null name then "Hello," else "Hello " <> name <> ","
      , [ "We received a request to reset your TDF Records HQ access."
        , "Use the link or token to choose a new password."
        , "Link: " <> resetLink
        , "Security token: " <> token
        ])
  | otherwise =
      ( "Restablecer tu contraseña de TDF Records"
      , "Usa tu token para restablecer la contraseña de tu cuenta."
      , if T.null name then "Hola," else "Hola " <> name <> ","
      , [ "Recibimos una solicitud para restablecer tu acceso a TDF Records HQ."
        , "Usa el enlace o token para definir una nueva contraseña."
        , "Enlace: " <> resetLink
        , "Token de seguridad: " <> token
        ])

passwordResetLinkWithLocale :: Maybe Text -> Text -> Maybe Text -> Maybe Text -> Text
passwordResetLinkWithLocale mAppUrl token redirect locale =
  passwordResetLink mAppUrl token redirect
    <> maybe "" (const ("&lang=" <> passwordResetLocale locale)) locale

-- Keep the trusted configured origin. Encode the destination as data; the web
-- client revalidates it and checks the recovered account's route permissions.
passwordResetLink :: Maybe Text -> Text -> Maybe Text -> Text
passwordResetLink mAppUrl token redirect =
  T.dropWhileEnd (== '/') (resolveAppBase mAppUrl)
    <> "/reset?token=" <> encodeQuery token
    <> maybe "" (\destination -> "&redirect=" <> encodeQuery destination) safeDestination
  where
    encodeQuery = TE.decodeUtf8 . urlEncode True . TE.encodeUtf8
    safeDestination = do
      raw <- redirect
      let destination = T.strip raw
      if not (T.any isControl raw)
          && T.length destination <= 500
          && "/" `T.isPrefixOf` destination
          && not ("//" `T.isPrefixOf` destination)
          && not (T.any (\c -> c == '\\' || isControl c) destination)
        then Just destination
        else Nothing

sendCourseRegistrationEmail
  :: Maybe EmailConfig
  -> Text   -- ^ recipient name
  -> Text   -- ^ recipient email
  -> Text   -- ^ course title
  -> Text   -- ^ landing URL
  -> Text   -- ^ dates summary
  -> IO ()
sendCourseRegistrationEmail Nothing _name _email _courseTitle _landingUrl _datesSummary =
  putStrLn "[Email] SMTP not configured; skipped course registration email."
sendCourseRegistrationEmail (Just cfg) name email courseTitle landingUrl datesSummary = do
  let subject   = "Reserva recibida: " <> courseTitle
      preheader = "Hemos recibido tu inscripción. Te contactaremos para completar el pago."
      greeting  = if T.null name then "Hola," else "Hola " <> name <> ","
      bodyLines =
        [ "Gracias por inscribirte en " <> courseTitle <> "."
        , "Fechas: " <> datesSummary
        , "Te contactaremos por este correo para completar el proceso de pago."
        ]
      toAddr = Address (Just name) email
      mail = buildMailLocalized "es" "Ver detalles del curso" cfg toAddr subject preheader greeting bodyLines (Just landingUrl)
  sendMailWithLogging cfg toAddr subject mail

sendCoursePaymentReminderEmail
  :: Maybe EmailConfig
  -> Text   -- ^ recipient name
  -> Text   -- ^ recipient email
  -> Text   -- ^ course title
  -> Double -- ^ course price in major units
  -> Text   -- ^ ISO 4217 currency
  -> Text   -- ^ locale
  -> Int    -- ^ remaining seats
  -> Text   -- ^ landing URL
  -> IO ()
sendCoursePaymentReminderEmail Nothing _name _email _courseTitle _price _currency _locale _seats _landingUrl =
  putStrLn "[Email] SMTP not configured; skipped course payment reminder."
sendCoursePaymentReminderEmail (Just cfg) name email courseTitle price currency locale seats landingUrl = do
  let subject   = "Completa tu pago - " <> courseTitle
      greeting  = if T.null name then "Hola," else "Hola " <> name <> ","
      seatsLine
        | seats == 1 = "Solo queda 1 cupo disponible."
        | otherwise  = "Solo quedan " <> T.pack (show seats) <> " cupos disponibles."
      preheader = "Asegura tu cupo realizando el pago hoy mismo."
      priceLine = "Valor del curso: " <> formatCoursePrice locale currency price
      bodyLines =
        [ "Recibimos tu inscripción a " <> courseTitle <> "."
        , "Para asegurar tu cupo realiza tu pago hoy."
        , seatsLine
        , priceLine
        , "Datos para transferencia o depósito:"
        , "Banco del Austro"
        , "Cta. Cte. #0717804813"
        , "RUC 1793215092001"
        , "Beneficiario: TDF Records S.A.S."
        , "Envíanos el comprobante respondiendo a este correo para confirmar tu cupo."
        , "Si ya realizaste el pago, por favor ignora este mensaje."
        ]
      toAddr = Address (Just name) email
      mail = buildMailLocalized "es" "Ver detalles del curso" cfg toAddr subject preheader greeting bodyLines (Just landingUrl)
  sendMailWithLogging cfg toAddr subject mail

formatCoursePrice :: Text -> Text -> Double -> Text
formatCoursePrice locale currency amount =
  let decimals = maybe 2 currencyDecimalPlaces (currencyDefinition currency)
      minorUnits = round (amount * fromIntegral (10 ^ decimals :: Integer))
  in formatMoney locale currency minorUnits

-- Send marketplace order confirmation to buyer.
sendMarketplaceOrderEmail
  :: Maybe EmailConfig
  -> Maybe Text -- ^ optional app base URL
  -> Text   -- ^ recipient name
  -> Text   -- ^ recipient email
  -> Text   -- ^ order id
  -> Text   -- ^ order total display
  -> [Text] -- ^ item summaries
  -> IO ()
sendMarketplaceOrderEmail Nothing _base _name _email _orderId _total _items =
  putStrLn "[Email] SMTP not configured; skipped marketplace order confirmation."
sendMarketplaceOrderEmail (Just cfg) mBase name email orderId totalDisplay items = do
  let subject   = "Confirmamos tu pedido en TDF Marketplace"
      preheader = "Recibimos tu pedido. Te contactaremos para coordinar pago y entrega."
      greeting  = if T.null name then "Hola," else "Hola " <> name <> ","
      baseUrl   = resolveAppBase mBase
      sanitized =
        let trimmed = T.dropWhileEnd (== '/') baseUrl
        in if T.null trimmed then baseUrl else trimmed
      tracking  = sanitized <> "/marketplace/orden/" <> orderId
      bodyLines =
        [ "Gracias por tu pedido. Lo estamos procesando y te escribiremos para coordinar pago y entrega."
        , "ID de pedido: " <> orderId
        , "Total: " <> totalDisplay
        , "Sigue el estado en línea: " <> tracking
        , "Detalle:"
        ]
        <> map ("• " <>) items
      toAddr = Address (Just name) email
      mail = buildMail cfg toAddr subject preheader greeting bodyLines (Just tracking)
  sendMailWithLogging cfg toAddr subject mail

-- Notify engineers about newly assigned bookings.
sendEngineerBookingEmail
  :: Maybe EmailConfig
  -> Maybe Text -- ^ optional app base URL
  -> Text   -- ^ engineer name
  -> Text   -- ^ engineer email
  -> Text   -- ^ service type
  -> Text   -- ^ starts at label
  -> Maybe Text -- ^ customer name
  -> Maybe Text -- ^ notes
  -> IO ()
sendEngineerBookingEmail Nothing _base _name _email _svc _start _customer _notes =
  putStrLn "[Email] SMTP not configured; skipped engineer booking notification."
sendEngineerBookingEmail (Just cfg) mBase name email serviceLabel startsAtLabel mCustomer mNotes = do
  let subject   = "Nueva reserva asignada - " <> serviceLabel
      preheader = "Tienes una sesión asignada. Revisa detalles y confirma disponibilidad."
      greeting  = if T.null name then "Hola," else "Hola " <> name <> ","
      baseUrl   = resolveAppBase mBase
      sanitized =
        let trimmed = T.dropWhileEnd (== '/') baseUrl
        in if T.null trimmed then baseUrl else trimmed
      calendarUrl = sanitized <> "/estudio/calendario"
      bodyLines =
        [ "Se creó una reserva que te asigna como ingeniero."
        , "Servicio: " <> serviceLabel
        , "Inicio: " <> startsAtLabel
        , "Cliente: " <> fromMaybe "—" mCustomer
        , "Notas: " <> fromMaybe "—" mNotes
        , "Ver calendario: " <> calendarUrl
        ]
      toAddr = Address (Just name) email
      mail = buildMail cfg toAddr subject preheader greeting bodyLines (Just calendarUrl)
  sendMailWithLogging cfg toAddr subject mail

-- Confirm to the customer that a tentative booking request arrived. A request
-- that was allocated rooms or resources reserves them until staff confirm or
-- cancel it; one without allocations holds nothing. The receipt says which.
sendPublicBookingRequestReceivedEmail
  :: Maybe EmailConfig
  -> Text       -- ^ customer name
  -> Text       -- ^ customer email
  -> Text       -- ^ service label
  -> Text       -- ^ starts at label
  -> Bool       -- ^ whether rooms or resources were allocated (the slot is held)
  -> Maybe Text -- ^ request details
  -> IO ()
sendPublicBookingRequestReceivedEmail Nothing _name _email _svc _start _holdsSlot _details =
  putStrLn "[Email] SMTP not configured; skipped public booking request confirmation."
sendPublicBookingRequestReceivedEmail (Just cfg) name email serviceLabel startsAtLabel holdsSlot mDetails = do
  let subject   = "Recibimos tu solicitud - " <> serviceLabel
      preheader = "Tu solicitud llegó a TDF. Revisaremos disponibilidad y te contactaremos."
      greeting  = if T.null name then "Hola," else "Hola " <> name <> ","
      bodyLines =
        [ "Recibimos tu solicitud. El equipo de TDF revisará disponibilidad y te contactará con una cotización."
        , if holdsSlot
            then "Importante: tu solicitud aún no está confirmada ni registra un pago. El horario queda apartado de forma tentativa mientras la revisamos y se libera si no podemos confirmarla."
            else "Importante: tu solicitud aún no está confirmada, no aparta el horario y no registra un pago."
        , "Servicio: " <> serviceLabel
        , "Fecha solicitada: " <> startsAtLabel
        ]
        <> maybe [] (\details -> ["Detalle:", details]) mDetails
      toAddr = Address (Just name) email
      mail = buildMail cfg toAddr subject preheader greeting bodyLines Nothing
  sendMailWithLogging cfg toAddr subject mail

-- Alert studio staff that a public booking request needs review.
sendPublicBookingRequestStaffEmail
  :: Maybe EmailConfig
  -> Maybe Text -- ^ optional app base URL
  -> Text       -- ^ staff name
  -> Text       -- ^ staff email
  -> Text       -- ^ service label
  -> Text       -- ^ starts at label
  -> Text       -- ^ customer name
  -> Text       -- ^ customer contact summary
  -> Bool       -- ^ whether rooms or resources were allocated (the slot is held)
  -> Maybe Text -- ^ request details
  -> IO ()
sendPublicBookingRequestStaffEmail Nothing _base _name _email _svc _start _customer _contact _holdsSlot _details =
  putStrLn "[Email] SMTP not configured; skipped staff booking request alert."
sendPublicBookingRequestStaffEmail (Just cfg) mBase name email serviceLabel startsAtLabel customer contact holdsSlot mDetails = do
  let subject   = "Nueva solicitud: " <> serviceLabel <> " · " <> customer
      preheader = "Una persona envió una solicitud desde la web. Revisa disponibilidad y responde."
      greeting  = if T.null name then "Hola," else "Hola " <> name <> ","
      baseUrl   = resolveAppBase mBase
      sanitized =
        let trimmed = T.dropWhileEnd (== '/') baseUrl
        in if T.null trimmed then baseUrl else trimmed
      calendarUrl = sanitized <> "/estudio/calendario"
      bodyLines =
        [ if holdsSlot
            then "Llegó una nueva solicitud tentativa desde la web. Aún no está confirmada, pero ya ocupa en la agenda el horario de las salas asignadas: confírmala o cancélala para liberarlo."
            else "Llegó una nueva solicitud tentativa desde la web. No tiene salas ni recursos asignados, así que no ocupa ningún horario en la agenda: asígnalos al confirmarla."
        , "Servicio: " <> serviceLabel
        , "Fecha solicitada: " <> startsAtLabel
        , "Cliente: " <> customer
        , "Contacto: " <> contact
        , "Detalle: " <> fromMaybe "—" mDetails
        , "Ver calendario: " <> calendarUrl
        ]
      toAddr = Address (Just name) email
      mail = buildMail cfg toAddr subject preheader greeting bodyLines (Just calendarUrl)
  sendMailWithLogging cfg toAddr subject mail

-- | Subject, preheader and body of the receipt a person gets after asking for a
-- trial class (SCHOOL-PUBLIC-INTAKE-001). The request is not a confirmed class.
publicTrialRequestReceivedContent
  :: Text       -- ^ subject taught
  -> [Text]     -- ^ preferred times, in order of preference
  -> Maybe Text -- ^ notes the person wrote
  -> (Text, Text, [Text])
publicTrialRequestReceivedContent subjectName preferredTimes mNotes =
  ( "Recibimos tu solicitud de clase de prueba - " <> subjectName
  , "Tu solicitud llegó a TDF. Te escribiremos para confirmar profesor y horario."
  , [ "Recibimos tu solicitud de clase de prueba. El equipo de TDF asignará profesor y sala, y te escribirá para confirmar el horario."
    , "Importante: tu clase aún no está confirmada."
    , "Materia: " <> subjectName
    ]
    <> preferredTimeLines preferredTimes
    <> maybe [] (\notes -> ["Tu mensaje:", notes]) mNotes
  )

-- | Subject, preheader and body of the staff alert for a new trial class request.
publicTrialRequestStaffContent
  :: Text       -- ^ staff trial requests URL
  -> Text       -- ^ subject taught
  -> [Text]     -- ^ preferred times, in order of preference
  -> Text       -- ^ customer name
  -> Text       -- ^ customer contact summary
  -> Maybe Text -- ^ notes the person wrote
  -> (Text, Text, [Text])
publicTrialRequestStaffContent requestsUrl subjectName preferredTimes customer contact mNotes =
  ( "Nueva solicitud de clase de prueba: " <> subjectName <> " · " <> customer
  , "Una persona pidió una clase de prueba desde la web. Asigna profesor y confirma con ella."
  , [ "Llegó una solicitud de clase de prueba desde la web. Nadie le ha respondido todavía: asigna profesor, horario y sala, y confirma con la persona."
    , "Materia: " <> subjectName
    ]
    <> preferredTimeLines preferredTimes
    <> [ "Cliente: " <> customer
       , "Contacto: " <> contact
       , "Mensaje: " <> fromMaybe "—" mNotes
       , "Ver solicitudes: " <> requestsUrl
       ]
  )

preferredTimeLines :: [Text] -> [Text]
preferredTimeLines times = case times of
  [] -> []
  [only] -> ["Horario solicitado: " <> only]
  _ -> "Horarios solicitados, en orden de preferencia:" : map ("- " <>) times

sendPublicTrialRequestReceivedEmail
  :: Maybe EmailConfig -> Text -> Text -> Text -> [Text] -> Maybe Text -> IO ()
sendPublicTrialRequestReceivedEmail Nothing _name _email _subject _times _notes =
  putStrLn "[Email] SMTP not configured; skipped trial request confirmation."
sendPublicTrialRequestReceivedEmail (Just cfg) name email subjectName preferredTimes mNotes = do
  let (subject, preheader, bodyLines) = publicTrialRequestReceivedContent subjectName preferredTimes mNotes
  sendTransactionalEmail cfg name email subject preheader bodyLines Nothing

sendPublicTrialRequestStaffEmail
  :: Maybe EmailConfig -> Maybe Text -> Text -> Text -> Text -> [Text] -> Text -> Text -> Maybe Text -> IO ()
sendPublicTrialRequestStaffEmail Nothing _base _name _email _subject _times _customer _contact _notes =
  putStrLn "[Email] SMTP not configured; skipped staff trial request alert."
sendPublicTrialRequestStaffEmail (Just cfg) mBase name email subjectName preferredTimes customer contact mNotes = do
  let requestsUrl = T.dropWhileEnd (== '/') (resolveAppBase mBase) <> "/escuela/trial-lessons"
      (subject, preheader, bodyLines) =
        publicTrialRequestStaffContent requestsUrl subjectName preferredTimes customer contact mNotes
  sendTransactionalEmail cfg name email subject preheader bodyLines (Just requestsUrl)

-- | Where staff open one course registration: the registrations admin page
-- filtered to its course, with the registration's dossier open.
courseRegistrationAdminPath :: Int -> Text -> Text
courseRegistrationAdminPath registrationId courseSlug =
  "/configuracion/inscripciones-curso?registration=" <> T.pack (show registrationId)
    <> "&slug=" <> TE.decodeUtf8 (urlEncode True (TE.encodeUtf8 courseSlug))

-- | Subject, preheader and body of the staff alert for a new course sign-up
-- (COURSE-SIGNUP-STAFF-ALERT-001). The person already got the course
-- confirmation email; staff confirm the seat and the payment with them.
publicCourseRegistrationStaffContent
  :: Text       -- ^ registration URL in TDF HQ
  -> Text       -- ^ course title
  -> Text       -- ^ start label (first session)
  -> Text       -- ^ customer name
  -> Text       -- ^ customer contact summary
  -> Text       -- ^ registration source (landing, whatsapp, ...)
  -> (Text, Text, [Text])
publicCourseRegistrationStaffContent registrationUrl courseTitle startLabel customer contact source =
  ( "Nueva inscripción al curso: " <> courseTitle <> " · " <> customer
  , "Una persona se inscribió a un curso. Su cupo está pendiente de pago."
  , [ "Llegó una inscripción a un curso. El cupo queda pendiente de pago: escríbele para confirmar su lugar y cómo pagar."
    , "Curso: " <> courseTitle
    , "Inicio: " <> startLabel
    , "Cliente: " <> customer
    , "Contacto: " <> contact
    , "Origen: " <> source
    , "Ver inscripción: " <> registrationUrl
    ]
  )

sendPublicCourseRegistrationStaffEmail
  :: Maybe EmailConfig -> Maybe Text -> Text -> Text -> Int -> Text -> Text -> Text -> Text -> Text -> Text -> IO ()
sendPublicCourseRegistrationStaffEmail Nothing _base _name _email _regId _slug _title _start _customer _contact _source =
  putStrLn "[Email] SMTP not configured; skipped staff course registration alert."
sendPublicCourseRegistrationStaffEmail (Just cfg) mBase name email registrationId courseSlug courseTitle startLabel customer contact source = do
  let registrationUrl = T.dropWhileEnd (== '/') (resolveAppBase mBase) <> courseRegistrationAdminPath registrationId courseSlug
      (subject, preheader, bodyLines) =
        publicCourseRegistrationStaffContent registrationUrl courseTitle startLabel customer contact source
  sendTransactionalEmail cfg name email subject preheader bodyLines (Just registrationUrl)

-- Send a test/custom email for diagnostics.
sendTestEmail
  :: Maybe EmailConfig
  -> Text   -- ^ recipient name (optional; can be empty)
  -> Text   -- ^ recipient email
  -> Text   -- ^ subject
  -> [Text] -- ^ body paragraphs
  -> Maybe Text -- ^ optional CTA url
  -> IO ()
sendTestEmail Nothing _name _email _subject _body _cta =
  putStrLn "[Email] SMTP not configured; skipped test email."
sendTestEmail (Just cfg) name email subject bodyLines mCtaUrl = do
  sendTransactionalEmail cfg name email subject "Correo de prueba de TDF Records" bodyLines mCtaUrl

-- Callers must persist delivery intent before invoking this transport. A return
-- value means SMTP accepted the message, not that it reached the inbox.
sendTransactionalEmail :: EmailConfig -> Text -> Text -> Text -> Text -> [Text] -> Maybe Text -> IO ()
sendTransactionalEmail cfg name email subject preheader bodyLines mCtaUrl = do
  let greeting = if T.null name then "Hola," else "Hola " <> name <> ","
      toAddr = Address (Just name) email
      mail = buildMail cfg toAddr subject preheader greeting bodyLines mCtaUrl
  sendMailWithLogging cfg toAddr subject mail

-- | Subject, preheader and body lines of the contract email (CONTRACT-SEND-001).
contractEmailContent :: Text -> Text -> (Text, Text, [Text])
contractEmailContent kind contractId =
  ( "Contrato de TDF Records"
  , "Adjuntamos tu contrato en PDF."
  , [ "Adjuntamos el contrato (" <> kind <> ") en formato PDF."
    , "Referencia: " <> contractId
    , "Si no esperabas este correo, respóndenos y lo revisamos."
    ]
  )

-- | Email a contract PDF as an attachment. Callers must persist the delivery
-- request first; a return value means SMTP accepted the message.
sendContractEmail :: EmailConfig -> Text -> Text -> Text -> BL.ByteString -> IO ()
sendContractEmail cfg recipient kind contractId pdf = do
  let (subject, preheader, bodyLines) = contractEmailContent kind contractId
      toAddr = Address Nothing recipient
      mail = buildMail cfg toAddr subject preheader "Hola," bodyLines Nothing
      withPdf = Mime.addAttachmentBS "application/pdf" ("contrato-" <> contractId <> ".pdf") pdf mail
  sendMailWithLogging cfg toAddr subject withPdf

-- | Send an email and record a small audit trail for admins.
sendMailWithLogging :: EmailConfig -> Address -> Text -> Mime.Mail -> IO ()
sendMailWithLogging cfg toAddr _subject mail = do
  -- Fail before opening SMTP. This list contains only reviewed delivery failures,
  -- not marketing preferences, which must not suppress essential account mail.
  when (isUndeliverableRecipient cfg (addressEmail toAddr)) $
    ioError (userError "Email recipient has a confirmed delivery failure; address review required")
  (messageId, outgoing) <- prepareOutgoingMail mail
  let host = T.unpack (smtpHost cfg)
      port = fromIntegral (smtpPort cfg)
      user = T.unpack (smtpUsername cfg)
      pass = T.unpack (smtpPassword cfg)
      modeLabel
        | smtpUseTLS cfg && port == 465 = "SMTPS"
        | smtpUseTLS cfg                = "STARTTLS"
        | otherwise                     = "PLAIN"
      sendAction
        | modeLabel == "SMTPS"    = SMTP.sendMailWithLoginTLS' host port user pass outgoing
        | modeLabel == "STARTTLS" = SMTP.sendMailWithLoginSTARTTLS' host port user pass outgoing
        | otherwise               = SMTP.sendMailWithLogin' host port user pass outgoing
  let logLine = T.concat
        [ "[Email] smtp_attempt message_id="
        , messageId
        , " via "
        , smtpHost cfg
        , ":"
        , T.pack (show port)
        , " ("
        , T.pack modeLabel
        , ")"
        ]
  BS.hPutStrLn stderr (TE.encodeUtf8 logLine)
  result <- try (sendAction :: IO ())
  case result of
    Left err -> do
      let errLine = T.concat
            [ "[Email] smtp_error delivery=unknown message_id="
            , messageId
            ]
      BS.hPutStrLn stderr (TE.encodeUtf8 errLine)
      throwIO (err :: SomeException)
    Right () ->
      -- SMTP acceptance is not evidence of delivery or inbox placement.
      BS.hPutStrLn stderr (TE.encodeUtf8 ("[Email] smtp_accepted message_id=" <> messageId))

buildMail :: EmailConfig -> Address -> Text -> Text -> Text -> [Text] -> Maybe Text -> Mime.Mail
buildMail = buildMailLocalized "es" "Ver detalles"

buildMailLocalized :: Text -> Text -> EmailConfig -> Address -> Text -> Text -> Text -> [Text] -> Maybe Text -> Mime.Mail
buildMailLocalized language ctaLabel cfg toAddr subject preheader greeting bodyLines mCtaUrl =
  let fromAddr = Address (Just (emailFromName cfg)) (emailFromAddress cfg)
      mailBase = emptyMail fromAddr
      plainText = renderPlain ctaLabel greeting bodyLines mCtaUrl
      htmlBody = renderHtml language ctaLabel preheader greeting bodyLines mCtaUrl
  in mailBase
      { mailTo = [toAddr]
      , mailHeaders = [("Subject", subject)]
      , mailParts = [[ plainPart (TL.fromStrict plainText)
                     , htmlPart htmlBody
                     ]]
      }

renderPlain :: Text -> Text -> [Text] -> Maybe Text -> Text
renderPlain ctaLabel greeting bodyLines mCtaUrl =
  T.unlines $
    [greeting, ""] <> bodyLines <> maybe [] (\url -> ["", ctaLabel <> ": " <> url]) mCtaUrl
    <> ["", "—", "TDF Records"]

renderHtml :: Text -> Text -> Text -> Text -> [Text] -> Maybe Text -> TL.Text
renderHtml language ctaLabel preheader greeting bodyLines mCtaUrl =
  -- Inline PNG so the correct TDF Records logo always renders (no remote fetch).
  let esc = escapeHtml
      bodyParas = T.concat (map (\p -> "<p style=\"margin:0 0 12px;color:#0f172a;font-size:15px;line-height:22px;\">" <> esc p <> "</p>") bodyLines)
      ctaBlock = maybe "" (\url ->
        "<table role=\"presentation\" cellspacing=\"0\" cellpadding=\"0\" style=\"margin-top:20px;\"><tr><td style=\"background:#0ea5e9;padding:12px 18px;border-radius:999px;font-weight:700;\"><a href=\"" <> esc url <> "\" style=\"color:#0b0f1b;text-decoration:none;font-family:Inter,Arial,sans-serif;\">" <> esc ctaLabel <> "</a></td></tr></table>"
        ) mCtaUrl
      html = T.concat
        [ "<!DOCTYPE html><html lang=\"" <> esc language <> "\"><head><meta http-equiv=\"Content-Type\" content=\"text/html; charset=UTF-8\" />"
        , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\" />"
        , "<style>body{margin:0;padding:0;background:#f1f5f9;} a{color:#0ea5e9;}</style>"
        , "</head><body style=\"margin:0;padding:0;background:#f1f5f9;\">"
        , "<div style=\"display:none;max-height:0;overflow:hidden;opacity:0;\">", esc preheader, "</div>"
        , "<table role=\"presentation\" width=\"100%\" cellspacing=\"0\" cellpadding=\"0\" style=\"background:#f1f5f9;padding:24px 12px;\">"
        , "<tr><td align=\"center\">"
        , "<table role=\"presentation\" width=\"640\" cellspacing=\"0\" cellpadding=\"0\" style=\"max-width:640px;width:100%;background:#ffffff;border-radius:16px;box-shadow:0 14px 40px rgba(15,23,42,0.08);overflow:hidden;border:1px solid #e2e8f0;\">"
        , "<tr><td style=\"padding:24px 32px 8px;\" align=\"center\">"
        , "<img src=\"", logoDataUri, "\" alt=\"TDF Records\" width=\"160\" style=\"display:block;height:auto;margin:0 auto 8px;\" />"
        , "<p style=\"margin:0;color:#334155;font-size:13px;\">" <> (if language == "en" then "School &amp; Studios" else "Escuela &amp; Estudios") <> "</p>"
        , "</td></tr>"
        , "<tr><td style=\"padding:8px 32px 24px;\">"
        , "<p style=\"margin:0 0 12px;color:#0f172a;font-size:16px;font-weight:700;\">", esc greeting, "</p>"
        , bodyParas
        , ctaBlock
        , "<div style=\"margin-top:24px;padding-top:16px;border-top:1px solid #e2e8f0;\">"
        , "<p style=\"margin:0 0 4px;color:#0f172a;font-weight:700;\">TDF Records</p>"
        , "<p style=\"margin:0;color:#475569;font-size:13px;\">" <> (if language == "en" then "School &amp; Studios" else "Escuela &amp; Estudios") <> "</p>"
        , "</div>"
        , "</td></tr></table></td></tr></table></body></html>"
        ]
  in TL.fromStrict html

logoDataUri :: Text
logoDataUri =
  -- Hosted asset (Gmail bloquea data URIs); fallback is the configured frontend base.
  defaultAppBase <> "/tdf-logo-wordmark.svg"

escapeHtml :: Text -> Text
escapeHtml = T.concatMap replaceChar
  where
    replaceChar '<' = "&lt;"
    replaceChar '>' = "&gt;"
    replaceChar '&' = "&amp;"
    replaceChar '"' = "&quot;"
    replaceChar '\'' = "&#39;"
    replaceChar c   = T.singleton c

-- | Send ticket confirmation email after successful payment
sendTicketConfirmationEmail
  :: Maybe EmailConfig
  -> Text   -- ^ recipient name
  -> Text   -- ^ recipient email
  -> Text   -- ^ event title
  -> Text   -- ^ event date/time
  -> Int    -- ^ ticket quantity
  -> Text   -- ^ ticket tier name
  -> Text   -- ^ order total (formatted, e.g. "$50.00")
  -> [Text] -- ^ ticket codes
  -> Maybe Text -- ^ optional app URL
  -> IO ()
sendTicketConfirmationEmail Nothing _name _email _eventTitle _eventDate _quantity _tierName _total _codes _appUrl =
  putStrLn "[Email] SMTP not configured; ticket confirmation was not sent."
sendTicketConfirmationEmail (Just cfg) name email eventTitle eventDate quantity tierName total ticketCodes mAppUrl = do
  let subject   = "Tus entradas para " <> eventTitle
      preheader = "Confirmación de compra - " <> T.pack (show quantity) <> " entrada(s) para " <> eventTitle
      greeting  = if T.null name then "Hola," else "Hola " <> name <> ","
      ticketsUrl = case T.strip <$> mAppUrl of
        Just exactUrl | "tdf://" `T.isPrefixOf` T.toLower exactUrl -> exactUrl
        _ -> T.dropWhileEnd (== '/') (resolveAppBase mAppUrl) <> "/tickets"
      bodyLines =
        [ "¡Gracias por tu compra! Aquí están los detalles de tus entradas:"
        , ""
        , "Evento: " <> eventTitle
        , "Fecha: " <> eventDate
        , "Entradas: " <> T.pack (show quantity) <> " x " <> tierName
        , "Total pagado: " <> total
        , ""
        , "Códigos de entrada:"
        ] <> map ("• " <>) ticketCodes <>
        [ ""
        , "Puedes ver tus entradas y códigos QR en cualquier momento desde tu cuenta."
        , "Presenta el código QR en tu dispositivo móvil en la entrada del evento."
        , ""
        , "Ver mis entradas: " <> ticketsUrl
        ]
      toAddr = Address (Just name) email
      mail = buildMail cfg toAddr subject preheader greeting bodyLines (Just ticketsUrl)
  sendMailWithLogging cfg toAddr subject mail

-- | Send transfer notification to ticket recipient
sendTicketTransferNotificationEmail
  :: Maybe EmailConfig
  -> Text   -- ^ recipient name
  -> Text   -- ^ recipient email
  -> Text   -- ^ sender name
  -> Text   -- ^ event title
  -> Text   -- ^ event date/time
  -> Text   -- ^ ticket code
  -> Text   -- ^ transfer acceptance URL containing the pre-generated code
  -> Maybe Text -- ^ optional app URL
  -> IO ()
sendTicketTransferNotificationEmail Nothing _recipientName _recipientEmail _senderName _eventTitle _eventDate _ticketCode _acceptUrl _appUrl =
  putStrLn "[Email] SMTP not configured; ticket transfer notification was not sent."
sendTicketTransferNotificationEmail (Just cfg) recipientName recipientEmail senderName eventTitle eventDate ticketCode acceptUrl _mAppUrl = do
  let subject   = senderName <> " te ha transferido una entrada"
      preheader = "Has recibido una entrada para " <> eventTitle
      greeting  = if T.null recipientName then "Hola," else "Hola " <> recipientName <> ","
      bodyLines =
        [ senderName <> " te ha transferido una entrada para el siguiente evento:"
        , ""
        , "Evento: " <> eventTitle
        , "Fecha: " <> eventDate
        , "Código de entrada: " <> ticketCode
        , ""
        , "IMPORTANTE: Debes aceptar esta transferencia dentro de las próximas 48 horas."
        , "Si no aceptas la transferencia en este tiempo, expirará y la entrada volverá al remitente."
        , ""
        , "Para aceptar la entrada, haz clic en el siguiente enlace:"
        , acceptUrl
        ]
      toAddr = Address (Just recipientName) recipientEmail
      mail = buildMail cfg toAddr subject preheader greeting bodyLines (Just acceptUrl)
  sendMailWithLogging cfg toAddr subject mail

-- | Send waitlist notification when tickets become available
sendWaitlistNotificationEmail
  :: Maybe EmailConfig
  -> Text   -- ^ recipient name
  -> Text   -- ^ recipient email
  -> Text   -- ^ event title
  -> Text   -- ^ event date/time
  -> Text   -- ^ tier name
  -> Int    -- ^ quantity requested
  -> Text   -- ^ reserved purchase URL
  -> Text   -- ^ expiry time (formatted, e.g. "24 hours")
  -> Maybe Text -- ^ optional app URL
  -> IO ()
sendWaitlistNotificationEmail Nothing _name _email _eventTitle _eventDate _tierName _quantity _reservedUrl _expiry _appUrl =
  putStrLn "[Email] SMTP not configured; waitlist notification was not sent."
sendWaitlistNotificationEmail (Just cfg) name email eventTitle eventDate tierName quantity reservedUrl expiry _mAppUrl = do
  let subject   = "¡Entradas disponibles para " <> eventTitle <> "!"
      preheader = "Las entradas que esperabas están disponibles - reserva garantizada por " <> expiry
      greeting  = if T.null name then "Hola," else "Hola " <> name <> ","
      bodyLines =
        [ "¡Buenas noticias! Las entradas para el evento que agregaste a tu lista de espera están disponibles."
        , ""
        , "Evento: " <> eventTitle
        , "Fecha: " <> eventDate
        , "Tipo de entrada: " <> tierName
        , "Cantidad solicitada: " <> T.pack (show quantity)
        , ""
        , "Hemos reservado estas entradas especialmente para ti por " <> expiry <> "."
        , "Después de este tiempo, la reserva expirará y las entradas estarán disponibles para otros."
        , ""
        , "¡No pierdas esta oportunidad! Completa tu compra ahora:"
        , reservedUrl
        ]
      toAddr = Address (Just name) email
      mail = buildMail cfg toAddr subject preheader greeting bodyLines (Just reservedUrl)
  sendMailWithLogging cfg toAddr subject mail

-- | Send refund confirmation email
sendRefundConfirmationEmail
  :: Maybe EmailConfig
  -> Text   -- ^ recipient name
  -> Text   -- ^ recipient email
  -> Text   -- ^ event title
  -> Text   -- ^ refund amount (formatted, e.g. "$50.00")
  -> Text   -- ^ refund status ("approved" | "processed")
  -> Maybe Text -- ^ optional processing timeline
  -> Maybe Text -- ^ optional app URL
  -> IO ()
sendRefundConfirmationEmail Nothing _name _email _eventTitle _refundAmount _status _timeline _appUrl =
  putStrLn "[Email] SMTP not configured; refund confirmation was not sent."
sendRefundConfirmationEmail (Just cfg) name email eventTitle refundAmount status mTimeline _mAppUrl = do
  let subject   = "Reembolso " <> (if status == "processed" then "procesado" else "aprobado") <> " - " <> eventTitle
      preheader = "Tu reembolso de " <> refundAmount <> " ha sido " <> (if status == "processed" then "procesado" else "aprobado")
      greeting  = if T.null name then "Hola," else "Hola " <> name <> ","
      statusMsg = if status == "processed"
                  then "Tu reembolso ha sido procesado exitosamente."
                  else "Tu solicitud de reembolso ha sido aprobada y está siendo procesada."
      timelineMsg = resolveRefundTimelineMessage mTimeline
      bodyLines =
        [ statusMsg
        , ""
        , "Evento: " <> eventTitle
        , "Monto del reembolso: " <> refundAmount
        , ""
        , timelineMsg
        , "El reembolso se acreditará al método de pago original utilizado para la compra."
        , ""
        , "Si tienes alguna pregunta sobre este reembolso, por favor contáctanos."
        ]
      toAddr = Address (Just name) email
      mail = buildMail cfg toAddr subject preheader greeting bodyLines Nothing
  sendMailWithLogging cfg toAddr subject mail

resolveRefundTimelineMessage :: Maybe Text -> Text
resolveRefundTimelineMessage =
  fromMaybe "El reembolso aparecerá en tu cuenta en 5-10 días hábiles."
