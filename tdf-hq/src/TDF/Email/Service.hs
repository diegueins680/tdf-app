{-# LANGUAGE OverloadedStrings #-}
module TDF.Email.Service
  ( EmailService(..)
  , mkEmailService
  , sendWelcome
  , sendAccountCreated
  , sendPasswordReset
  , sendCourseRegistration
  , sendCoursePaymentReminder
  , sendTestEmail
  , sendMarketplaceOrder
  , sendEngineerBooking
  , sendPublicBookingRequestReceived
  , sendPublicBookingRequestStaff
  , sendPublicTrialRequestReceived
  , sendPublicTrialRequestStaff
  , sendPublicCourseRegistrationStaff
  ) where

import Data.Text (Text)
import TDF.Config (AppConfig(..), EmailConfig)
import qualified TDF.Email as Email

data EmailService = EmailService
  { esConfig   :: Maybe EmailConfig
  , esAppBase  :: Maybe Text
  }

mkEmailService :: AppConfig -> EmailService
mkEmailService cfg = EmailService
  { esConfig  = emailConfig cfg
  , esAppBase = appBaseUrl cfg
  }

sendWelcome :: EmailService -> Text -> Text -> Text -> Text -> IO ()
sendWelcome svc name email username password =
  Email.sendWelcomeEmail
    (esConfig svc)
    name
    email
    username
    password
    (esAppBase svc)

sendAccountCreated :: EmailService -> Text -> Text -> IO ()
sendAccountCreated svc name email =
  Email.sendAccountCreatedEmail
    (esConfig svc)
    name
    email
    (esAppBase svc)

sendPasswordReset :: EmailService -> Text -> Text -> Text -> Maybe Text -> Maybe Text -> IO ()
sendPasswordReset svc name email token redirect locale =
  Email.sendPasswordResetEmail
    (esConfig svc)
    name
    email
    token
    (esAppBase svc)
    redirect
    locale

sendCourseRegistration :: EmailService -> Text -> Text -> Text -> Text -> Text -> IO ()
sendCourseRegistration svc name email courseTitle landingUrl datesSummary =
  Email.sendCourseRegistrationEmail
    (esConfig svc)
    name
    email
    courseTitle
    landingUrl
    datesSummary

sendCoursePaymentReminder :: EmailService -> Text -> Text -> Text -> Double -> Text -> Text -> Int -> Text -> IO ()
sendCoursePaymentReminder svc name email courseTitle price currency locale seatsLeft landingUrl =
  Email.sendCoursePaymentReminderEmail
    (esConfig svc)
    name
    email
    courseTitle
    price
    currency
    locale
    seatsLeft
    landingUrl

sendTestEmail :: EmailService -> Text -> Text -> Text -> [Text] -> Maybe Text -> IO ()
sendTestEmail svc name email subject bodyLines mCtaUrl =
  Email.sendTestEmail (esConfig svc) name email subject bodyLines mCtaUrl

sendMarketplaceOrder :: EmailService -> Text -> Text -> Text -> Text -> [Text] -> IO ()
sendMarketplaceOrder svc name email orderId totalDisplay items =
  Email.sendMarketplaceOrderEmail (esConfig svc) (esAppBase svc) name email orderId totalDisplay items

sendEngineerBooking :: EmailService -> Text -> Text -> Text -> Text -> Maybe Text -> Maybe Text -> IO ()
sendEngineerBooking svc name email serviceLabel startsAtLabel mCustomer mNotes =
  Email.sendEngineerBookingEmail (esConfig svc) (esAppBase svc) name email serviceLabel startsAtLabel mCustomer mNotes

sendPublicBookingRequestReceived :: EmailService -> Text -> Text -> Text -> Text -> Bool -> Maybe Text -> IO ()
sendPublicBookingRequestReceived svc name email serviceLabel startsAtLabel holdsSlot mDetails =
  Email.sendPublicBookingRequestReceivedEmail (esConfig svc) name email serviceLabel startsAtLabel holdsSlot mDetails

sendPublicBookingRequestStaff :: EmailService -> Text -> Text -> Text -> Text -> Text -> Text -> Bool -> Maybe Text -> IO ()
sendPublicBookingRequestStaff svc name email serviceLabel startsAtLabel customer contact holdsSlot mDetails =
  Email.sendPublicBookingRequestStaffEmail (esConfig svc) (esAppBase svc) name email serviceLabel startsAtLabel customer contact holdsSlot mDetails

sendPublicTrialRequestReceived :: EmailService -> Text -> Text -> Text -> [Text] -> Maybe Text -> IO ()
sendPublicTrialRequestReceived svc name email subjectName preferredTimes mNotes =
  Email.sendPublicTrialRequestReceivedEmail (esConfig svc) name email subjectName preferredTimes mNotes

sendPublicTrialRequestStaff :: EmailService -> Text -> Text -> Text -> [Text] -> Text -> Text -> Maybe Text -> IO ()
sendPublicTrialRequestStaff svc name email subjectName preferredTimes customer contact mNotes =
  Email.sendPublicTrialRequestStaffEmail (esConfig svc) (esAppBase svc) name email subjectName preferredTimes customer contact mNotes

sendPublicCourseRegistrationStaff :: EmailService -> Text -> Text -> Int -> Text -> Text -> Text -> Text -> Text -> Text -> IO ()
sendPublicCourseRegistrationStaff svc name email registrationId courseSlug courseTitle startLabel customer contact source =
  Email.sendPublicCourseRegistrationStaffEmail (esConfig svc) (esAppBase svc) name email registrationId courseSlug courseTitle startLabel customer contact source
