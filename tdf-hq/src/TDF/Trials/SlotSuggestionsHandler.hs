{-# LANGUAGE OverloadedStrings #-}

-- | HTTP handler of @GET /trials/v1/class-sessions/suggestions@
-- (SCHOOL-SLOT-SUGGESTION-001), kept out of "TDF.Trials.Server" so that module
-- stays within its size limit (ADR 0133).
--
-- The handler owns no authorization rule: the trials server passes the checks
-- 'createClassH' applies as a 'SlotAccess', so a suggestion is offered exactly
-- where the lesson could be created. The ranking is "TDF.Trials.SlotSuggestions".
module TDF.Trials.SlotSuggestionsHandler
  ( SlotAccess (..)
  , slotSuggestionsHandler
  , scheduleConflictAsError
  ) where

import           Control.Exception          (throwIO, try)
import           Control.Monad              (forM_, unless, when)
import           Control.Monad.IO.Class     (liftIO)
import qualified Data.ByteString.Lazy.Char8 as BL8
import           Data.Int                   (Int64)
import qualified Data.Text.Encoding         as TE
import           Data.Time                  (UTCTime, getCurrentTime)
import           Database.Persist.Sql       (SqlPersistT, toSqlKey)
import           Database.PostgreSQL.Simple (SqlError (..))
import           Servant                    (ServerError (..), err400, err403, err404, err409, err500)

import           TDF.Config                 (lessonSlotSuggestionsEnabled, loadConfig)
import           TDF.Models                 (PartyId, ResourceId)
import           TDF.Trials.DTO             (SlotSuggestionDTO (..), SlotSuggestionsDTO (..))
import           TDF.Trials.Models          (SubjectId)
import qualified TDF.Trials.SlotSuggestions as Slots

-- | The trials server's own checks for the signed-in caller.
data SlotAccess = SlotAccess
  { saCaller                 :: PartyId
  , saIsSchoolStaff          :: Bool
  , saEnsureSchoolAccess     :: SqlPersistT IO ()
  , saEnsureStudentExists    :: Int -> SqlPersistT IO PartyId
  , saEnsureSubjectExists    :: Int -> SqlPersistT IO SubjectId
  , saEnsureTeacherSelection :: PartyId -> SqlPersistT IO ()
  , saEnsureTeacherSubject   :: PartyId -> SubjectId -> SqlPersistT IO ()
  , saTeacherOwnsStudent     :: PartyId -> PartyId -> SqlPersistT IO Bool
  , saEnsureSchedulableRoom  :: ResourceId -> SqlPersistT IO ()
  , saEnsureRoomAllowed      :: SubjectId -> ResourceId -> SqlPersistT IO ()
  }

-- | Read-only advice for one new lesson. The authorization is createClassH's.
slotSuggestionsHandler
  :: SlotAccess
  -> Maybe Int -> Maybe Int -> Maybe Int -> Maybe Int -> Maybe Int
  -> Maybe UTCTime -> Maybe Int -> Maybe Int -> [UTCTime] -> [UTCTime]
  -> SqlPersistT IO SlotSuggestionsDTO
slotSuggestionsHandler access mTeacherId mStudentId mSubjectId mRoomId mDuration mFrom mDays mLimit
    preferredStarts preferredEnds = do
  cfg <- liftIO loadConfig
  unless (lessonSlotSuggestionsEnabled cfg) $
    liftIO $ throwIO err404 { errBody = "Slot suggestions are unavailable" }
  saEnsureSchoolAccess access
  now <- liftIO getCurrentTime
  let badRequest message =
        liftIO $ throwIO err400 { errBody = BL8.fromStrict (TE.encodeUtf8 message) }
      requiredId name =
        maybe (badRequest (name <> " is required")) $ \raw ->
          if raw > 0 then pure raw else badRequest (name <> " must be a positive integer")
  teacherInt <- requiredId "teacherId" mTeacherId
  studentInt <- requiredId "studentId" mStudentId
  subjectInt <- requiredId "subjectId" mSubjectId
  roomInt <- traverse (requiredId "roomId" . Just) mRoomId
  request <- either badRequest pure $
    Slots.mkSlotRequest now mFrom mDays mDuration mLimit preferredStarts preferredEnds
  let teacherKey = toSqlKey (fromIntegral teacherInt :: Int64) :: PartyId
      isSelfTeacher = teacherKey == saCaller access
  unless (saIsSchoolStaff access || isSelfTeacher) $
    liftIO $ throwIO err403
  studentKey <- saEnsureStudentExists access studentInt
  subjectKey <- saEnsureSubjectExists access subjectInt
  saEnsureTeacherSelection access teacherKey
  when (isSelfTeacher && not (saIsSchoolStaff access)) $ do
    saEnsureTeacherSubject access teacherKey subjectKey
    ownsStudent <- saTeacherOwnsStudent access teacherKey studentKey
    unless ownsStudent $
      liftIO $ throwIO err403
  forM_ roomInt $ \raw -> do
    let roomKey = toSqlKey (fromIntegral raw :: Int64) :: ResourceId
    saEnsureSchedulableRoom access roomKey
    saEnsureRoomAllowed access subjectKey roomKey
  loaded <- Slots.loadSlotSnapshot
    (fromIntegral teacherInt) (fromIntegral studentInt) (fromIntegral subjectInt)
    (fromIntegral <$> roomInt) request
  snapshot <- case loaded of
    Right snapshot -> pure snapshot
    Left _ -> liftIO $ throwIO err500 { errBody = "Slot suggestions could not be computed" }
  pure SlotSuggestionsDTO
    { computedAt = now
    , suggestions =
        [ SlotSuggestionDTO
            { startAt = Slots.sgStart suggestion
            , endAt = Slots.sgEnd suggestion
            , roomId = fromIntegral (Slots.sgRoomId suggestion)
            , roomName = Slots.sgRoomName suggestion
            , insidePreferred = Slots.sgInsidePreferred suggestion
            , teacherGapMinutes = Slots.sgTeacherGapMinutes suggestion
            }
        | suggestion <- Slots.suggestSlots request snapshot
        ]
    }

-- | The schedule exclusion constraint (school_schedule_occupancy, 23P01) is
-- the authority on double bookings; its refusal is a conflict, not a fault.
-- Any other database error is rethrown unchanged.
scheduleConflictAsError :: IO (Either ServerError a) -> IO (Either ServerError a)
scheduleConflictAsError action = do
  outcome <- try action
  case outcome of
    Left sqlError
      | sqlState sqlError == "23P01" ->
          pure (Left err409 { errBody = "Horario no disponible: el profesor, el estudiante o la sala ya tienen una reserva" })
      | otherwise -> throwIO (sqlError :: SqlError)
    Right result -> pure result
