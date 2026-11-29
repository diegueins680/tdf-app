{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | EVT-TOURNAMENT-001: one pairs tournament per event (for example a
-- "Torneo de 40"), its registered pairs and its single-elimination bracket.
-- Production creates these tables with
-- @tdf-hq/sql/2026-11-28_event_tournament.sql@; the Persistent migration below
-- serves development and test databases.
module TDF.Models.EventTournament where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist.TH

import TDF.Models.SocialEventsModels (SocialEventId)

share
    [mkPersist sqlSettings, mkMigrate "migrateEventTournament"]
    [persistLowerCase|
EventTournament sql=event_tournament
    eventId SocialEventId
    enabled Bool default=FALSE
    title Text default='Torneo de 40'
    registrationDeadline UTCTime Maybe
    feeMinor Int64 default=0
    currency Text default='USD'
    maxPairs Int Maybe
    chicasToWin Int default=2
    rulesText Text Maybe
    prizeText Text Maybe
    status Text default='registration'
    thirdPlace Bool default=FALSE
    drawSeed Int64 Maybe
    drawnAt UTCTime Maybe
    createdAt UTCTime default=CURRENT_TIMESTAMP
    updatedAt UTCTime default=CURRENT_TIMESTAMP
    UniqueEventTournamentEvent eventId
    deriving Show

EventTournamentPair sql=event_tournament_pair
    tournamentId EventTournamentId
    code Text
    pairName Text Maybe
    player1Name Text
    player2Name Text
    contactPhone Text
    contactEmail Text Maybe
    dedupeKey Text
    paymentStatus Text default='pending'
    paidAt UTCTime Maybe
    status Text default='registered'
    source Text default='public'
    termsAcceptedAt UTCTime Maybe
    seedPosition Int Maybe
    createdAt UTCTime default=CURRENT_TIMESTAMP
    updatedAt UTCTime default=CURRENT_TIMESTAMP
    UniqueEventTournamentPairCode code
    deriving Show

EventTournamentMatch sql=event_tournament_match
    tournamentId EventTournamentId
    round Int
    position Int
    thirdPlace Bool default=FALSE
    pairAId EventTournamentPairId Maybe
    pairBId EventTournamentPairId Maybe
    isBye Bool default=FALSE
    chicasA Int Maybe
    chicasB Int Maybe
    pointsA Int Maybe
    pointsB Int Maybe
    winnerPairId EventTournamentPairId Maybe
    tableNumber Int Maybe
    playedAt UTCTime Maybe
    createdAt UTCTime default=CURRENT_TIMESTAMP
    updatedAt UTCTime default=CURRENT_TIMESTAMP
    UniqueEventTournamentMatchSlot tournamentId round position
    deriving Show
|]
