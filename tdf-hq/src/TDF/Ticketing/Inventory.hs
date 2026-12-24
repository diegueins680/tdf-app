{-# LANGUAGE OverloadedStrings #-}

module TDF.Ticketing.Inventory (reserveTicketInventory, ticketReservationTime) where

import Control.Monad.IO.Class (liftIO)
import Data.Time (UTCTime)
import Database.Persist
import Database.Persist.Sql
import qualified TDF.Models.SocialEventsModels as M

-- | Sample in a separate statement after the new reservation's final row-lock
-- wait. Request time, transaction time and a clock read inside a locking SELECT
-- can all predate that wait. Callers retain their request time for audit.
ticketReservationTime :: SqlPersistT IO UTCTime
ticketReservationTime = do
  rows <- rawSql "SELECT clock_timestamp()" [] :: SqlPersistT IO [Single UTCTime]
  case rows of
    [Single admissionTime] -> pure admissionTime
    _ -> liftIO (fail "Expected one ticket reservation clock sample")

-- | Call in the transaction that creates the hold/order. Locks serialize tiers
-- sharing an event capacity. A failed order must roll back this reservation.
-- Pass a fresh ticketReservationTime after all Event/Tier/Promo/policy locks.
-- This is inventory authority, not payment or event-publication authorization.
reserveTicketInventory :: M.SocialEventId -> M.EventTicketTierId -> Int -> UTCTime
  -> SqlPersistT IO Bool
reserveTicketInventory eventKey tierKey quantity now
  | quantity <= 0 || quantity > 100 = pure False
  | otherwise = do
      tables <- rawSql "SELECT to_regclass('public.event_crm_control') IS NOT NULL" []
        :: SqlPersistT IO [Single Bool]
      blocked <- case tables of
        [Single True] -> do
          rows <- rawSql "SELECT EXISTS(SELECT 1 FROM event_crm_control WHERE event_id=? AND transport_required AND NOT combination_sales_enabled)"
            [toPersistValue eventKey] :: SqlPersistT IO [Single Bool]
          pure (rows /= [Single False])
        _ -> pure False
      if blocked then pure False else reserveCurrent
  where
    reserveCurrent = do
      events <- rawSql "SELECT ?? FROM social_event WHERE id=? FOR UPDATE" [toPersistValue eventKey]
      tiers <- rawSql "SELECT ?? FROM event_ticket_tier WHERE id=? AND event_id=? FOR UPDATE"
        [toPersistValue tierKey, toPersistValue eventKey]
      case (events, tiers) of
        ([Entity _ event], [Entity _ tier])
          | M.eventTicketTierIsActive tier
          -- Every new hold uses the post-lock admission clock, including the
          -- event cutoff. Tier/promotion/policy contention cannot extend sales.
          , maybe True (now <) (M.socialEventEndTime event)
          , maybe True (<= now) (M.eventTicketTierSalesStart tier)
          , maybe True (now <=) (M.eventTicketTierSalesEnd tier) -> do
              -- Sales across tiers can exceed BIGINT even when every row fits.
              capacityAvailable <- case M.socialEventCapacity event of
                Nothing -> pure True
                Just capacity -> do
                  rows <- rawSql
                    "SELECT COALESCE(sum(quantity_sold::numeric),0) + ?::numeric <= ?::numeric FROM event_ticket_tier WHERE event_id=?"
                    [toPersistValue quantity, toPersistValue capacity, toPersistValue eventKey]
                  pure (rows == [Single True])
              if not capacityAvailable then pure False else do
                changed <- updateWhereCount
                  [ M.EventTicketTierId ==. tierKey
                  , M.EventTicketTierIsActive ==. True
                  , M.EventTicketTierQuantitySold <=. M.eventTicketTierQuantityTotal tier - quantity
                  ]
                  [ M.EventTicketTierQuantitySold +=. quantity
                  , M.EventTicketTierUpdatedAt =. now
                  ]
                pure (changed == 1)
        _ -> pure False
