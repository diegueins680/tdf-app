module TDF.Ticketing.Wallet (heldTickets, buyerOrders) where

import Data.Text (Text)
import Database.Persist
import Database.Persist.Sql (SqlPersistT)
import TDF.Models.SocialEventsModels

heldTickets :: Text -> SqlPersistT IO [Entity EventTicket]
heldTickets party =
    selectList [EventTicketCurrentHolderPartyId ==. Just party] [Desc EventTicketId]

buyerOrders :: Text -> Maybe Text -> SqlPersistT IO [Entity EventTicketOrder]
buyerOrders party status =
    selectList
        ((EventTicketOrderBuyerPartyId ==. Just party) : maybe [] (\value -> [EventTicketOrderStatus ==. value]) status)
        [Desc EventTicketOrderPurchasedAt, Desc EventTicketOrderId, LimitTo 500]
