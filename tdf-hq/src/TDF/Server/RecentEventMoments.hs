{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
module TDF.Server.RecentEventMoments (recentMomentsServer) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, asks)
import qualified Data.Text as T
import Data.Time (addUTCTime, getCurrentTime)
import Database.Persist (toPersistValue)
import Database.Persist.Sql (Single(..), rawSql, runSqlPool)
import Servant (Handler, Headers, Header, addHeader)
import TDF.DB (Env(envPool))
import TDF.DTO.SocialEventsDTO (RecentMomentDTO(..))
import TDF.Models (PartyId)

-- Rank after checking visibility, so hidden moments affect neither the cover nor the count.
recentMomentsServer :: Maybe PartyId -> ReaderT Env Handler (Headers '[Header "Cache-Control" T.Text] [RecentMomentDTO])
recentMomentsServer viewer = do
    pool <- asks envPool
    now <- liftIO getCurrentTime
    let previewKind = case viewer of
            Nothing -> "'image'"
            Just _ -> "CASE WHEN m.media_type='video' THEN 'video' ELSE 'image' END"
        previewUrl = case viewer of
            Nothing -> "e.image_url"
            Just _ -> "CASE WHEN m.media_type IN ('image','video') THEN m.media_url ELSE e.image_url END"
        query = T.unwords
            [ "WITH ranked AS (SELECT e.id AS event_id, e.title, m.id, m.created_at,"
            , previewKind <> " AS kind,", previewUrl <> " AS preview,"
            , "count(*) OVER (PARTITION BY e.id) AS total,"
            , "row_number() OVER (PARTITION BY e.id ORDER BY m.created_at DESC,m.id DESC) AS position"
            , "FROM event_moment m JOIN directory_public_rsvp_event e ON e.id=m.event_id"
            , "WHERE e.public_share_eligible AND m.created_at>? AND m.created_at<=?"
            , "AND interaction_resolve('event_moment',m.id::text,?::bigint)->>'public'='true')"
            , "SELECT event_id::text,title,id::text,created_at,total,kind,preview FROM ranked"
            , "WHERE position=1 ORDER BY created_at DESC,ranked.id DESC LIMIT 12"
            ]
    rows <- liftIO $ runSqlPool (rawSql query
        [toPersistValue (addUTCTime (-7 * 86400) now), toPersistValue now, toPersistValue viewer]) pool
    pure $ addHeader ("private, no-store" :: T.Text)
        [ RecentMomentDTO eventId title momentId published total kind preview
        | (Single eventId, Single title, Single momentId, Single published, Single total,
           Single kind, Single preview) <- rows ]
