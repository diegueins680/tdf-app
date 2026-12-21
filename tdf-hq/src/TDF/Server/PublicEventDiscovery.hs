module TDF.Server.PublicEventDiscovery (publicEventDiscoveryServer) where

import Control.Monad.Reader (ReaderT)
import Servant (Handler, ServerT, (:<|>)(..))
import TDF.API.SocialEventsAPI (PublicUpcomingEventsAPI)
import TDF.DB (Env)
import TDF.Server.RecentEventMoments (recentMomentsServer)
import TDF.Server.SocialEventsHandlers (publicUpcomingEventsServer)

publicEventDiscoveryServer :: ServerT PublicUpcomingEventsAPI (ReaderT Env Handler)
publicEventDiscoveryServer = publicUpcomingEventsServer :<|> recentMomentsServer Nothing
