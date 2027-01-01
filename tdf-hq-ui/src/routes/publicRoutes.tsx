import { lazyWithReload as lazy } from '../utils/lazyWithReload';
import { Navigate, Route, useLocation } from 'react-router-dom';
import { ticketCodeFromHash } from '../utils/ticketPassLink';

import PublicBranding from '../components/PublicBranding';
import { canonicalizeLegacySocialEventsPath } from '../utils/socialEventRoutes';
import { useSession } from '../session/SessionContext';
import { defaultLandingPath } from '../utils/loginRouting';
import RouteLoadingFallback from './RouteLoadingFallback';

const MusicContestPage = lazy(() => import('../pages/MusicContestPage'));
const MobileAppPage = lazy(() => import('../pages/MobileAppPage'));
const MyTicketsPage = lazy(() => import('../pages/MyTicketsPage'));
const TicketPassPage = lazy(() => import('../pages/TicketPassPage'));
const AccountDeletionPage = lazy(() => import('../pages/AccountDeletionPage'));
const VideoCampaignsPage = lazy(() => import('../pages/VideoCampaignsPage'));
const ArtistOnboardingPage = lazy(() => import('../pages/ArtistOnboardingPage'));
const ArtistPublicPage = lazy(() => import('../pages/ArtistPublicPage'));
const CourseProductionLandingPage = lazy(() => import('../pages/CourseProductionLandingPage'));
const CityEventsPage = lazy(() => import('../pages/CityEventsPage'));
const CommerceHubPage = lazy(() => import('../pages/CommerceHubPage'));
const DatafastReturnPage = lazy(() => import('../pages/DatafastReturnPage'));
const DonationPage = lazy(() => import('../pages/DonationPage'));
const DistributionLandingPage = lazy(() => import('../pages/DistributionLandingPage'));
const DomoVenuePage = lazy(() => import('../pages/DomoVenuePage'));
const DomoQuoteCheckoutPage = lazy(() => import('../pages/DomoQuoteCheckoutPage'));
const DirectorySearchPage = lazy(() => import('../pages/DirectorySearchPage'));
const DirectoryPublicDetailPage = lazy(() => import('../pages/DirectoryPublicDetailPage'));
const EventAdminInvitationAcceptPanel = lazy(() => import('../components/events/EventAdminInvitationAcceptPanel'));
const EventCommunityEntry = lazy(() => import('./EventCommunityEntry'));
const SocialEventWorkspacePage = lazy(() => import('../pages/SocialEventWorkspacePage'));
const FanClubPage = lazy(() => import('../pages/FanClubPage'));
const SharedChartPage = lazy(() => import('../features/listening/ProfileSongs'));
const FanHubPage = lazy(() => import('../pages/FanHubPage'));
const FeedbackPage = lazy(() => import('../pages/FeedbackPage'));
const GoogleDriveCallbackPage = lazy(() => import('../pages/GoogleDriveCallbackPage'));
const InscripcionPage = lazy(() => import('../pages/inscripcion/InscripcionPage'));
const InstagramCallbackPage = lazy(() => import('../pages/InstagramCallbackPage'));
const InventoryScanPage = lazy(() => import('../pages/InventoryScanPage'));
const JamCircuitPage = lazy(() => import('../pages/JamCircuitPage'));
const LiveSessionPublicPage = lazy(() => import('../pages/LiveSessionPublicPage'));
const LoginPage = lazy(() => import('../pages/LoginPage'));
const EventTeamInvitationPage = lazy(() => import('../pages/EventTeamInvitationPage'));
const MarketplaceOrderTrackingPage = lazy(() => import('../pages/MarketplaceOrderTrackingPage'));
const MarketplacePage = lazy(() => import('../pages/MarketplacePage'));
const MerchReputationPage = lazy(() => import('../pages/MerchReputationPage'));
const MerchCartPage = lazy(() => import('../pages/MerchCartPage'));
const MerchDiscoveryPage = lazy(() => import('../pages/MerchDiscoveryPage'));
const MerchOrderTrackingPage = lazy(() => import('../pages/MerchOrderTrackingPage'));
const MerchProductPage = lazy(() => import('../pages/MerchProductPage'));
const MerchStorefrontPage = lazy(() => import('../pages/MerchStorefrontPage'));
const MixingMasteringPage = lazy(() => import('../pages/MixingMasteringPage'));
const ServiceDatafastReturnPage = lazy(() => import('../pages/ServiceDatafastReturnPage'));
const ServiceOrderTrackingPage = lazy(() => import('../pages/ServiceOrderTrackingPage'));
const MusicMakerPage = lazy(() => import('../pages/MusicMakerPage'));
const MusicReleasePublicPage = lazy(() => import('../pages/MusicReleasePublicPage'));
const MusicCatalogPage = lazy(() => import('../pages/MusicCatalogPage'));
const NotFoundPage = lazy(() => import('../pages/NotFoundPage'));
const PublicBookingPage = lazy(() => import('../pages/PublicBookingPage'));
const PublicBookingOrderTrackingPage = lazy(() => import('../pages/PublicBookingOrderTrackingPage'));
const PublicReputationRightsPage = lazy(() => import('../pages/PublicReputationRightsPage'));
const SecurityPage = lazy(() => import('../pages/SecurityPage'));
const PublicEventTicketsPage = lazy(() => import('../pages/PublicEventTicketsPage'));
const ProviderPaymentReturnPage = lazy(() => import('../pages/ProviderPaymentReturnPage'));
const PublicWhatsAppConsentPage = lazy(() => import('../pages/PublicWhatsAppConsentPage'));
const PublicWhatsAppConsentSuccessPage = lazy(() => import('../pages/PublicWhatsAppConsentSuccessPage'));
const InteractionPage = lazy(() => import('../pages/InteractionPage'));
const RecordsPublicPage = lazy(() => import('../pages/RecordsPublicPage'));
const ResetPasswordPage = lazy(() => import('../pages/ResetPasswordPage'));
const TrialsPage = lazy(() => import('../pages/TrialsPage'));
const TechnologiesPage = lazy(() => import('../pages/TechnologiesPage'));
const TdfPlatformPage = lazy(() => import('../pages/TdfPlatformPage'));

const DJ_BOOTH_SERVICE_CODE = 'dj-booth-practice';

// DJ booth is an ordinary service in the public booking form. Keep the old
// dedicated URL alive for published links by sending it to /reservar with the
// service preselected (and any tracking params preserved).
export function LegacyDjBoothRedirect() {
  const location = useLocation();
  const params = new URLSearchParams(location.search);
  params.delete('service');
  params.set('servicio', DJ_BOOTH_SERVICE_CODE);
  return <Navigate to={{ pathname: '/reservar', search: `?${params.toString()}`, hash: location.hash }} replace />;
}

export function LegacySocialEventsRedirect() {
  const location = useLocation();
  const target = canonicalizeLegacySocialEventsPath(
    location.pathname,
    location.search,
    location.hash,
  );
  return <Navigate to={target ?? '/social/eventos'} replace />;
}

/** Returning signed-in visitors open Comunidad; guests keep the public start page. */
/** The event's ticket page; a link that carries a ticket opens that ticket's QR instead of the storefront. */
export function EventTicketsEntry() {
  const { hash } = useLocation();
  return ticketCodeFromHash(hash) ? <TicketPassPage /> : <PublicEventTicketsPage />;
}

export function RootLandingRedirect() {
  const { session, loading } = useSession();
  // The cached session is only a hint: a valid cookie can exist without it
  // (cleared or blocked storage) and a cached user can be expired or revoked.
  // Choose the destination only after the bounded /session bootstrap settles.
  if (loading) return <RouteLoadingFallback />;
  return <Navigate to={session ? defaultLandingPath(session.roles, session.modules) : '/inicio'} replace />;
}

export function renderPublicRoutes() {
  return (
    <>
      <Route path="/" element={<RootLandingRedirect />} />
      <Route path="/perfil/:partyId/canciones" element={<PublicBranding><SharedChartPage /></PublicBranding>} />
      <Route path="/event-team/accept" element={<EventTeamInvitationPage />} />
      <Route path="/instagram" element={<Navigate to="/tdf?utm_source=instagram&utm_medium=social&utm_campaign=instagram_profile" replace />} />
      <Route path="/ig" element={<Navigate to="/tdf?utm_source=instagram&utm_medium=social&utm_campaign=instagram_profile" replace />} />
      <Route path="/tdf" element={<PublicBranding><TdfPlatformPage /></PublicBranding>} />
      <Route path="/concursos/:edition" element={<PublicBranding><MusicContestPage /></PublicBranding>} />
      <Route path="/spacetrip" element={<Navigate to="/concursos/spacetrip-2027" replace />} />
      <Route path="/tecnologia" element={<PublicBranding><TechnologiesPage /></PublicBranding>} />
      <Route path="/technology" element={<Navigate to="/tecnologia?lang=en" replace />} />
      <Route path="/comercio" element={<PublicBranding><CommerceHubPage /></PublicBranding>} />
      <Route path="/commerce" element={<Navigate to="/comercio" replace />} />
      <Route path="/distribucion" element={<PublicBranding><DistributionLandingPage /></PublicBranding>} />
      <Route path="/distribution" element={<Navigate to="/distribucion" replace />} />
      <Route path="/sobre-tdf" element={<Navigate to="/tdf" replace />} />
      <Route path="/inicio" element={<PublicBranding><DirectorySearchPage /></PublicBranding>} />
      <Route path="/buscar" element={<PublicBranding><DirectorySearchPage /></PublicBranding>} />
      <Route path="/directorio/:slug" element={<PublicBranding><DirectoryPublicDetailPage kind="profile" /></PublicBranding>} />
      <Route path="/clasificados/:slug" element={<PublicBranding><DirectoryPublicDetailPage kind="classified" /></PublicBranding>} />
      <Route path="/eventos/:eventId" element={<PublicBranding><EventAdminInvitationAcceptPanel /><DirectoryPublicDetailPage kind="event" /></PublicBranding>} />
      <Route path="/social/eventos/:eventId" element={<EventCommunityEntry />}>
        <Route index element={<SocialEventWorkspacePage />} />
      </Route>
      <Route path="/eventos/:eventId/entradas" element={<PublicBranding><EventTicketsEntry /></PublicBranding>} />
      <Route path="/eventos/:eventId/orden/:orderId" element={<PublicBranding><PublicEventTicketsPage /></PublicBranding>} />
      <Route path="/conciertos" element={<Navigate to="/social/eventos" replace />} />
      <Route path="/conciertos/:city" element={<PublicBranding><CityEventsPage /></PublicBranding>} />
      <Route path="/jams" element={<PublicBranding><JamCircuitPage /></PublicBranding>} />
      <Route path="/mis-entradas" element={<PublicBranding><MyTicketsPage /></PublicBranding>} />
      <Route path="/pagos/retorno" element={<PublicBranding><ProviderPaymentReturnPage /></PublicBranding>} />
      <Route path="/venues/:venueId" element={<PublicBranding><DirectoryPublicDetailPage kind="venue" /></PublicBranding>} />
      <Route path="/conversacion/:destinationKind/:destinationId" element={<PublicBranding><InteractionPage /></PublicBranding>} />
      <Route path="/fans" element={<PublicBranding><FanHubPage /></PublicBranding>} />
      <Route path="/fans/clubs/:artistId" element={<PublicBranding><FanClubPage /></PublicBranding>} />
      <Route path="/mi-artista/campanas" element={<PublicBranding><VideoCampaignsPage /></PublicBranding>} />
      <Route path="/mi-artista" element={<PublicBranding><FanHubPage focusArtist /></PublicBranding>} />
      <Route path="/artista/crear" element={<PublicBranding><ArtistOnboardingPage /></PublicBranding>} />
      <Route path="/artista/:slugOrId" element={<PublicBranding><ArtistPublicPage /></PublicBranding>} />
      <Route path="/a/:slugOrId" element={<PublicBranding><ArtistPublicPage /></PublicBranding>} />
      <Route path="/marketplace" element={<PublicBranding><MarketplacePage /></PublicBranding>} />
      <Route path="/merch/tiendas/:storeId" element={<PublicBranding><MerchReputationPage kind="store" /></PublicBranding>} />
      <Route path="/merch/productos/:productId" element={<PublicBranding><MerchReputationPage kind="product" /></PublicBranding>} />
      <Route path="/tiendas" element={<PublicBranding><MerchDiscoveryPage /></PublicBranding>} />
      <Route path="/tienda/:storeSlug" element={<PublicBranding><MerchStorefrontPage /></PublicBranding>} />
      <Route path="/tienda/:storeSlug/producto/:productSlug" element={<PublicBranding><MerchProductPage /></PublicBranding>} />
      <Route path="/tienda/:storeSlug/carrito" element={<PublicBranding><MerchCartPage /></PublicBranding>} />
      <Route path="/tienda/orden/:orderId" element={<PublicBranding><MerchOrderTrackingPage /></PublicBranding>} />
      <Route path="/marketplace/orden/:orderId" element={<PublicBranding><MarketplaceOrderTrackingPage /></PublicBranding>} />
      <Route path="/mezcla-mastering" element={<PublicBranding><MixingMasteringPage /></PublicBranding>} />
      <Route path="/mezcla-mastering/pago-datafast" element={<PublicBranding><ServiceDatafastReturnPage /></PublicBranding>} />
      <Route path="/mezcla-mastering/pedido/:orderNumber" element={<PublicBranding><ServiceOrderTrackingPage /></PublicBranding>} />
      <Route path="/services/mixing-mastering" element={<Navigate to="/mezcla-mastering" replace />} />
      <Route path="/marketplace/pago-datafast" element={<PublicBranding><DatafastReturnPage /></PublicBranding>} />
      <Route path="/oauth/google-drive/callback" element={<PublicBranding><GoogleDriveCallbackPage /></PublicBranding>} />
      <Route path="/oauth/instagram/callback" element={<PublicBranding><InstagramCallbackPage /></PublicBranding>} />
      <Route path="/curso/produccion-musical-dic-2025" element={<Navigate to="/curso/produccion-musical-jun-2026" replace />} />
      <Route path="/curso/produccion-musical-abr-2026" element={<Navigate to="/curso/produccion-musical-jun-2026" replace />} />
      <Route path="/curso/:slug/orden/:registrationId" element={<PublicBranding><CourseProductionLandingPage /></PublicBranding>} />
      <Route path="/curso/:slug" element={<PublicBranding><CourseProductionLandingPage /></PublicBranding>} />
      <Route path="/inscripcion/:slug" element={<PublicBranding><InscripcionPage /></PublicBranding>} />
      <Route path="/trials" element={<PublicBranding><TrialsPage /></PublicBranding>} />
      <Route path="/live-sessions/registro" element={<PublicBranding><LiveSessionPublicPage /></PublicBranding>} />
      <Route path="/app" element={<PublicBranding><MobileAppPage /></PublicBranding>} />
      <Route path="/cuenta/eliminar" element={<PublicBranding><AccountDeletionPage /></PublicBranding>} />
      <Route path="/feedback" element={<PublicBranding><FeedbackPage /></PublicBranding>} />
      {/* Public: checkout links its terms and privacy policy here for buyers without an account. */}
      <Route path="/seguridad" element={<PublicBranding><SecurityPage /></PublicBranding>} />
      <Route path="/privacidad" element={<PublicBranding><PublicReputationRightsPage /></PublicBranding>} />
      <Route path="/apelaciones" element={<PublicBranding><PublicReputationRightsPage view="appeal" /></PublicBranding>} />
      <Route path="/reputacion/como-se-calcula" element={<PublicBranding><PublicReputationRightsPage view="calculation" /></PublicBranding>} />
      <Route path="/whatsapp/consentimiento" element={<PublicBranding><PublicWhatsAppConsentPage /></PublicBranding>} />
      <Route path="/whatsapp/ok" element={<PublicBranding><PublicWhatsAppConsentSuccessPage /></PublicBranding>} />
      <Route path="/records" element={<PublicBranding><RecordsPublicPage /></PublicBranding>} />
      <Route path="/musica" element={<PublicBranding><MusicCatalogPage /></PublicBranding>} />
      <Route path="/musica/:slug" element={<PublicBranding><MusicReleasePublicPage /></PublicBranding>} />
      <Route path="/social/events/*" element={<LegacySocialEventsRedirect />} />
      <Route path="/inventario/scan/:token" element={<PublicBranding><InventoryScanPage /></PublicBranding>} />
      <Route path="/donar" element={<PublicBranding><DonationPage /></PublicBranding>} />
      <Route path="/reservar" element={<PublicBranding><PublicBookingPage /></PublicBranding>} />
      <Route path="/reservas/orden/:bookingId" element={<PublicBranding><PublicBookingOrderTrackingPage /></PublicBranding>} />
      <Route path="/dj-booth" element={<LegacyDjBoothRedirect />} />
      <Route path="/reservar/dj-booth" element={<LegacyDjBoothRedirect />} />
      <Route path="/domo-del-pululahua" element={<PublicBranding><DomoVenuePage /></PublicBranding>} />
      <Route path="/domo-del-pululahua/cotizaciones/:quoteId" element={<PublicBranding><DomoQuoteCheckoutPage /></PublicBranding>} />
      <Route path="/venues/domo-del-pululahua" element={<Navigate to="/domo-del-pululahua" replace />} />
      <Route path="/login" element={<PublicBranding showHeader showLoginButton={false}><LoginPage /></PublicBranding>} />
      <Route path="/reset" element={<PublicBranding showHeader showLoginButton={false}><ResetPasswordPage /></PublicBranding>} />
      <Route path="/herramientas/creador-musical" element={<PublicBranding><MusicMakerPage /></PublicBranding>} />
      <Route path="*" element={<PublicBranding><NotFoundPage /></PublicBranding>} />
    </>
  );
}
