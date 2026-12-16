import { lazyWithReload as lazy } from '../utils/lazyWithReload';
import { Navigate, Outlet, Route, useSearchParams } from 'react-router-dom';

const Shell = lazy(() => import('./AppShell').then((module) => ({ default: module.Shell })));
const ConfigurationIndexRedirect = lazy(() => import('./AppShell').then((module) => ({
  default: module.ConfigurationIndexRedirect,
})));

const NotificationPage = lazy(() => import('../pages/NotificationPage'));
const AboutPage = lazy(() => import('../pages/AboutPage'));
const AdsInboxPage = lazy(() => import('../pages/AdsInboxPage'));
const AdminDiagnosticsPage = lazy(() => import('../pages/AdminDiagnosticsPage'));
const AdminTokenPage = lazy(() => import('../pages/AdminTokenPage'));
const AdminUsersPage = lazy(() => import('../pages/AdminUsersPage'));
const ArtistEnrichmentReviewPage = lazy(() => import('../pages/ArtistEnrichmentReviewPage'));
const BookingsPage = lazy(() => import('../pages/BookingsPage'));
const BrainAdminPage = lazy(() => import('../pages/BrainAdminPage'));
const CatalogsPage = lazy(() => import('../pages/CatalogsPage'));
const FeedbackCatalogPage = lazy(() => import('../pages/FeedbackCatalogPage'));
const CalendarSyncPage = lazy(() => import('../pages/CalendarSyncPage'));
const MusicCampaignsPage = lazy(() => import('../pages/MusicCampaignsPage'));
const CampaignAutomationsPage = lazy(() => import('../pages/CampaignAutomationsPage'));
const ChatKitPage = lazy(() => import('../pages/ChatKitPage'));
const ChatPage = lazy(() => import('../pages/ChatPage'));
const ClassesPage = lazy(() => import('../pages/ClassesPage'));
const CmsAdminPage = lazy(() => import('../pages/CmsAdminPage'));
const CommerceProviderEventsPage = lazy(() => import('../pages/CommerceProviderEventsPage'));
const CompaniesPage = lazy(() => import('../pages/CompaniesPage'));
const CourseBuilderPage = lazy(() => import('../pages/CourseBuilderPage'));
const CourseRegistrationsAdminPage = lazy(() => import('../pages/CourseRegistrationsAdminPage'));
const DocsPage = lazy(() => import('../pages/DocsPage'));
const DirectoryManagePage = lazy(() => import('../pages/DirectoryManagePage'));
const DirectoryAdminPage = lazy(() => import('../pages/DirectoryAdminPage'));
const GenreSuggestionsAdminPage = lazy(() => import('../pages/GenreSuggestionsAdminPage'));
const EstebanMunozReportPage = lazy(() => import('../pages/EstebanMunozReportPage'));
const AccountStatement = lazy(() => import('../pages/EstebanMunozReportPage').then(({ AccountStatement }) => ({
  default: AccountStatement,
})));

function AccountReportRoute() {
  const [params] = useSearchParams();
  return params.get('reporte') === 'emanuele-pilo-pais'
    ? <AccountStatement statement="emanuele-pilo-pais" />
    : <WorkAccountReportBuilderPage />;
}

const RecordsIngestionPage = lazy(() => import('../pages/RecordsIngestionPage'));
const EventDiscoverySourcesPage = lazy(() => import('../pages/EventDiscoverySourcesPage'));
const DavidCelayaReportPage = lazy(() => import('../pages/DavidCelayaReportPage'));
const WorkAccountReportBuilderPage = lazy(() => import('../pages/WorkAccountReportBuilderPage'));
const FanClubPage = lazy(() => import('../pages/FanClubPage'));
const FanClubMemberProfilePage = lazy(() => import('../pages/FanClubMemberProfilePage'));
const InstagramConnectPage = lazy(() => import('../pages/InstagramConnectPage'));
const InternshipsPage = lazy(() => import('../pages/InternshipsPage'));
const InternTaskDetailPage = lazy(() => import('../pages/InternTaskDetailPage'));
const InternAuditPlanPage = lazy(() => import('../pages/InternAuditPlanPage'));
const InternalFeedbackPage = lazy(() => import('../pages/InternalFeedbackPage'));
const InventoryPage = lazy(() => import('../pages/InventoryPage'));
const KanbanPage = lazy(() => import('../pages/KanbanPage'));
const LabelArtistsPage = lazy(() => import('../pages/LabelArtistsPage'));
const LabelAssetsPage = lazy(() => import('../pages/LabelAssetsPage'));
const ProductionWorkspacePage = lazy(() => import('../pages/ProductionWorkspacePage'));
const LabelProjectsPage = lazy(() => import('../pages/LabelProjectsPage'));
const LabelReleasesPage = lazy(() => import('../pages/LabelReleasesPage'));
const MusicReleaseStudioPage = lazy(() => import('../pages/MusicReleaseStudioPage'));
const MusicLibraryPage = lazy(() => import('../pages/MusicLibraryPage'));
const LabelTracksPage = lazy(() => import('../pages/LabelTracksPage'));
const DdexInboxPage = lazy(() => import('../features/ddex/DdexInboxPage'));
const DdexDocumentPage = lazy(() => import('../features/ddex/DdexDocumentPage'));
const PartnerManagementPage = lazy(() => import('../features/ddex/PartnerManagementPage'));
const LeadsPage = lazy(() => import('../pages/LeadsPage'));
const LiveSessionIntakePage = lazy(() => import('../pages/LiveSessionIntakePage'));
const LogsPage = lazy(() => import('../pages/LogsPage'));
const ManualPage = lazy(() => import('../pages/ManualPage'));
const MarketplaceOrdersPage = lazy(() => import('../pages/MarketplaceOrdersPage'));
const MerchOrderReviewPage = lazy(() => import('../pages/MerchOrderReviewPage'));
const MerchSellerReputationPage = lazy(() => import('../pages/MerchSellerReputationPage'));
const MerchReputationModerationPage = lazy(() => import('../pages/MerchReputationModerationPage'));
const MerchReputationPreferencesPage = lazy(() => import('../pages/MerchReputationPreferencesPage'));
const MerchAdminPage = lazy(() => import('../pages/MerchAdminPage'));
const MerchSellerPage = lazy(() => import('../pages/MerchSellerPage'));
const NotFoundPage = lazy(() => import('../pages/NotFoundPage'));
const OrdersPage = lazy(() => import('../pages/OrdersPage'));
const OperationsControlCenterPage = lazy(() => import('../pages/OperationsControlCenterPage'));
const PartiesPage = lazy(() => import('../pages/PartiesPage'));
const PaymentsPage = lazy(() => import('../pages/PaymentsPage'));
const AppearanceModeCatalogPage = lazy(() => import('../pages/AppearanceModeCatalogPage'));
const PublicProfilePage = lazy(() => import('../pages/PublicProfilePage'));
const ReputationPreferencesPage = lazy(() => import('../pages/ReputationPreferencesPage'));
const ReputationConsentsPage = lazy(() => import('../pages/ReputationConsentsPage'));
const ReportsPage = lazy(() => import('../pages/ReportsPage'));
const RadioAutoStopCatalogPage = lazy(() => import('../pages/RadioAutoStopCatalogPage'));
const ReactionTypesCatalogPage = lazy(() => import('../pages/ReactionTypesCatalogPage'));
const ReservasEquipoPage = lazy(() => import('../pages/ReservasEquipoPage'));
const RoomsPage = lazy(() => import('../pages/RoomsPage'));
const SecurityPage = lazy(() => import('../pages/SecurityPage'));
const ServiceTypesPage = lazy(() => import('../pages/ServiceTypesPage'));
const SocialEventsPage = lazy(() => import('../pages/SocialEventsPage'));
const EventAgreementsPage = lazy(() => import('../pages/EventAgreementsPage'));
const CollaborativeEventCreatorPage = lazy(() => import('../pages/CollaborativeEventCreatorPage'));
const EventLogisticsPage = lazy(() => import('../pages/EventLogisticsPage'));
const EventCrmPage = lazy(() => import('../pages/EventCrmPage'));
const RecentlyDiscoveredEventsPage = lazy(() => import('../pages/RecentlyDiscoveredEventsPage'));
const SocialInboxPage = lazy(() => import('../pages/SocialInboxPage'));
const SocialPageView = lazy(() => import('../pages/SocialPage'));
const SystemPage = lazy(() => import('../pages/SystemPage'));
const SystemStatusPage = lazy(() => import('../pages/SystemStatusPage'));
const TeacherPortalPage = lazy(() => import('../pages/TeacherPortalPage'));
const TdfDomoCampaignPage = lazy(() => import('../pages/TdfDomoCampaignPage'));
const TeachersPage = lazy(() => import('../pages/TeachersPage'));
const TidalAgentPage = lazy(() => import('../pages/TidalAgentPage'));
const TrialLessonsPage = lazy(() => import('../pages/TrialLessonsPage'));
const UserRoleManagement = lazy(() => import('../components/UserRoleManagement'));
const UxOptionsPage = lazy(() => import('../pages/UxOptionsPage'));
const UserActivityPage = lazy(() => import('../pages/UserActivityPage'));
const WhatsAppConsentPage = lazy(() => import('../pages/WhatsAppConsentPage'));
const AccessRequestsPage = lazy(() => import('../pages/AccessRequestsPage'));
const NewAccessRequestPage = lazy(() => import('../pages/AccessRequestsPage').then((module) => ({
  default: module.NewAccessRequestPage,
})));
const AccessRequestReviewPage = lazy(() => import('../pages/AccessRequestsPage').then((module) => ({
  default: module.AccessRequestReviewPage,
})));

export function renderProtectedRoutes() {
  return (
    <>
      <Route element={<Shell />}>
        <Route path="/parties" element={<Navigate to="/crm/contactos" replace />} />
        <Route path="/bookings" element={<Navigate to="/estudio/calendario" replace />} />
        <Route path="/pipelines" element={<Navigate to="/estudio/pipelines" replace />} />
        <Route path="/kanban" element={<Navigate to="/estudio/pipelines" replace />} />
        <Route path="/contactos" element={<Navigate to="/crm/contactos" replace />} />
        <Route path="/system" element={<Navigate to="/configuracion/preferencias" replace />} />
        <Route path="/admin/roles" element={<Navigate to="/configuracion/roles-permisos" replace />} />
        <Route path="/operacion/control" element={<Navigate to="/dashboard/operations" replace />} />

        <Route path="/producciones" element={<ProductionWorkspacePage />} />
        <Route path="/dashboard/operations" element={<OperationsControlCenterPage />} />
        <Route path="/musica/biblioteca" element={<MusicLibraryPage />} />
        <Route path="/mis-clasificados" element={<DirectoryManagePage />} />
        <Route path="/admin/directorio" element={<DirectoryAdminPage />} />
        <Route path="/admin/generos" element={<GenreSuggestionsAdminPage />} />
        <Route path="/mi-profesor" element={<TeacherPortalPage />} />
        <Route path="/notificaciones/:notificationId" element={<NotificationPage />} />
        <Route path="/perfil/:partyId" element={<PublicProfilePage />} />
        <Route path="/reputation/preferences" element={<ReputationPreferencesPage />} />
        <Route path="/reputation/consents" element={<ReputationConsentsPage />} />
        <Route path="/merch/orden/:orderId/evaluar" element={<MerchOrderReviewPage />} />
        <Route path="/merch/reputacion/preferencias" element={<MerchReputationPreferencesPage />} />
        <Route path="/merch/vendedor/tiendas/:storeId/reputacion" element={<MerchSellerReputationPage />} />
        <Route path="/admin/merch/reputacion" element={<MerchReputationModerationPage />} />
        <Route path="/social" element={<SocialPageView />} />
        <Route path="/social/campanas" element={<MusicCampaignsPage />} />
        <Route path="/social/instagram" element={<InstagramConnectPage />} />
        <Route path="/social/inbox" element={<SocialInboxPage />} />
        <Route path="/social/eventos" element={<SocialEventsPage />} />
        <Route path="/social/eventos/nuevo" element={<CollaborativeEventCreatorPage />} />
        <Route path="/social/eventos/:eventId/logistica" element={<EventLogisticsPage />} />
        <Route path="/social/eventos/:eventId/crm" element={<EventCrmPage />} />
        <Route path="/social/eventos/:eventId/acuerdos" element={<EventAgreementsPage />} />
        <Route path="/social/eventos-descubiertos" element={<RecentlyDiscoveredEventsPage />} />
        <Route path="/chat" element={<ChatPage />} />
        <Route path="/docs" element={<DocsPage />} />
        <Route path="/manual" element={<ManualPage />} />
        <Route path="/acerca" element={<AboutPage />} />
        <Route path="/seguridad" element={<SecurityPage />} />
        <Route path="/solicitudes-acceso" element={<AccessRequestsPage />} />
        <Route path="/solicitudes-acceso/nueva" element={<NewAccessRequestPage />} />
        <Route path="/solicitudes-acceso/revision" element={<AccessRequestReviewPage />} />
        <Route path="/fans/clubs/:artistId" element={<FanClubPage />} />
        <Route path="/fans/clubs/:artistId/members" element={<FanClubMemberProfilePage />} />
        <Route path="/fans/clubs/:artistId/members/:partyId" element={<FanClubMemberProfilePage />} />
        <Route path="/practicas" element={<InternshipsPage />} />
        <Route path="/practicas/tareas/:taskId" element={<InternTaskDetailPage />} />
        <Route path="/practicas/auditorias/:planId" element={<InternAuditPlanPage />} />
        <Route path="/feedback/interno" element={<InternalFeedbackPage />} />
        <Route path="/feedback/interno/:reportId" element={<InternalFeedbackPage />} />
        <Route path="/admin/diagnosticos" element={<AdminDiagnosticsPage />} />
        <Route path="/admin/commerce/provider-events" element={<CommerceProviderEventsPage />} />
        <Route path="/admin/merch" element={<MerchAdminPage />} />
        <Route path="/admin/artistas-enriquecimiento" element={<ArtistEnrichmentReviewPage />} />
        <Route path="/admin/artists/enrichment" element={<ArtistEnrichmentReviewPage />} />
        <Route path="/herramientas/chatkit" element={<ChatKitPage />} />
        <Route path="/herramientas/tidal-agent" element={<TidalAgentPage />} />
        <Route path="/herramientas/token-admin" element={<AdminTokenPage />} />
        <Route path="/crm" element={<Outlet />}>
          <Route path="contactos" element={<PartiesPage />} />
          <Route path="empresas" element={<CompaniesPage />} />
          <Route path="leads" element={<LeadsPage />} />
          <Route index element={<Navigate to="contactos" replace />} />
        </Route>

        <Route path="/estudio" element={<Outlet />}>
          <Route path="calendario" element={<BookingsPage />} />
          <Route path="salas" element={<RoomsPage />} />
          <Route path="ordenes" element={<OrdersPage />} />
          <Route path="servicios" element={<ServiceTypesPage />} />
          <Route path="pipelines" element={<KanbanPage />} />
          <Route path="live-sessions" element={<LiveSessionIntakePage />} />
          <Route path="campanas/tdf-sessions-domo" element={<TdfDomoCampaignPage />} />
          <Route path="reportes" element={<ReportsPage />} />
          <Route index element={<Navigate to="calendario" replace />} />
        </Route>

        <Route path="/label" element={<Outlet />}>
          <Route path="artistas" element={<LabelArtistsPage />} />
          <Route path="proyectos" element={<LabelProjectsPage />} />
          <Route path="releases" element={<LabelReleasesPage />} />
          <Route path="releases/nuevo" element={<MusicReleaseStudioPage />} />
          <Route path="releases/:releaseId/versions/:versionId" element={<MusicReleaseStudioPage />} />
          <Route path="assets" element={<LabelAssetsPage />} />
          <Route path="tracks" element={<LabelTracksPage />} />
          <Route path="ddex" element={<DdexInboxPage />} />
          <Route path="ddex/documents/:id" element={<DdexDocumentPage />} />
          <Route path="ddex/documents/:id/import" element={<DdexDocumentPage />} />
          <Route path="ddex/partners" element={<PartnerManagementPage />} />
          <Route index element={<Navigate to="artistas" replace />} />
        </Route>

        <Route path="/escuela" element={<Outlet />}>
          <Route path="profesores" element={<TeachersPage />} />
          <Route path="clases" element={<ClassesPage />} />
          <Route path="trial-lessons" element={<TrialLessonsPage />} />
          <Route path="trial-queue" element={<AdsInboxPage />} />
          <Route index element={<Navigate to="trial-lessons" replace />} />
        </Route>

        <Route path="/finanzas" element={<Outlet />}>
          <Route path="pagos" element={<PaymentsPage />} />
          <Route path="creador-reporte-cuenta" element={<AccountReportRoute />} />
          <Route path="reporte-esteban-munoz" element={<EstebanMunozReportPage />} />
          <Route path="reporte-david-celaya" element={<DavidCelayaReportPage />} />
          <Route index element={<Navigate to="pagos" replace />} />
        </Route>

        <Route path="/operacion" element={<Outlet />}>
          <Route path="inventario" element={<InventoryPage />} />
          <Route path="ordenes-marketplace" element={<MarketplaceOrdersPage />} />
          <Route path="reservas-equipo" element={<ReservasEquipoPage />} />
          <Route index element={<Navigate to="inventario" replace />} />
        </Route>

        <Route path="/mi-tienda" element={<MerchSellerPage />} />

        <Route path="/configuracion" element={<Outlet />}>
          <Route path="catalogos" element={<CatalogsPage />} />
          <Route path="catalogos/radio-auto-stop" element={<RadioAutoStopCatalogPage />} />
          <Route path="catalogos/apariencia" element={<AppearanceModeCatalogPage />} />
          <Route path="catalogos/feedback" element={<FeedbackCatalogPage />} />
          <Route path="catalogos/reacciones" element={<ReactionTypesCatalogPage />} />
          <Route path="catalogos/reacciones-contenido" element={<ReactionTypesCatalogPage catalogCode="content-reaction-types" />} />
          <Route path="catalogos/insignias-creadores" element={<ReactionTypesCatalogPage catalogCode="creator-badge-types" />} />
          <Route path="inscripciones-curso" element={<CourseRegistrationsAdminPage />} />
          <Route path="cursos" element={<CourseBuilderPage />} />
          <Route path="usuarios-admin" element={<AdminUsersPage />} />
          <Route path="estado" element={<SystemStatusPage />} />
          <Route path="actividad" element={<UserActivityPage />} />
          <Route path="logs" element={<LogsPage />} />
          <Route path="brain" element={<BrainAdminPage />} />
          <Route path="roles-permisos" element={<UserRoleManagement />} />
          <Route path="integraciones/calendario" element={<CalendarSyncPage />} />
          <Route path="cms" element={<CmsAdminPage />} />
          <Route path="campanas-automaticas" element={<CampaignAutomationsPage />} />
          <Route path="fuentes-videos" element={<RecordsIngestionPage />} />
          <Route path="fuentes-eventos" element={<EventDiscoverySourcesPage />} />
          <Route path="whatsapp-consentimiento" element={<WhatsAppConsentPage />} />
          <Route path="opciones-ux" element={<UxOptionsPage />} />
          <Route path="preferencias" element={<SystemPage />} />
          <Route index element={<ConfigurationIndexRedirect />} />
        </Route>

        <Route path="*" element={<NotFoundPage />} />
      </Route>
    </>
  );
}
