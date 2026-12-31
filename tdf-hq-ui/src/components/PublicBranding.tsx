import SignupMobileInvitation from '../mobile/SignupMobileInvitation';
import MobilePromo from '../mobile/MobilePromo';
import { useMobileTelemetry } from '../mobile/telemetry';
import { useTranslation } from 'react-i18next';
import { Box, Button, CircularProgress, Container, Divider, Drawer, IconButton, Link, ListSubheader, Menu, MenuItem, Stack, Tooltip, Typography } from '@mui/material';
import { Link as RouterLink, useLocation } from 'react-router-dom';
import BrandLogo from './BrandLogo';
import type { ReactNode } from 'react';
import { Suspense, useCallback, useEffect, useMemo, useState } from 'react';
import { lazyWithReload as lazy } from '../utils/lazyWithReload';
import MenuIcon from '@mui/icons-material/Menu';
import CloseIcon from '@mui/icons-material/Close';
import SearchIcon from '@mui/icons-material/Search';
import MoreVertIcon from '@mui/icons-material/MoreVert';
import { STUDIO_WHATSAPP_URL } from '../config/appConfig';
import { buildLoginRedirectPath } from '../utils/loginRouting';
import InstagramEntryLinks from './InstagramEntryLinks';
import SessionMenu from './SessionMenu';
import { OfflineBanner } from './OfflineBanner';
import UpcomingEventsCarousel, { EVENTS_PATH } from './events/UpcomingEventsCarousel';
import MarketplaceCartButton from './MarketplaceCartButton';
import PeopleSearchButton from './people/PeopleSearchButton';
import { useSession } from '../session/SessionContext';
import { useOptionalThemeMode } from '../theme/themeModeContext';
import { PublicShellQuietContext } from '../utils/publicShellQuiet';
import {
  hasInstagramTrafficSignal,
  readStoredInstagramTraffic,
  rememberInstagramTraffic,
} from '../utils/instagramTraffic';

const FeatureMenu = lazy(() => import('./SidebarNav'));
// Signed-in visitors see their notifications (chat messages included) on every public page too.
const NotificationBell = lazy(() => import('./NotificationBell'));

const PUBLIC_NAV_ITEMS = [
  { label: 'authEntry.search', to: '/buscar' },
  { label: 'authEntry.events', to: EVENTS_PATH },
  { label: 'TDF', to: '/tdf' },
  { label: 'app.title', to: '/app', surface: 'nav' },
  { label: 'authEntry.services', to: '/comercio' },
  { label: 'authEntry.community', to: '/fans' },
  { label: 'authEntry.shop', to: '/marketplace' },
  { label: 'Domo', to: '/domo-del-pululahua' },
  { label: 'authEntry.book', to: '/reservar' },
  { label: 'authEntry.releases', to: '/records' },
] as const;

// The header row on wide screens shows these five; search is the header icon. Every item is listed under
// "Más opciones", which is the whole navigation on phones.
const isHeaderRowPath = (path: string) =>
  path === EVENTS_PATH || path === '/tdf' || path === '/fans' || path === '/marketplace' || path === '/reservar';
// A phone has room for two of them under the logo: what is on, and booking the studio.
const isPhoneHeaderPath = (path: string) => path === EVENTS_PATH || path === '/reservar';
// Paying, holding a ticket or an order, and booking are tasks to finish, not moments to recruit app testers.
const TASK_ROUTE = /^\/(?:mis-entradas|reservar|reservas)(?:\/|$)|\/(?:orden|carrito|cotizaciones|pedido)(?:\/|$)|\/pago-datafast$/;

const CONTACT_EMAIL = 'info@tdfrecords.net';
const CONTACT_WHATSAPP_URL = 'https://wa.me/593984755301';

interface FooterAction {
  label: string;
  kind: 'route' | 'external';
  value: string;
}

export default function PublicBranding({
  children,
  showHeader = true,
  showLoginButton = true,
}: {
  children: ReactNode;
  showHeader?: boolean;
  showLoginButton?: boolean;
}) {
  const { t } = useTranslation();
  const { session } = useSession();
  const [menuAnchor, setMenuAnchor] = useState<null | HTMLElement>(null);
  const [featureMenuOpen, setFeatureMenuOpen] = useState(false);
  useEffect(() => { setFeatureMenuOpen(false); }, [session?.partyId]);
  const location = useLocation();
  const [showInstagramEntryLinks, setShowInstagramEntryLinks] = useState(() => {
    const referrer = typeof document === 'undefined' ? '' : document.referrer;
    return hasInstagramTrafficSignal({ search: location.search, referrer }) || readStoredInstagramTraffic();
  });
  const open = Boolean(menuAnchor);
  const profileRoute = /^\/(artista|a|perfil)\//.test(location.pathname);
  // Commerce pages keep the header (and its cart control) pinned so the cart
  // stays one tap away after scrolling to a product, on every width.
  const stickyHeader = location.pathname === '/marketplace' || location.pathname.startsWith('/marketplace/');
  // Buying a ticket, reading its order and returning from a payment are one
  // task: the shell keeps the brand, the account and help, and drops promotion
  // and the rest of the navigation until the task is over.
  const focusedPurchase = /^\/eventos\/[1-9]\d{0,18}\/(?:entradas$|orden\/)/.test(location.pathname)
    || location.pathname === '/pagos/retorno';
  // Pages report a dead end (missing artist, withdrawn event, 404) through the context below.
  const [deadEnds, setDeadEnds] = useState(0);
  const reportDeadEnd = useCallback((quiet: boolean) => setDeadEnds((count) => Math.max(0, count + (quiet ? 1 : -1))), []);
  const noPromotion = focusedPurchase || deadEnds > 0 || TASK_ROUTE.test(location.pathname);
  const themeMode = useOptionalThemeMode();
  const signupInvitation = Boolean(session && (location.state as { mobileInvitation?: boolean } | null)?.mobileInvitation);
  const landingMobilePromo = ['/', '/inicio', '/tdf', '/fans', '/comunidad'].includes(location.pathname);
  const pageMobilePromo = signupInvitation || landingMobilePromo || profileRoute;
  const bannerMobilePromo = !profileRoute && !['/', '/inicio', '/tdf', '/fans', '/comunidad', '/app', '/login', '/reset', '/feedback', '/cuenta/eliminar'].includes(location.pathname) && !location.pathname.includes('/orden/') && !location.pathname.startsWith('/reservar') && !focusedPurchase;
  const contextualLoginPath = useMemo(
    () => buildLoginRedirectPath(`${location.pathname}${location.search}${location.hash}`),
    [location.hash, location.pathname, location.search],
  );
  const isActiveNavItem = (path: string) =>
    location.pathname === path || location.pathname.startsWith(`${path}/`);
  const trackMobileNav = useMobileTelemetry('nav');
  // The TDF Mobile entry carries its surface so the landing can attribute the visit, and its click is measured
  // as interest; the other items stay plain links.
  const navItemProps = (item: { to: string; surface?: string }) => item.surface
    ? { to: `${item.to}?surface=${item.surface}`, onClick: () => trackMobileNav('mobile_testing_interest_clicked') }
    : { to: item.to };
  const footerPrimaryAction = useMemo<FooterAction>(() => {
    if (
      location.pathname.startsWith('/reservar') ||
      location.pathname.startsWith('/domo-del-pululahua')
    ) {
      return { label: t('authEntry.whatsappBookings'), kind: 'external', value: STUDIO_WHATSAPP_URL };
    }
    if (location.pathname.startsWith('/fans')) {
      return { label: t('authEntry.viewReleases'), kind: 'route', value: '/records' };
    }
    if (location.pathname.startsWith('/records')) {
      return { label: t('authEntry.bookStudio'), kind: 'route', value: '/reservar' };
    }
    if (location.pathname.startsWith('/marketplace')) {
      return { label: t('authEntry.help'), kind: 'route', value: '/feedback' };
    }
    if (/^\/(?:social\/)?eventos\/[1-9]\d{0,18}$/.test(location.pathname)) {
      const params = new URLSearchParams(contextualLoginPath.split('?')[1]);
      params.set('signup', '1');
      return { label: t('authEntry.createAccount'), kind: 'route', value: `/login?${params.toString()}` };
    }
    return { label: t('authEntry.createAccount'), kind: 'route', value: '/login?signup=1&redirect=/fans' };
  }, [contextualLoginPath, location.pathname, t]);
  const footerSecondaryAction = useMemo<FooterAction>(() => {
    if (location.pathname.startsWith('/reservar')) {
      return { label: t('authEntry.signInAutofill'), kind: 'route', value: contextualLoginPath };
    }
    if (location.pathname.startsWith('/domo-del-pululahua')) {
      return { label: t('authEntry.bookStudio'), kind: 'route', value: '/reservar' };
    }
    if (location.pathname.startsWith('/fans')) {
      return { label: t('authEntry.bookStudio'), kind: 'route', value: '/reservar' };
    }
    if (location.pathname.startsWith('/records')) {
      return { label: t('authEntry.openCommunity'), kind: 'route', value: '/fans' };
    }
    if (location.pathname.startsWith('/marketplace')) {
      return { label: t('authEntry.bookStudio'), kind: 'route', value: '/reservar' };
    }
    return { label: 'WhatsApp', kind: 'external', value: STUDIO_WHATSAPP_URL };
  }, [contextualLoginPath, location.pathname, t]);

  // A signed-in visitor has no use for actions that only lead to the login page.
  const hideFooterAction = (action: FooterAction) =>
    action.kind === 'route' && (focusedPurchase || (Boolean(session) && action.value.startsWith('/login')));

  useEffect(() => {
    const referrer = typeof document === 'undefined' ? '' : document.referrer;
    if (hasInstagramTrafficSignal({ search: location.search, referrer })) {
      rememberInstagramTraffic();
      setShowInstagramEntryLinks(true);
      return;
    }
    setShowInstagramEntryLinks(readStoredInstagramTraffic());
  }, [location.search]);

  return (
    <Box sx={{
      minHeight: '100vh',
      bgcolor: 'background.default',
      // Long words and translated labels must remain readable when the user
      // enlarges browser text; clipping the page would hide those controls.
      overflowWrap: 'anywhere',
      '& .MuiButton-root': { whiteSpace: 'normal' },
      '& .MuiChip-root': { maxWidth: '100%', height: 'auto', minHeight: 32 },
      '& .MuiChip-label': { whiteSpace: 'normal', py: 0.5 },
    }}>
      <Box
        component="a"
        href="#main-content"
        sx={{
          position: 'fixed',
          top: 8,
          left: 8,
          zIndex: (theme) => theme.zIndex.tooltip + 1,
          px: 2,
          py: 1,
          borderRadius: 1,
          bgcolor: 'background.paper',
          color: 'text.primary',
          transform: 'translateY(-150%)',
          transition: 'transform 0.15s ease',
          '&:focus': { transform: 'translateY(0)' },
        }}
      >
        {t('authEntry.skipContent')}
      </Box>
      {showHeader && (
        <Box
          component="header"
          data-navigation-sticky-header={stickyHeader ? 'true' : undefined}
          sx={{
            borderBottom: '1px solid',
            borderColor: 'divider',
            bgcolor: 'background.paper',
            py: 1.5,
            ...(stickyHeader
              ? { position: 'sticky', top: 'env(safe-area-inset-top, 0px)', zIndex: (theme) => theme.zIndex.appBar }
              : {}),
          }}
        >
          <Container maxWidth="xl">
            <Stack direction="row" alignItems="center" justifyContent="space-between" spacing={2} useFlexGap sx={{ flexWrap: 'wrap', rowGap: { xs: 0.5, md: 2 } }}>
              <Stack direction="row" alignItems="center" spacing={2} sx={{ minWidth: 0 }}>
                {session && (
                  <Tooltip title={t('authEntry.featureMenu')}>
                    <IconButton
                      aria-label={t('authEntry.featureMenu')}
                      aria-haspopup="dialog"
                      aria-expanded={featureMenuOpen}
                      onClick={() => setFeatureMenuOpen(true)}
                      sx={{ minWidth: 44, minHeight: 44 }}
                    ><MenuIcon /></IconButton>
                  </Tooltip>
                )}
                <Box
                  component={RouterLink}
                  to="/tdf"
                  sx={{ display: 'inline-flex', alignItems: 'center' }}
                  aria-label={t('authEntry.goTdf')}
                >
                  <BrandLogo
                    variant="wordmark"
                    size={42}
                    sx={{
                      height: { xs: 28, sm: 36, md: 42 },
                      filter: (theme) =>
                        theme.palette.mode === 'dark' ? 'brightness(0) invert(1)' : 'none',
                    }}
                  />
                </Box>
              </Stack>
              {!focusedPurchase && <Stack
                component="nav"
                aria-label={t('authEntry.mainNavigation')}
                direction="row"
                spacing={0.5}
                useFlexGap
                sx={{
                  flexWrap: 'wrap',
                  // Below md the links take their own row under the logo; from md up they sit beside it.
                  order: { xs: 3, md: 0 },
                  flexBasis: { xs: '100%', md: 0 },
                  flexGrow: { md: 1 },
                  minWidth: 0,
                }}
              >
                {PUBLIC_NAV_ITEMS.filter((item) => isHeaderRowPath(item.to)).map((item) => (
                  <Button
                    key={item.to}
                    component={RouterLink}
                    {...navItemProps(item)}
                    aria-current={isActiveNavItem(item.to) ? 'page' : undefined}
                    sx={{
                      display: { xs: isPhoneHeaderPath(item.to) ? 'inline-flex' : 'none', sm: 'inline-flex' },
                      // ButtonBase removes the outline, which left these links without a keyboard focus ring.
                      '&.Mui-focusVisible, &:focus-visible': { outline: '3px solid', outlineColor: 'primary.main', outlineOffset: 2 },
                      textTransform: 'none',
                      color: isActiveNavItem(item.to) ? 'text.primary' : 'text.secondary',
                      bgcolor: isActiveNavItem(item.to) ? 'action.selected' : 'transparent',
                      borderColor: isActiveNavItem(item.to) ? 'divider' : 'transparent',
                      borderWidth: 1,
                      borderStyle: 'solid',
                      fontWeight: isActiveNavItem(item.to) ? 700 : 500,
                      '&:hover': {
                        bgcolor: isActiveNavItem(item.to) ? 'action.selected' : 'action.hover',
                      },
                    }}
                  >
                    {t(item.label)}
                  </Button>
                ))}
              </Stack>}
              <Stack direction="row" alignItems="center" spacing={{ xs: 1, sm: 1.5 }} sx={{ maxWidth: '100%', minWidth: 0 }}>
                {!focusedPurchase && <MarketplaceCartButton />}
                {!focusedPurchase && <IconButton component={RouterLink} to="/buscar" aria-label={t('authEntry.search')} sx={{ minWidth: 44, minHeight: 44 }}><SearchIcon /></IconButton>}
                {!focusedPurchase && <PeopleSearchButton />}
                {session ? (
                  <>
                    <Suspense fallback={null}>
                      <NotificationBell />
                    </Suspense>
                    <SessionMenu />
                  </>
                ) : showLoginButton && (
                  <Button
                    variant="contained"
                    component={RouterLink}
                    to={contextualLoginPath}
                    sx={{ textTransform: 'none' }}
                  >
                    {t('authEntry.enter')}
                  </Button>
                )}
                <Tooltip title={t('authEntry.more')}>
                  <IconButton
                    aria-label={t('authEntry.more')}
                    onClick={(e) => setMenuAnchor(e.currentTarget)}
                    sx={{ color: 'text.secondary' }}
                  >
                    <MoreVertIcon />
                  </IconButton>
                </Tooltip>
                <Menu
                  anchorEl={menuAnchor}
                  open={open}
                  onClose={() => setMenuAnchor(null)}
                  anchorOrigin={{ vertical: 'bottom', horizontal: 'right' }}
                  transformOrigin={{ vertical: 'top', horizontal: 'right' }}
                >
                  {/* From md up the header row already shows the primary items and the search icon. */}
                  {PUBLIC_NAV_ITEMS.map((item) => (
                    <MenuItem
                      key={item.to}
                      component={RouterLink}
                      to={navItemProps(item).to}
                      onClick={() => { navItemProps(item).onClick?.(); setMenuAnchor(null); }}
                      sx={{ display: focusedPurchase || !(isHeaderRowPath(item.to) || item.to === '/buscar') ? undefined : { xs: isPhoneHeaderPath(item.to) ? 'none' : undefined, sm: isHeaderRowPath(item.to) ? 'none' : undefined, md: 'none' } }}
                    >
                      {t(item.label)}
                    </MenuItem>
                  ))}
                  <MenuItem component={RouterLink} to="/mis-entradas" onClick={() => setMenuAnchor(null)}>
                    {t('authEntry.myTickets')}
                  </MenuItem>
                  <MenuItem component={RouterLink} to="/donar" onClick={() => setMenuAnchor(null)}>
                    {t('authEntry.donate')}
                  </MenuItem>
                  <MenuItem component={RouterLink} to="/feedback" onClick={() => setMenuAnchor(null)}>
                    {t('authEntry.sendFeedback')}
                  </MenuItem>
                  {themeMode && <Divider component="li" />}
                  {themeMode && <ListSubheader id="public-appearance-label" sx={{ lineHeight: '32px', bgcolor: 'transparent' }}>{t('authEntry.appearance')}</ListSubheader>}
                  {themeMode?.options.map((option) => (
                    <MenuItem
                      key={option.id}
                      role="menuitemradio"
                      aria-checked={themeMode.preferenceId === option.id}
                      selected={themeMode.preferenceId === option.id}
                      onClick={() => themeMode.setModeById(option.id)}
                    >
                      {option.label}
                    </MenuItem>
                  ))}
                </Menu>
              </Stack>
            </Stack>
          </Container>
        </Box>
      )}
      {session && featureMenuOpen && (
        <Drawer
          anchor="left"
          open
          onClose={() => setFeatureMenuOpen(false)}
          PaperProps={{
            role: 'dialog', 'aria-modal': true, 'aria-label': t('authEntry.featureMenu'),
            // The mobile sidebar is fixed-position and does not size its parent.
            sx: { width: { xs: 260, md: 240 }, overflow: 'hidden' },
          }}
        >
          <IconButton
            aria-label={t('authEntry.closeFeatureMenu')}
            onClick={() => setFeatureMenuOpen(false)}
            sx={{ position: 'absolute', top: 4, right: 4, zIndex: (theme) => theme.zIndex.drawer + 1, minWidth: 44, minHeight: 44 }}
          ><CloseIcon /></IconButton>
          <Suspense fallback={<CircularProgress aria-label={t('authEntry.featureMenu')} sx={{ m: 4 }} />}>
            <FeatureMenu open onNavigate={() => setFeatureMenuOpen(false)} />
          </Suspense>
        </Drawer>
      )}
      <OfflineBanner />
      <Container
        component="main"
        id="main-content"
        tabIndex={-1}
        maxWidth="xl"
        sx={{
          py: { xs: showHeader ? 2 : 3, md: showHeader ? 4 : 5 },
          minWidth: 0,
          outline: 'none',
          // Most pages arrive as a short loading state and then grow. A main that always fills the
          // first screen keeps the footer from being drawn there and then thrown down the page.
          minHeight: '100vh',
        }}
      >
        <PublicShellQuietContext.Provider value={reportDeadEnd}>
        {location.pathname !== '/cuenta/eliminar' && !noPromotion && <SignupMobileInvitation />}
        {showInstagramEntryLinks && !focusedPurchase && <InstagramEntryLinks />}
        {!['/login', '/reset', '/cuenta/eliminar'].includes(location.pathname) && !location.pathname.includes('/orden/') && !focusedPurchase && <UpcomingEventsCarousel />}
        {children}
        </PublicShellQuietContext.Provider>
        {!signupInvitation && !noPromotion && landingMobilePromo && <MobilePromo surface={location.pathname === '/tdf' ? 'tdf_landing' : (location.pathname === '/fans' || location.pathname === '/comunidad') ? 'community' : session ? 'authenticated_home' : 'homepage'} />}
        {!signupInvitation && !noPromotion && profileRoute && <MobilePromo surface="profile" />}
        {!signupInvitation && !noPromotion && bannerMobilePromo && <MobilePromo surface="mobile_banner" banner />}
      </Container>
      <Box
        component="footer"
        sx={{
          borderTop: '1px solid',
          borderColor: 'divider',
          bgcolor: 'background.paper',
          py: 3,
        }}
      >
        <Container maxWidth="xl">
          {/* One invitation per page (audit decision D3): the footer link stands in only where the page
              shows no invitation of its own, and on phones the dismissable banner already covers it. */}
          {!['/app', '/cuenta/eliminar'].includes(location.pathname) && !noPromotion && !pageMobilePromo && (
            <MobilePromo surface="footer" compact desktopOnly={bannerMobilePromo} />
          )}
          <Stack
            direction={{ xs: 'column', xl: 'row' }}
            spacing={3}
            alignItems={{ xs: 'flex-start', xl: 'center' }}
            justifyContent="space-between"
          >
            <Stack spacing={1} sx={{ maxWidth: 460 }}>
              <Typography variant="subtitle2" color="text.primary" sx={{ letterSpacing: 0.2 }}>
                TDF Records
              </Typography>
              <Typography variant="body2" color="text.secondary">
                {t('authEntry.footerHelp')}
              </Typography>
              <Stack direction="row" spacing={1} flexWrap="wrap" useFlexGap>
                {hideFooterAction(footerPrimaryAction) ? null : footerPrimaryAction.kind === 'external' ? (
                  <Button
                    size="small"
                    variant="contained"
                    component="a"
                    href={footerPrimaryAction.value}
                    target="_blank"
                    rel="noreferrer"
                    sx={{ textTransform: 'none', boxShadow: 'none' }}
                  >
                    {footerPrimaryAction.label}
                  </Button>
                ) : (
                  <Button
                    size="small"
                    variant="contained"
                    component={RouterLink}
                    to={footerPrimaryAction.value}
                    sx={{ textTransform: 'none', boxShadow: 'none' }}
                  >
                    {footerPrimaryAction.label}
                  </Button>
                )}
                {hideFooterAction(footerSecondaryAction) ? null : footerSecondaryAction.kind === 'external' ? (
                  <Button
                    size="small"
                    variant="outlined"
                    component="a"
                    href={footerSecondaryAction.value}
                    target="_blank"
                    rel="noreferrer"
                    sx={{ textTransform: 'none' }}
                  >
                    {footerSecondaryAction.label}
                  </Button>
                ) : (
                  <Button
                    size="small"
                    variant="outlined"
                    component={RouterLink}
                    to={footerSecondaryAction.value}
                    sx={{ textTransform: 'none' }}
                  >
                    {footerSecondaryAction.label}
                  </Button>
                )}
              </Stack>
            </Stack>
            <Button
              size="small"
              component={RouterLink}
              to="/whatsapp/consentimiento"
              sx={{ textTransform: 'none', color: 'text.secondary', px: 1.5 }}
            >
              {t('authEntry.whatsappPreferences')}
            </Button>
            {showLoginButton && !session && !focusedPurchase && (
              <Stack direction="row" spacing={2} flexWrap="wrap" useFlexGap>
                <Button
                  size="small"
                  component={RouterLink}
                  to={contextualLoginPath}
                  variant="outlined"
                  sx={{ textTransform: 'none' }}
                >
                  {t('authEntry.loginLink')}
                </Button>
              </Stack>
            )}
          </Stack>
          <Divider sx={{ my: 2 }} />
          <Stack
            direction={{ xs: 'column', md: 'row' }}
            spacing={{ xs: 1, md: 3 }}
            justifyContent="space-between"
            data-testid="public-legal-footer"
          >
            <Typography variant="body2" color="text.secondary">
              TDF Records · Félix Oralabal N45-55, Quito, Ecuador ·{' '}
              <Link href={`mailto:${CONTACT_EMAIL}`} color="inherit">{CONTACT_EMAIL}</Link>
              {' · '}
              <Link href={CONTACT_WHATSAPP_URL} target="_blank" rel="noreferrer" color="inherit">WhatsApp +593 98 475 5301</Link>
            </Typography>
            <Stack direction="row" columnGap={2} rowGap={0.5} flexWrap="wrap">
              {/* Static pages (tdf-hq-ui/public), readable without JavaScript; payment processors look for them on every page. */}
              <Link href="/terminos-y-condiciones.html" variant="body2" color="text.secondary">{t('authEntry.legalTerms')}</Link>
              <Link href="/politica-de-privacidad.html" variant="body2" color="text.secondary">{t('authEntry.legalPrivacy')}</Link>
              <Link href="/contacto.html" variant="body2" color="text.secondary">{t('authEntry.legalContact')}</Link>
            </Stack>
          </Stack>
        </Container>
      </Box>
    </Box>
  );
}
