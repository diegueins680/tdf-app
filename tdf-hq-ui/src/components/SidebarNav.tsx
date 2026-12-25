import { Component, useEffect, useMemo, useRef, useState, useCallback } from 'react';
import {
  Badge,
  Box,
  Collapse,
  IconButton,
  List,
  ListItemButton,
  ListItemText,
  Stack,
  Typography,
  TextField,
  InputAdornment,
} from '@mui/material';
import ExpandLessIcon from '@mui/icons-material/ExpandLess';
import ExpandMoreIcon from '@mui/icons-material/ExpandMore';
import FiberManualRecordIcon from '@mui/icons-material/FiberManualRecord';
import SearchIcon from '@mui/icons-material/Search';
import ClearIcon from '@mui/icons-material/Clear';
import AutoAwesomeOutlinedIcon from '@mui/icons-material/AutoAwesomeOutlined';
import PeopleAltOutlinedIcon from '@mui/icons-material/PeopleAltOutlined';
import AlbumOutlinedIcon from '@mui/icons-material/AlbumOutlined';
import Inventory2OutlinedIcon from '@mui/icons-material/Inventory2Outlined';
import AdminPanelSettingsOutlinedIcon from '@mui/icons-material/AdminPanelSettingsOutlined';
import BuildOutlinedIcon from '@mui/icons-material/BuildOutlined';
import HelpOutlineOutlinedIcon from '@mui/icons-material/HelpOutlineOutlined';
import type { ErrorInfo, KeyboardEvent as ReactKeyboardEvent, ReactNode } from 'react';
import { Link as RouterLink, useLocation } from 'react-router-dom';
import { useNavigate } from 'react-router-dom';
import { useSession } from '../session/SessionContext';
import { useChatUnreadCount } from '../hooks/useChatUnreadCount';
import { useMerchSellerAccess } from '../hooks/useMerchSellerAccess';
import {
  canAccessPath,
} from '../utils/accessControl';
import { COURSE_REGISTRATIONS_NAV_LABEL } from '../utils/navigationLabels';
import { BOTTOM_DOCK_OFFSET } from '../utils/bottomDock';
import { featureGroups, standaloneMenuFeatures } from '../utils/featureRegistry';
import { defaultMenuGroups, withSellerStoreEntry } from './sidebarMenuRules';

export interface NavItem {
  label: string;
  path: string;
  /** Registered with globalMenu:false: reachable through the menu search, not listed by default. */
  searchOnly?: boolean;
  /** Set on the one entry that stands for a family of pages: every member's path. */
  familyPaths?: string[];
}

export interface NavGroup {
  title: string;
  items: NavItem[];
  icon?: ReactNode;
}

type NavGroupView = NavGroup;
type NavShortcutItem = NavItem & { group: string };
type PositivePixelDimension = number;
type PositiveSafeInteger = number;

interface SidebarNavIconLayoutContract {
  readonly baseGridUnitPx: PositivePixelDimension;
  readonly groupHeaderIconGridUnits: number;
  readonly groupHeaderIconSizePx: PositivePixelDimension;
}

interface UnreadBadgeDisplayContract {
  readonly maxExactCount: PositiveSafeInteger;
  readonly overflowLabel: string;
}

interface HighlightedLabelStyleContract {
  readonly matchFontWeight: PositiveSafeInteger;
}

const QUICK_RECENTS_KEY = 'tdf-quick-nav-recents';
const MAX_SHORTCUT_RECENTS = 6;
const UNREAD_BADGE_MAX_EXACT_COUNT = 99;
const SEARCH_MATCH_FONT_WEIGHT = 700;
export const SIDEBAR_NAV_NO_RESULTS_BOUNDARY_NAME = 'sidebar-nav-no-results';

// Invariant: top-level group icons stay compact enough to align with caption
// headers without increasing the sidebar row height.
export const SIDEBAR_NAV_ICON_LAYOUT = {
  baseGridUnitPx: 4,
  groupHeaderIconGridUnits: 4,
  get groupHeaderIconSizePx() {
    return this.baseGridUnitPx * this.groupHeaderIconGridUnits;
  },
} as const satisfies SidebarNavIconLayoutContract;

// Invariant: unread badges display exact values until the UI's compact badge
// width would become unstable, then switch to a fixed overflow label.
export const SIDEBAR_NAV_UNREAD_BADGE_DISPLAY = {
  maxExactCount: UNREAD_BADGE_MAX_EXACT_COUNT,
  overflowLabel: `${UNREAD_BADGE_MAX_EXACT_COUNT}+`,
} as const satisfies UnreadBadgeDisplayContract;

// Invariant: search-highlight emphasis uses one named weight so visual drift is
// detectable in tests instead of being hidden in inline sx literals.
export const SIDEBAR_NAV_HIGHLIGHTED_LABEL_STYLE = {
  matchFontWeight: SEARCH_MATCH_FONT_WEIGHT,
} as const satisfies HighlightedLabelStyleContract;

function assertPositivePixelDimension(value: PositivePixelDimension, label: string): void {
  if (!Number.isFinite(value) || !(value > 0)) {
    throw new Error(`${label} must be a positive finite pixel value.`);
  }
}

function assertPositiveUnitCount(value: number, label: string): void {
  if (!Number.isSafeInteger(value) || !(value > 0)) {
    throw new Error(`${label} must be a positive safe integer.`);
  }
}

assertPositivePixelDimension(
  SIDEBAR_NAV_ICON_LAYOUT.baseGridUnitPx,
  'Sidebar nav base grid unit',
);
assertPositiveUnitCount(
  SIDEBAR_NAV_ICON_LAYOUT.groupHeaderIconGridUnits,
  'Sidebar nav group header icon grid units',
);
assertPositivePixelDimension(
  SIDEBAR_NAV_ICON_LAYOUT.groupHeaderIconSizePx,
  'Sidebar nav group header icon size',
);
assertPositiveUnitCount(
  SIDEBAR_NAV_UNREAD_BADGE_DISPLAY.maxExactCount,
  'Sidebar nav unread badge exact-count limit',
);
assertPositiveUnitCount(
  SIDEBAR_NAV_HIGHLIGHTED_LABEL_STYLE.matchFontWeight,
  'Sidebar nav highlighted-label font weight',
);

const GROUP_HEADER_ICON_SX = {
  fontSize: SIDEBAR_NAV_ICON_LAYOUT.groupHeaderIconSizePx,
} as const;

export const NAV_GROUPS: NavGroup[] = [
  {
    title: 'CREAR',
    icon: <AutoAwesomeOutlinedIcon sx={GROUP_HEADER_ICON_SX} />,
    items: [
      { label: 'Inicio', path: '/inicio' },
      { label: 'Crear perfil de artista', path: '/artista/crear' },
      { label: 'Nuevo evento', path: '/social/eventos/nuevo' },
      { label: 'Calendario', path: '/estudio/calendario' },
      { label: 'Salas y recursos', path: '/estudio/salas' },
      { label: 'Órdenes estudio', path: '/estudio/ordenes' },
      { label: 'Servicios', path: '/estudio/servicios' },
      { label: 'Pipelines', path: '/estudio/pipelines' },
      { label: 'Sesiones en vivo', path: '/estudio/live-sessions' },
      { label: 'Campaña Domo', path: '/estudio/campanas/tdf-sessions-domo' },
      { label: 'Reportes', path: '/estudio/reportes' },
      { label: 'Profesores', path: '/escuela/profesores' },
      { label: 'Clases', path: '/escuela/clases' },
      { label: 'Clases de prueba', path: '/escuela/trial-lessons' },
      { label: 'Solicitudes de prueba', path: '/escuela/trial-queue' },
      { label: 'Portal del profesor', path: '/mi-profesor' },
      { label: 'Panel de pasantes', path: '/practicas' },
      { label: 'Reportes de pruebas', path: '/feedback/interno' },
    ],
  },
  {
    title: 'GENTE',
    icon: <PeopleAltOutlinedIcon sx={GROUP_HEADER_ICON_SX} />,
    items: [
      { label: 'Comunidad', path: '/fans' },
      { label: 'Mi perfil de artista', path: '/mi-artista' },
      { label: 'Tienda', path: '/marketplace' },
      { label: 'Lanzamientos públicos', path: '/records' },
      { label: 'Producciones musicales', path: '/producciones' },
      { label: 'Reservar estudio', path: '/reservar' },
      { label: 'Agenda de pruebas', path: '/trials' },
      { label: 'Registro live sessions', path: '/live-sessions/registro' },
      { label: 'Donaciones', path: '/donar' },
      { label: 'Domo Pululahua', path: '/domo-del-pululahua' },
      { label: 'Conexiones', path: '/social' },
      { label: 'Instagram', path: '/social/instagram' },
      { label: 'Chat', path: '/chat' },
      { label: 'Inbox social', path: '/social/inbox' },
      { label: 'Eventos', path: '/social/eventos' },
      { label: 'Eventos descubiertos', path: '/social/eventos-descubiertos' },
      { label: 'Contactos', path: '/crm/contactos' },
      { label: 'Empresas', path: '/crm/empresas' },
      { label: 'Leads', path: '/crm/leads' },
    ],
  },
  {
    title: 'SELLO',
    icon: <AlbumOutlinedIcon sx={GROUP_HEADER_ICON_SX} />,
    items: [
      { label: 'Artistas', path: '/label/artistas' },
      { label: 'Proyectos', path: '/label/proyectos' },
      { label: 'Lanzamientos', path: '/label/releases' },
      { label: 'Nuevo lanzamiento', path: '/label/releases/nuevo' },
      { label: 'Activos', path: '/label/assets' },
      { label: 'Pistas', path: '/label/tracks' },
    ],
  },
  {
    title: 'OPERAR',
    icon: <Inventory2OutlinedIcon sx={GROUP_HEADER_ICON_SX} />,
    items: [
      { label: 'Inventario', path: '/operacion/inventario' },
      { label: 'Órdenes tienda', path: '/operacion/ordenes-marketplace' },
      { label: 'Reservas equipo', path: '/operacion/reservas-equipo' },
      { label: 'Pagos', path: '/finanzas/pagos' },
      { label: 'Creador de reportes', path: '/finanzas/creador-reporte-cuenta' },
      { label: 'Reporte Esteban', path: '/finanzas/reporte-esteban-munoz' },
      { label: 'Reporte David', path: '/finanzas/reporte-david-celaya' },
      { label: 'Reporte Emanuele', path: '/finanzas/creador-reporte-cuenta?reporte=emanuele-pilo-pais' },
    ],
  },
  {
    title: 'ADMIN',
    icon: <AdminPanelSettingsOutlinedIcon sx={GROUP_HEADER_ICON_SX} />,
    items: [
      { label: 'Solicitudes de acceso', path: '/solicitudes-acceso/revision' },
      { label: COURSE_REGISTRATIONS_NAV_LABEL, path: '/configuracion/inscripciones-curso' },
      { label: 'Cursos', path: '/configuracion/cursos' },
      { label: 'Actividad', path: '/configuracion/actividad' },
      { label: 'Logs', path: '/configuracion/logs' },
      { label: 'Estado sistema', path: '/configuracion/estado' },
      { label: 'Diagnósticos', path: '/admin/diagnosticos' },
      { label: 'Eventos de pago', path: '/admin/commerce/provider-events' },
      { label: 'Brain y RAG', path: '/configuracion/brain' },
      { label: 'Usuarios admin', path: '/configuracion/usuarios-admin' },
      { label: 'Catálogos', path: '/configuracion/catalogos' },
      { label: 'Roles y permisos', path: '/configuracion/roles-permisos' },
      { label: 'Calendario Google', path: '/configuracion/integraciones/calendario' },
      { label: 'CMS', path: '/configuracion/cms' },
      { label: 'Campañas automáticas', path: '/configuracion/campanas-automaticas' },
      { label: 'Fuentes de videos', path: '/configuracion/fuentes-videos' },
      { label: 'Fuentes de eventos', path: '/configuracion/fuentes-eventos' },
      { label: 'WhatsApp consentimiento', path: '/configuracion/whatsapp-consentimiento' },
      { label: 'Opciones UX', path: '/configuracion/opciones-ux' },
      { label: 'Preferencias', path: '/configuracion/preferencias' },
    ],
  },
  {
    title: 'HERRAMIENTAS',
    icon: <BuildOutlinedIcon sx={GROUP_HEADER_ICON_SX} />,
    items: [
      { label: 'Asistente de TDF', path: '/herramientas/chatkit' },
      { label: 'Agente Tidal', path: '/herramientas/tidal-agent' },
      { label: 'Creador musical', path: '/herramientas/creador-musical' },
      { label: 'Token API', path: '/herramientas/token-admin' },
    ],
  },
  {
    title: 'AYUDA',
    icon: <HelpOutlineOutlinedIcon sx={GROUP_HEADER_ICON_SX} />,
    items: [
      { label: 'Manual', path: '/manual' },
      { label: 'Documentación', path: '/docs' },
      { label: 'Acerca de', path: '/acerca' },
      { label: 'Seguridad', path: '/seguridad' },
      { label: 'Sugerencias', path: '/feedback' },
      { label: 'Mis solicitudes de acceso', path: '/solicitudes-acceso' },
    ],
  },
];

// The registry supplies missing destinations so adding a feature cannot leave
// it reachable only by a pasted URL. Keep curated labels/order and one link per
// path. Access, module and rollout checks are applied below for each viewer.
// Features registered with globalMenu:false stay findable through the menu
// search but are not listed by default.
const menuPaths = new Set(NAV_GROUPS.flatMap((group) => group.items.map((item) => item.path)));
for (const feature of standaloneMenuFeatures) {
  if (!feature.webRoute || menuPaths.has(feature.webRoute)) continue;
  const title = featureGroups.find((group) => group.id === feature.navigationGroup)?.labelEs;
  const group = NAV_GROUPS.find((candidate) => candidate.title === title);
  if (!group) throw new Error(`Feature ${feature.id} has no sidebar group`);
  group.items.push({ label: feature.label.es, path: feature.webRoute, ...(feature.globalMenu ? {} : { searchOnly: true }) });
  menuPaths.add(feature.webRoute);
}

interface SidebarNavProps {
  open: boolean;
  onNavigate?: () => void;
}

const readStoredPathList = (storageKey: string): string[] => {
  if (typeof window === 'undefined') return [];
  try {
    const raw = window.localStorage.getItem(storageKey);
    if (!raw) return [];
    const parsed = JSON.parse(raw) as unknown;
    if (!Array.isArray(parsed)) return [];
    return parsed.filter((value): value is string => typeof value === 'string' && value.trim().length > 0);
  } catch {
    return [];
  }
};

const isRouteActive = (currentPath: string, itemPath: string) =>
  currentPath === itemPath || currentPath.startsWith(`${itemPath}/`);

const chatBadgeCountForPath = (path: string, unreadCount: number) => (path === '/chat' ? unreadCount : 0);

/**
 * @precondition caller has already suppressed non-positive counts.
 * @postcondition returns an exact number up to maxExactCount and the fixed
 * overflow label for all larger counts.
 */
export const formatUnreadBadgeContent = (
  count: number,
): number | typeof SIDEBAR_NAV_UNREAD_BADGE_DISPLAY.overflowLabel =>
  count > SIDEBAR_NAV_UNREAD_BADGE_DISPLAY.maxExactCount
    ? SIDEBAR_NAV_UNREAD_BADGE_DISPLAY.overflowLabel
    : count;

interface SidebarFrameProps {
  open: boolean;
  children: ReactNode;
}

function SidebarFrame(props: SidebarFrameProps) {
  const { open, children } = props;

  return (
    <Box
      component="nav"
      id="app-sidebar"
      aria-label="Navegación de la aplicación"
      sx={{
        width: open ? { xs: 260, md: 240 } : 0,
        transition: 'width 0.25s ease',
        bgcolor: 'background.paper',
        color: 'text.primary',
        borderRight: '1px solid',
        borderColor: 'divider',
        overflowX: 'hidden',
        overflowY: 'hidden',
        display: { xs: open ? 'flex' : 'none', lg: 'flex' },
        position: { xs: 'fixed', lg: 'sticky' },
        zIndex: 1200,
        height: '100%',
        maxHeight: '100dvh',
        pb: `max(${BOTTOM_DOCK_OFFSET}, env(safe-area-inset-bottom, 0px))`,
        top: 0,
        left: 0,
        flexShrink: 0,
        flexDirection: 'column',
      }}
    >
      {open ? children : null}
    </Box>
  );
}

interface SidebarSearchProps {
  filter: string;
  searchRef: { current: HTMLInputElement | null };
  onChange: (value: string) => void;
  onKeyDown: (event: ReactKeyboardEvent) => void;
}

function SidebarSearch(props: SidebarSearchProps) {
  const { filter, searchRef, onChange, onKeyDown } = props;

  return (
    <Stack spacing={2} sx={{ px: 2.5, pt: 3, pb: 2, flexShrink: 0 }}>
      <Typography variant="overline" sx={{ color: 'text.secondary', letterSpacing: 2 }}>
        MENÚ
      </Typography>
      <TextField
        value={filter}
        onChange={(event) => onChange(event.target.value)}
        inputRef={searchRef}
        onKeyDown={onKeyDown}
        size="small"
        placeholder="Buscar sección (/)"
        fullWidth
        inputProps={{ 'aria-label': 'Buscar sección' }}
        InputProps={{
          startAdornment: (
            <InputAdornment position="start">
              <SearchIcon sx={{ color: 'text.disabled', fontSize: 18 }} />
            </InputAdornment>
          ),
          endAdornment: filter ? (
            <InputAdornment position="end">
              <IconButton
                tabIndex={0}
                onClick={() => {
                  onChange('');
                  searchRef.current?.focus();
                }}
                size="small"
                aria-label="Limpiar búsqueda"
                sx={{ color: 'text.secondary' }}
              >
                <ClearIcon fontSize="small" />
              </IconButton>
            </InputAdornment>
          ) : null,
          sx: {
            bgcolor: 'action.hover',
            borderRadius: 2,
            '& .MuiOutlinedInput-notchedOutline': { border: 'none' },
            '&:hover .MuiOutlinedInput-notchedOutline': { border: 'none' },
            '&.Mui-focused .MuiOutlinedInput-notchedOutline': { border: 'none' },
          },
        }}
      />
    </Stack>
  );
}

interface SectionCaptionProps {
  label: string;
  icon?: ReactNode;
}

function SectionCaption(props: SectionCaptionProps) {
  const { label, icon } = props;

  return (
    <Stack direction="row" alignItems="center" spacing={1} sx={{ minWidth: 0, color: 'text.secondary' }}>
      {icon ? (
        <Box component="span" aria-hidden="true" sx={{ display: 'inline-flex' }}>
          {icon}
        </Box>
      ) : null}
      <Typography variant="overline" sx={{ color: 'text.secondary', letterSpacing: 1 }}>
        {label}
      </Typography>
    </Stack>
  );
}

interface UnreadBadgeProps {
  count: number;
  children: ReactNode;
}

function UnreadBadge(props: UnreadBadgeProps) {
  const { count, children } = props;
  if (count <= 0) return <>{children}</>;

  return (
    <Badge
      color="error"
      badgeContent={formatUnreadBadgeContent(count)}
      sx={{ '& .MuiBadge-badge': { fontSize: 11, height: 18, minWidth: 18 } }}
    >
      <span>{children}</span>
    </Badge>
  );
}

interface HighlightedLabelProps {
  label: string;
  searchQuery: string;
}

function HighlightedLabel(props: HighlightedLabelProps) {
  const { label, searchQuery } = props;
  const matchIndex = searchQuery ? label.toLowerCase().indexOf(searchQuery.toLowerCase()) : -1;
  if (matchIndex === -1) return <>{label}</>;

  const before = label.slice(0, matchIndex);
  const match = label.slice(matchIndex, matchIndex + searchQuery.length);
  const after = label.slice(matchIndex + searchQuery.length);

  return (
    <span>
      {before}
      <Box component="span" sx={{ color: 'primary.main', fontWeight: SIDEBAR_NAV_HIGHLIGHTED_LABEL_STYLE.matchFontWeight }}>
        {match}
      </Box>
      {after}
    </span>
  );
}

interface ShortcutSectionProps {
  items: NavShortcutItem[];
  activePath: string;
  chatUnreadCount: number;
  onVisit: (path: string) => void;
}

function ShortcutSection(props: ShortcutSectionProps) {
  const { items, activePath, chatUnreadCount, onVisit } = props;
  if (items.length === 0) return null;

  return (
    <Box component="li" sx={{ pb: 1.5, listStyle: 'none' }}>
      <Stack sx={{ px: 1.5, py: 1 }}>
        <SectionCaption label="ATAJOS" />
      </Stack>
      <List disablePadding>
        {items.map((item, index) => (
          <ShortcutLink
            key={`shortcut-${item.path}`}
            item={item}
            isLast={index === items.length - 1}
            activePath={activePath}
            unreadCount={chatBadgeCountForPath(item.path, chatUnreadCount)}
            onVisit={onVisit}
          />
        ))}
      </List>
    </Box>
  );
}

interface ShortcutLinkProps {
  item: NavShortcutItem;
  isLast: boolean;
  activePath: string;
  unreadCount: number;
  onVisit: (path: string) => void;
}

function ShortcutLink(props: ShortcutLinkProps) {
  const { item, isLast, activePath, unreadCount, onVisit } = props;
  const isShortcutActive = isRouteActive(activePath, item.path);

  return (
    <ListItemButton
      tabIndex={0}
      onClick={(event) => {
        event.currentTarget.focus();
        onVisit(item.path);
      }}
      component={RouterLink}
      to={item.path}
      selected={isShortcutActive}
      aria-current={isShortcutActive ? 'page' : undefined}
      sx={{
        borderRadius: 1.5,
        mb: isLast ? 0 : 0.5,
        bgcolor: isShortcutActive ? 'action.selected' : 'transparent',
        color: isShortcutActive ? 'primary.main' : 'text.primary',
        '&:hover': { bgcolor: 'action.hover' },
      }}
    >
      <FiberManualRecordIcon sx={{ fontSize: 8, mr: 1.5, color: isShortcutActive ? 'primary.main' : 'text.disabled' }} />
      <ListItemText
        primary={(
          <UnreadBadge count={unreadCount}>
            {item.label}
          </UnreadBadge>
        )}
        secondary={`Reciente · ${item.group}`}
        primaryTypographyProps={{ fontSize: 13, fontWeight: 600 }}
        secondaryTypographyProps={{ fontSize: 11, color: 'text.secondary' }}
      />
    </ListItemButton>
  );
}

const SIDEBAR_NAV_NO_RESULTS_CONTENT = (
  <Typography variant="body2" sx={{ px: 2, py: 1.5, color: 'text.secondary' }}>
    Sin coincidencias.
  </Typography>
);

interface SidebarNavErrorBoundaryProps {
  boundaryName: typeof SIDEBAR_NAV_NO_RESULTS_BOUNDARY_NAME;
  children: ReactNode;
}

interface SidebarNavErrorBoundaryState {
  error: Error | null;
}

export class SidebarNavErrorBoundary extends Component<SidebarNavErrorBoundaryProps, SidebarNavErrorBoundaryState> {
  override state: SidebarNavErrorBoundaryState = { error: null };

  static getDerivedStateFromError(error: Error): SidebarNavErrorBoundaryState {
    return { error };
  }

  override componentDidCatch(error: Error, info: ErrorInfo) {
    console.error('Sidebar nav critical subtree failed', {
      boundaryName: this.props.boundaryName,
      error,
      componentStack: info.componentStack,
    });
  }

  override render() {
    if (!this.state.error) {
      return this.props.children;
    }

    return (
      <Typography role="status" variant="body2" sx={{ px: 2, py: 1.5, color: 'text.secondary' }}>
        No pudimos mostrar esta sección.
      </Typography>
    );
  }
}

interface NavGroupHeaderProps {
  group: NavGroupView;
  isExpanded: boolean;
  onToggle: (title: string) => void;
}

function NavGroupHeader(props: NavGroupHeaderProps) {
  const { group, isExpanded, onToggle } = props;
  const toggleLabel = isExpanded ? `Ocultar ${group.title}` : `Mostrar ${group.title}`;

  return (
    <Stack direction="row" alignItems="center" justifyContent="space-between" sx={{ px: 1.5, py: 1 }}>
      <SectionCaption label={group.title} icon={group.icon} />
      {group.items.length > 1 ? (
        <IconButton
          tabIndex={0}
          onClick={(event) => {
            event.currentTarget.focus();
            onToggle(group.title);
          }}
          size="small"
          aria-label={toggleLabel}
          aria-expanded={isExpanded}
          sx={{ color: 'text.secondary' }}
        >
          {isExpanded ? <ExpandLessIcon fontSize="small" /> : <ExpandMoreIcon fontSize="small" />}
        </IconButton>
      ) : null}
    </Stack>
  );
}

interface NavGroupSectionProps {
  activePath: string;
  chatUnreadCount: number;
  group: NavGroupView;
  highlightedPath: string | null;
  isExpanded: boolean;
  searchQuery: string;
  onToggle: (title: string) => void;
  onVisit: (path: string) => void;
}

function NavGroupSection(props: NavGroupSectionProps) {
  const {
    activePath,
    chatUnreadCount,
    group,
    highlightedPath,
    isExpanded,
    searchQuery,
    onToggle,
    onVisit,
  } = props;

  return (
    <Box component="li" sx={{ listStyle: 'none' }}>
      <NavGroupHeader group={group} isExpanded={isExpanded} onToggle={onToggle} />
      <Collapse in={isExpanded} timeout="auto" unmountOnExit>
        <List disablePadding>
          {group.items.map((item) => (
            <Box component="li" key={item.path} sx={{ listStyle: 'none' }}>
              <NavItemLink
                item={item}
                groupTitle={group.title}
                activePath={activePath}
                highlighted={highlightedPath === item.path}
                searchQuery={searchQuery}
                unreadCount={chatBadgeCountForPath(item.path, chatUnreadCount)}
                onVisit={onVisit}
              />
            </Box>
          ))}
        </List>
      </Collapse>
    </Box>
  );
}

interface NavItemLinkProps {
  activePath: string;
  groupTitle: string;
  highlighted: boolean;
  item: NavItem;
  searchQuery: string;
  unreadCount: number;
  onVisit: (path: string) => void;
}

function NavItemLink(props: NavItemLinkProps) {
  const { activePath, groupTitle, highlighted, item, searchQuery, unreadCount, onVisit } = props;
  const isNavItemActive = isRouteActive(activePath, item.path)
    || (item.familyPaths?.some((path) => isRouteActive(activePath, path)) ?? false);
  const selected = highlighted || (!searchQuery && isNavItemActive);

  return (
    <ListItemButton
      tabIndex={0}
      onClick={(event) => {
        event.currentTarget.focus();
        onVisit(item.path);
      }}
      component={RouterLink}
      to={item.path}
      selected={selected}
      aria-current={isNavItemActive ? 'page' : undefined}
      sx={{
        borderRadius: 1.5,
        mb: 0.5,
        color: isNavItemActive ? 'primary.main' : 'text.primary',
        bgcolor: highlighted ? 'action.hover' : isNavItemActive ? 'action.selected' : 'transparent',
        '&:hover': { bgcolor: 'action.hover' },
      }}
    >
      <FiberManualRecordIcon sx={{ fontSize: 8, mr: 1.5, color: isNavItemActive ? 'primary.main' : 'text.disabled' }} />
      <ListItemText
        primary={(
          <Box component="span" sx={{ minWidth: 0, overflow: 'hidden', textOverflow: 'ellipsis' }}>
            <UnreadBadge count={unreadCount}>
              <HighlightedLabel label={item.label} searchQuery={searchQuery} />
            </UnreadBadge>
          </Box>
        )}
        secondary={searchQuery ? groupTitle : undefined}
        primaryTypographyProps={{ fontSize: 13 }}
        secondaryTypographyProps={{ fontSize: 11, color: 'text.secondary' }}
      />
    </ListItemButton>
  );
}

export default function SidebarNav({ open, onNavigate }: SidebarNavProps) {
  const location = useLocation();
  const { session } = useSession();
  const navigate = useNavigate();
  const [filter, setFilter] = useState('');
  const [highlightIndex, setHighlightIndex] = useState(-1);
  const [recentPaths, setRecentPaths] = useState(() => readStoredPathList(QUICK_RECENTS_KEY));
  const searchRef = useRef(null as HTMLInputElement | null);
  const canUsePath = useCallback(
    (path: string) => canAccessPath(path, session?.roles, session?.modules, session?.featureFlags),
    [session?.modules, session?.roles, session?.featureFlags],
  );
  const { unreadCount: chatUnreadCount } = useChatUnreadCount({ enabled: open });
  // A seller (or an invited brand) gets "Mi tienda" listed; see withSellerStoreEntry.
  const hasSellerStore = useMerchSellerAccess();

  // Groups the viewer cannot use are left out entirely; a locked heading only
  // adds a choice that leads nowhere.
  const allowedNavGroups = useMemo((): NavGroupView[] => {
    const allowed = NAV_GROUPS
      .map((group) => ({ ...group, items: group.items.filter((item) => canUsePath(item.path)) }))
      .filter((group) => group.items.length > 0);
    return withSellerStoreEntry<NavItem, NavGroupView>(allowed, hasSellerStore);
  }, [canUsePath, hasSellerStore]);

  const filteredNavGroups = useMemo((): NavGroupView[] => {
    const normalizedSearchQuery = filter.trim().toLowerCase();
    // Without a search the menu follows the per-viewer rules (one entry per
    // page family, internal studio pages for the studio team). A search looks
    // through every destination the viewer may open, under its own name.
    if (!normalizedSearchQuery) return defaultMenuGroups(allowedNavGroups, session?.roles, location.pathname);
    const matches = (item: NavItem) =>
      item.label.toLowerCase().includes(normalizedSearchQuery) ||
      item.path.toLowerCase().includes(normalizedSearchQuery);
    return allowedNavGroups
      .map((group) => ({ ...group, items: group.items.filter(matches) }))
      .filter((group) => group.items.length > 0);
  }, [allowedNavGroups, filter, location.pathname, session?.roles]);

  const flatFilteredItems = useMemo(
    () => filteredNavGroups.flatMap((group) => group.items),
    [filteredNavGroups],
  );
  const flatAllowedItems = useMemo(
    (): NavShortcutItem[] => allowedNavGroups.flatMap((group) => group.items.map((item) => ({ ...item, group: group.title }))),
    [allowedNavGroups],
  );
  const shortcutItems = useMemo((): NavShortcutItem[] => {
    const itemByPath = new Map(flatAllowedItems.map((item) => [item.path, item]));
    const currentPath = location.pathname;
    const seen = new Set();
    return recentPaths
      .filter((path) => path !== currentPath)
      .map((path) => itemByPath.get(path))
      .filter((item): item is NavShortcutItem => item != null)
      .filter((item) => {
        if (seen.has(item.path)) return false;
        seen.add(item.path);
        return true;
      })
      .slice(0, MAX_SHORTCUT_RECENTS);
  }, [flatAllowedItems, location.pathname, recentPaths]);

  const ensureExpandedDefaults = (groups: NavGroupView[]) => {
    const next = new Set();
    groups.forEach((group) => {
      const hasSingle = group.items.length === 0 || group.items.length === 1;
      const matchesRoute = group.items.some(
        (item) => isRouteActive(location.pathname, item.path),
      );
      if (hasSingle || matchesRoute) next.add(group.title);
    });
    return next;
  };

  const [expandedGroups, setExpandedGroups] = useState(() => ensureExpandedDefaults(allowedNavGroups));

  useEffect(() => {
    setExpandedGroups((prev) => {
      const next = new Set(prev);
      allowedNavGroups.forEach((group) => {
        const matchesRoute = group.items.some(
          (item) => isRouteActive(location.pathname, item.path),
        );
        if (matchesRoute || group.items.length === 0 || group.items.length === 1) {
          next.add(group.title);
        }
      });
      return next;
    });
  }, [allowedNavGroups, location.pathname]);

  // The list can change while the menu is closed (the store entry arrives after
  // its two reads). A closed menu has no keyboard highlight to move.
  const openRef = useRef(open);
  useEffect(() => { openRef.current = open; }, [open]);

  useEffect(() => {
    if (!openRef.current) return;
    if (flatFilteredItems.length === 0) {
      setHighlightIndex(-1);
      return;
    }
    setHighlightIndex(0);
  }, [filter, flatFilteredItems.length]);

  useEffect(() => {
    if (!open) return;
    const handler = (event: KeyboardEvent) => {
      const activeTag = (event.target as HTMLElement | null)?.tagName?.toLowerCase();
      if (activeTag === 'input' || activeTag === 'textarea' || (event.target as HTMLElement | null)?.isContentEditable) {
        return;
      }
      if (event.key === '/') {
        event.preventDefault();
        searchRef.current?.focus();
      }
    };
    window.addEventListener('keydown', handler);
    return () => window.removeEventListener('keydown', handler);
  }, [open]);

  useEffect(() => {
    if (open) return;
    setFilter('');
    setHighlightIndex(-1);
  }, [open]);

  useEffect(() => {
    if (typeof window === 'undefined') return;
    try {
      window.localStorage.setItem(QUICK_RECENTS_KEY, JSON.stringify(recentPaths));
    } catch {
      // ignore persistence issues
    }
  }, [recentPaths]);

  useEffect(() => {
    if (typeof window === 'undefined') return;
    const handleStorage = () => {
      setRecentPaths(readStoredPathList(QUICK_RECENTS_KEY));
    };
    window.addEventListener('storage', handleStorage);
    return () => {
      window.removeEventListener('storage', handleStorage);
    };
  }, []);

  const toggleGroup = (title: string) => {
    setExpandedGroups((prev) => {
      const next = new Set(prev);
      if (next.has(title)) {
        next.delete(title);
      } else {
        next.add(title);
      }
      return next;
    });
  };

  const registerRecentPath = (path: string) => {
    setRecentPaths((prev) => [path, ...prev.filter((existing) => existing !== path)].slice(0, MAX_SHORTCUT_RECENTS));
  };

  const handleVisit = (path: string) => {
    registerRecentPath(path);
    onNavigate?.();
  };

  const handleSearchKeyDown = (event: ReactKeyboardEvent) => {
    if (event.key === 'Escape') {
      event.preventDefault();
      setFilter('');
      setHighlightIndex(-1);
      searchRef.current?.blur();
      return;
    }

    if (flatFilteredItems.length === 0) return;

    if (event.key === 'ArrowDown') {
      event.preventDefault();
      setHighlightIndex((prev) => {
        const next = prev + 1;
        return next >= flatFilteredItems.length ? 0 : next;
      });
    } else if (event.key === 'ArrowUp') {
      event.preventDefault();
      setHighlightIndex((prev) => (prev > 0 ? prev - 1 : flatFilteredItems.length - 1));
    } else if (event.key === 'Enter' && highlightIndex >= 0) {
      event.preventDefault();
      const target = flatFilteredItems[highlightIndex];
      if (target) {
        registerRecentPath(target.path);
        navigate(target.path);
        onNavigate?.();
      }
    }
  };

  const searchQuery = filter.trim();
  const highlightedPath = highlightIndex >= 0 ? flatFilteredItems[highlightIndex]?.path ?? null : null;

  return (
    <SidebarFrame open={open}>
      <SidebarSearch
        filter={filter}
        searchRef={searchRef}
        onChange={setFilter}
        onKeyDown={handleSearchKeyDown}
      />
      {/* The list's height can end a fraction of a pixel under the docked bars.
          The bottom padding keeps space after the last link when scrolled to the
          end, and the matching scroll padding keeps a link that is scrolled into
          view (by keyboard focus or scrollIntoView) clear of that edge too. */}
      <List disablePadding sx={{ flex: 1, overflowY: 'auto', overscrollBehaviorY: 'contain', px: 1.5, pb: 1, scrollPaddingBottom: '8px' }}>
        {searchQuery ? null : (
          <ShortcutSection
            items={shortcutItems}
            activePath={location.pathname}
            chatUnreadCount={chatUnreadCount}
            onVisit={handleVisit}
          />
        )}
        {filteredNavGroups.length === 0 ? (
          <Box component="li" sx={{ listStyle: 'none' }}>
            <SidebarNavErrorBoundary boundaryName={SIDEBAR_NAV_NO_RESULTS_BOUNDARY_NAME}>
              {SIDEBAR_NAV_NO_RESULTS_CONTENT}
            </SidebarNavErrorBoundary>
          </Box>
        ) : null}
        {filteredNavGroups.map((group) => {
          const isExpanded = searchQuery.length > 0 || expandedGroups.has(group.title);
          return (
            <NavGroupSection
              key={group.title}
              group={group}
              activePath={location.pathname}
              highlightedPath={highlightedPath}
              isExpanded={isExpanded}
              searchQuery={searchQuery}
              chatUnreadCount={chatUnreadCount}
              onToggle={toggleGroup}
              onVisit={handleVisit}
            />
          );
        })}
      </List>
    </SidebarFrame>
  );
}
