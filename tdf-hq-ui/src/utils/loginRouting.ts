import {
  buildAccessibleModuleSet,
  hasInternshipsAccess,
  canAccessLabelCatalog,
  canAccessLabelTracks,
  canAccessPath,
  hasStrictAdminAccess,
  hasSchoolPortalAccess,
  hasOperationsAccess,
  isSchoolStaffRole,
  normalizeAccessRoles,
} from './accessControl';

const LOGIN_ROUTE = '/login';
const URL_BASE = 'https://tdf.local';
const PUBLIC_EVENT_RETURN_ROUTE = /^\/(?:eventos\/[1-9]\d{0,18}|concursos\/[a-z0-9][a-z0-9-]{1,79})$/;
const ARTIST_INVITATION_TOKEN = /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/;
const NIL_UUID = '00000000-0000-0000-0000-000000000000';

/**
 * Comunidad (artist discovery) is the default authenticated landing for fans,
 * artists and customers when no stronger intent exists: no safe accessible
 * return path and no explicit onboarding intent. Team accounts land on their
 * workspace instead; see defaultLandingPath.
 */
export const COMMUNITY_LANDING_PATH = '/fans';

/** Roles whose daily work happens in a workspace, not in Comunidad. */
const TEAM_ROLE = /^(admin|manager|studiomanager|reception|accounting|engineer|teacher|webmaster)$/;

export type OnboardingIntent =
  | 'events'
  | 'follow_artists'
  | 'artist_profile'
  | 'internships'
  | 'learning'
  | 'professional_tools';

const ONBOARDING_INTENTS = new Set<OnboardingIntent>([
  'events',
  'follow_artists',
  'artist_profile',
  'internships',
  'learning',
  'professional_tools',
]);

const LEGACY_ROLE_INTENTS: Record<string, OnboardingIntent> = {
  fan: 'follow_artists',
  artist: 'artist_profile',
  artista: 'artist_profile',
  intern: 'internships',
  practicante: 'internships',
  pasante: 'internships',
  teacher: 'learning',
  profesor: 'learning',
  student: 'learning',
  estudiante: 'learning',
  dj: 'professional_tools',
  producer: 'professional_tools',
  productor: 'professional_tools',
  promoter: 'professional_tools',
  promotor: 'professional_tools',
  publicist: 'professional_tools',
  photographer: 'professional_tools',
};

export function normalizeOnboardingIntent(value: string | null | undefined): OnboardingIntent | null {
  const normalized = value?.trim().toLowerCase() ?? '';
  if (ONBOARDING_INTENTS.has(normalized as OnboardingIntent)) return normalized as OnboardingIntent;
  return LEGACY_ROLE_INTENTS[normalized] ?? null;
}

export function readOnboardingIntent(search: string): OnboardingIntent | null {
  const params = new URLSearchParams(search);
  return normalizeOnboardingIntent(params.get('intent'))
    ?? normalizeOnboardingIntent(params.get('roles'));
}

// A personal, staff-issued single-use token. Campaign names are public and
// never act as an invitation.
export function readArtistInvitation(search: string): string | null {
  const token = new URLSearchParams(search).get('invite')?.trim().toLowerCase() ?? '';
  return ARTIST_INVITATION_TOKEN.test(token) && token !== NIL_UUID ? token : null;
}

export function buildArtistInvitationLink(origin: string, token: string, campaign: string): string {
  const url = new URL(LOGIN_ROUTE, origin);
  url.searchParams.set('intent', 'artist');
  url.searchParams.set('invite', token);
  url.searchParams.set('utm_source', 'instagram');
  url.searchParams.set('utm_medium', 'dm');
  url.searchParams.set('utm_campaign', campaign);
  return url.toString();
}

const accessRequestPath = (feature: string, action: string) =>
  `/solicitudes-acceso/nueva?feature=${encodeURIComponent(feature)}&action=${encodeURIComponent(action)}`;

export function resolvePostAuthPath(
  intent: OnboardingIntent | null,
  roles: readonly string[],
  modules: readonly string[] = [],
  requestedRedirect?: string | null,
): string {
  const safeRedirect = sanitizeRedirectPath(requestedRedirect);
  const normalizedRoles = normalizeAccessRoles(roles);
  const hasArtistAccess = normalizedRoles.some((role) => ['artist', 'artista', 'admin'].includes(role));
  const redirectNeedsArtistAccess = intent === 'artist_profile'
    && Boolean(safeRedirect && (safeRedirect === '/mi-artista' || safeRedirect.startsWith('/artista/crear')));
  if (safeRedirect && PUBLIC_EVENT_RETURN_ROUTE.test(safeRedirect)) return safeRedirect;
  if (
    safeRedirect
    && canAccessPath(safeRedirect, roles, modules)
    && (!redirectNeedsArtistAccess || hasArtistAccess)
  ) return safeRedirect;

  switch (intent) {
    case 'artist_profile':
      return hasArtistAccess
        ? '/mi-artista'
        : '/artista/crear';
    case 'internships':
      return canAccessPath('/practicas', roles, modules)
        ? '/practicas'
        : accessRequestPath('internships', 'view');
    case 'follow_artists':
      return '/fans';
    case 'learning':
      return '/trials';
    case 'events':
      return '/inicio';
    case 'professional_tools':
      return '/herramientas/creador-musical';
    default:
      return defaultLandingPath(roles, modules);
  }
}

/**
 * Where an account lands when nothing more specific was asked for: the role
 * workspace for team accounts, Comunidad for everyone else.
 */
export function defaultLandingPath(roles: readonly string[] | undefined, modules?: readonly string[]): string {
  const normalizedRoles = normalizeAccessRoles(roles);
  if (!normalizedRoles.some((role) => TEAM_ROLE.test(role))) return COMMUNITY_LANDING_PATH;
  const workspace = pickLandingPath(normalizedRoles, modules);
  // A team account with no workspace it can open is still signed in: Comunidad
  // beats the guest start page.
  return workspace === '/inicio' ? COMMUNITY_LANDING_PATH : workspace;
}

export function pickLandingPath(roles: readonly string[], modules?: readonly string[]): string {
  const normalizedRoles = normalizeAccessRoles(roles);
  const moduleSet = buildAccessibleModuleSet(normalizedRoles, modules);
  const hasRole = (...needles: string[]) =>
    needles.some((needle) => normalizedRoles.includes(needle));
  const candidates = [
    hasStrictAdminAccess(normalizedRoles, modules) ? '/configuracion/roles-permisos' : null,
    hasRole('artist', 'artista') ? '/mi-artista' : null,
    hasRole('teacher') ? '/mi-profesor' : null,
    moduleSet.has('scheduling') ? '/estudio/calendario' : null,
    moduleSet.has('crm') ? '/crm/contactos' : null,
    hasSchoolPortalAccess(normalizedRoles, modules)
      ? (isSchoolStaffRole(normalizedRoles, modules) ? '/escuela/clases' : '/mi-profesor')
      : null,
    canAccessLabelCatalog(normalizedRoles, modules) ? '/label/artistas' : null,
    canAccessLabelTracks(normalizedRoles, modules) ? '/label/tracks' : null,
    hasOperationsAccess(normalizedRoles, modules) ? '/operacion/inventario' : null,
    hasInternshipsAccess(normalizedRoles, modules) ? '/practicas' : null,
    moduleSet.has('invoicing') ? '/finanzas/pagos' : null,
    hasRole('fan', 'customer') ? '/fans' : null,
  ];

  const firstAccessible = candidates.find(
    (path): path is string => path !== null && canAccessPath(path, normalizedRoles, modules),
  );
  if (firstAccessible) {
    return firstAccessible;
  }
  return '/inicio';
}

export function sanitizeRedirectPath(value: string | null | undefined): string | null {
  if (typeof value !== 'string') return null;
  const trimmed = value.trim();
  if (
    trimmed === ''
    || trimmed.length > 500
    || !trimmed.startsWith('/')
    || trimmed.startsWith('//')
    || Array.from(trimmed).some((character) => {
      const code = character.charCodeAt(0);
      return character === '\\' || code <= 31 || code === 127;
    })
  ) return null;

  try {
    const parsed = new URL(trimmed, URL_BASE);
    if (parsed.origin !== URL_BASE) return null;
    if (parsed.pathname === LOGIN_ROUTE) return null;
    if (PUBLIC_EVENT_RETURN_ROUTE.test(parsed.pathname)) return parsed.pathname;
    return `${parsed.pathname}${parsed.search}${parsed.hash}`;
  } catch {
    return null;
  }
}

export function readSafeRedirectPath(search: string): string | null {
  const params = new URLSearchParams(search);
  // `returnTo` is accepted as an alias so links built by other surfaces keep
  // their intent; both go through the same same-origin validation.
  return sanitizeRedirectPath(params.get('redirect') ?? params.get('returnTo'));
}

export function buildLoginRedirectPath(targetPath: string | null | undefined): string {
  const safeTarget = sanitizeRedirectPath(targetPath);
  if (!safeTarget) return LOGIN_ROUTE;

  const params = new URLSearchParams({ redirect: safeTarget });
  return `${LOGIN_ROUTE}?${params.toString()}`;
}

/**
 * Account creation that returns to a public event page, used by RSVP intents
 * and by shareable invitation links (`/eventos/:id?signup=1`).
 */
export function buildEventSignupPath(eventId: string | number): string {
  const safeTarget = sanitizeRedirectPath(`/eventos/${eventId}`) ?? COMMUNITY_LANDING_PATH;
  const params = new URLSearchParams({ signup: '1', intent: 'events', redirect: safeTarget });
  return `${LOGIN_ROUTE}?${params.toString()}`;
}
