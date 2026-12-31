const stripTrailingSlash = (value: string) => value.replace(/\/+$/, '');

const sanitizeBase = (raw?: string | null): string => {
  const fallback = 'https://www.tdfrecords.net';
  if (!raw) return fallback;
  const trimmed = stripTrailingSlash(raw.trim());
  return trimmed.length ? trimmed : fallback;
};

const parseList = (raw?: string): string[] =>
  raw
    ? raw
        .split(',')
        .map((item) => item.trim())
        .filter(Boolean)
    : [];

// Explicit references prevent Vite from serializing unrelated VITE_* values.
const appConfigEnv = {
  VITE_CARDANO_ADDRESS: import.meta.env?.VITE_CARDANO_ADDRESS,
  VITE_COURSE_COHORTS: import.meta.env?.VITE_COURSE_COHORTS,
  VITE_COURSE_INSTRUCTOR_AVATAR: import.meta.env?.VITE_COURSE_INSTRUCTOR_AVATAR,
  VITE_COURSE_MAP_URL: import.meta.env?.VITE_COURSE_MAP_URL,
  VITE_COURSE_SLUG: import.meta.env?.VITE_COURSE_SLUG,
  VITE_COURSE_WHATSAPP_URL: import.meta.env?.VITE_COURSE_WHATSAPP_URL,
  VITE_GOOGLE_MAPS_BROWSER_API_KEY: import.meta.env?.VITE_GOOGLE_MAPS_BROWSER_API_KEY,
  VITE_INVENTORY_SCAN_BASE: import.meta.env?.VITE_INVENTORY_SCAN_BASE,
  VITE_PUBLIC_BASE: import.meta.env?.VITE_PUBLIC_BASE,
  VITE_PUBLIC_COURSE_BASE: import.meta.env?.VITE_PUBLIC_COURSE_BASE,
  VITE_STUDIO_MAP_URL: import.meta.env?.VITE_STUDIO_MAP_URL,
  VITE_STUDIO_WHATSAPP_URL: import.meta.env?.VITE_STUDIO_WHATSAPP_URL,
  VITE_TRIALS_WHATSAPP_URL: import.meta.env?.VITE_TRIALS_WHATSAPP_URL,
  VITE_WHATSAPP_OPTIN_URL: import.meta.env?.VITE_WHATSAPP_OPTIN_URL,
  VITE_FAN_VERIFICATION_WHATSAPP: import.meta.env?.VITE_FAN_VERIFICATION_WHATSAPP,
} as const;
type AppConfigEnvKey = keyof typeof appConfigEnv;

const envString = (key: AppConfigEnvKey): string | undefined => {
  const value = appConfigEnv[key];
  return typeof value === 'string' ? value : undefined;
};
const envTrimmedOrUndefined = (raw?: string): string | undefined => {
  const trimmed = raw?.trim();
  if (!trimmed) return undefined;
  return trimmed;
};

const envPublicBase = envString('VITE_PUBLIC_BASE');
const inferredOrigin =
  typeof window !== 'undefined' && window.location.origin ? window.location.origin : undefined;

export const PUBLIC_BASE = sanitizeBase(envPublicBase ?? inferredOrigin);
export const COURSE_PATH_BASE = sanitizeBase(
  envString('VITE_PUBLIC_COURSE_BASE') ?? `${PUBLIC_BASE}/curso`,
);

export const INVENTORY_SCAN_BASE = sanitizeBase(
  envString('VITE_INVENTORY_SCAN_BASE') ?? `${PUBLIC_BASE}/inventario/scan`,
);
export const buildInventoryScanUrl = (token: string) => `${INVENTORY_SCAN_BASE}/${token}`;

export const CARDANO_ADDRESS =
  (envString('VITE_CARDANO_ADDRESS') ??
    'addr1qx2mdr6n8d0v2y5s99tmdluzvcq6lvpvez0mx55vvpfy6ee4fzjjxl454z8d2f5gd2yualhds75ycvsl3wuar908v0csqksrwy').trim();

const defaultCourseSlug =
  envTrimmedOrUndefined(envString('VITE_COURSE_SLUG')) ?? 'produccion-musical-jun-2026';
const defaultCourseCohorts = parseList(envString('VITE_COURSE_COHORTS'));
const defaultMapUrl =
  envTrimmedOrUndefined(envString('VITE_COURSE_MAP_URL')) ??
  'https://maps.app.goo.gl/6pVYZ2CsbvQfGhAz6';
const defaultWhatsappUrl =
  envTrimmedOrUndefined(envString('VITE_COURSE_WHATSAPP_URL')) ??
  'https://wa.me/?text=INSCRIBIRME%20Curso%20Produccion%20Musical';
const defaultInstructorAvatar =
  envTrimmedOrUndefined(envString('VITE_COURSE_INSTRUCTOR_AVATAR')) ??
  `${PUBLIC_BASE}/assets/tdf-ui/esteban-munoz.jpg`;

export const COURSE_DEFAULTS = {
  slug: defaultCourseSlug,
  mapUrl: defaultMapUrl,
  whatsappUrl: defaultWhatsappUrl,
  instructorAvatarUrl: defaultInstructorAvatar,
};
export const COURSE_COHORTS = defaultCourseCohorts.length ? defaultCourseCohorts : [defaultCourseSlug];

// wa.me link to the WhatsApp Business number whose webhook confirms consent,
// prefilled with SI. Unset: the page asks people to reply to the request instead.
export const WHATSAPP_OPTIN_URL = envTrimmedOrUndefined(envString('VITE_WHATSAPP_OPTIN_URL'));

export const TRIALS_WHATSAPP_URL =
  envTrimmedOrUndefined(envString('VITE_TRIALS_WHATSAPP_URL')) ??
  'https://wa.me/593984755301?text=Hola%20quiero%20una%20clase%20de%20prueba%20en%20TDF%20Records';

export const STUDIO_MAP_URL =
  envTrimmedOrUndefined(envString('VITE_STUDIO_MAP_URL')) ?? COURSE_DEFAULTS.mapUrl;

export const STUDIO_WHATSAPP_URL =
  envTrimmedOrUndefined(envString('VITE_STUDIO_WHATSAPP_URL')) ??
  'https://wa.me/593984755301?text=Hola%20quiero%20reservar%20un%20servicio%20en%20TDF%20Records';

const STUDIO_WHATSAPP_NUMBER = '593984755301';

// Number registered on the WhatsApp Cloud API whose signed webhook binds supporters'
// phones. Digits only. Unset: fans are told verification opens soon.
export const FAN_VERIFICATION_WHATSAPP = envTrimmedOrUndefined(envString('VITE_FAN_VERIFICATION_WHATSAPP'))?.replace(/\D/g, '');

/**
 * A WhatsApp link without a number opens the visitor's contact picker instead
 * of a chat with the studio. Course links are stored that way when the API has
 * no contact number configured, so the studio number is filled in here.
 */
export const withStudioWhatsappRecipient = (url: string): string => {
  let parsed: URL;
  try {
    parsed = new URL(url);
  } catch {
    return url;
  }
  const host = parsed.hostname.toLowerCase();
  if (host === 'wa.me') {
    if (parsed.pathname.replace(/\//g, '') !== '') return url;
    parsed.pathname = `/${STUDIO_WHATSAPP_NUMBER}`;
    return parsed.toString();
  }
  if (host === 'api.whatsapp.com' || host === 'web.whatsapp.com') {
    if ((parsed.searchParams.get('phone') ?? '').trim() !== '') return url;
    parsed.searchParams.set('phone', STUDIO_WHATSAPP_NUMBER);
    return parsed.toString();
  }
  return url;
};

export const GOOGLE_MAPS_BROWSER_API_KEY =
  envTrimmedOrUndefined(envString('VITE_GOOGLE_MAPS_BROWSER_API_KEY')) ?? '';
