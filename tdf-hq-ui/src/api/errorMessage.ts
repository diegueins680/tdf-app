const isJsonContentType = (contentType: string): boolean => /[/+]json(?:;|$)/i.test(contentType);

const looksLikeJsonPayload = (value: string): boolean => {
  const trimmed = value.trim();
  return trimmed.startsWith('{') || trimmed.startsWith('[');
};

const normalizeErrorMessage = (value: unknown): string | null => {
  if (typeof value !== 'string') return null;
  const trimmed = value.trim();
  return trimmed === '' ? null : trimmed;
};

const extractErrorCandidate = (value: unknown): string | null => {
  const direct = normalizeErrorMessage(value);
  if (direct) return direct;

  if (Array.isArray(value)) {
    for (const item of value) {
      const candidate = extractErrorCandidate(item);
      if (candidate) return candidate;
    }
    return null;
  }

  if (!value || typeof value !== 'object') return null;

  const payload = value as Record<string, unknown>;
  const priorityKeys = ['message', 'error', 'detail', 'title', 'reason', 'description', 'errors'];
  for (const key of priorityKeys) {
    const candidate = extractErrorCandidate(payload[key]);
    if (candidate) return candidate;
  }

  for (const candidateValue of Object.values(payload)) {
    const candidate = extractErrorCandidate(candidateValue);
    if (candidate) return candidate;
  }

  return null;
};

export const extractErrorDetails = (rawBody: string, contentType: string): string => {
  const trimmedBody = rawBody.trim();
  if (trimmedBody === '') return '';
  if (!isJsonContentType(contentType) && !looksLikeJsonPayload(trimmedBody)) return trimmedBody;

  try {
    const parsed = JSON.parse(trimmedBody) as unknown;
    const candidate = extractErrorCandidate(parsed);
    if (candidate) return candidate;
  } catch {
    return trimmedBody;
  }

  return trimmedBody;
};

// ---------------------------------------------------------------------------
// Friendly (Spanish, actionable) wording for errors shown to people.
// The raw server text stays on the error object and is logged for staff.
// ---------------------------------------------------------------------------

export const FRIENDLY_ERROR_MESSAGES = {
  invalid: 'Revisa los datos e inténtalo de nuevo.',
  sessionExpired: 'Tu sesión expiró. Vuelve a iniciar sesión.',
  forbidden: 'No tienes permiso para esta acción.',
  notFound: 'No encontramos lo que buscabas.',
  conflict: 'Este cambio choca con otro más reciente. Actualiza la página e inténtalo de nuevo.',
  tooMany: 'Demasiados intentos. Espera un momento.',
  timeout: 'La solicitud tardó demasiado. Verifica tu conexión e inténtalo de nuevo.',
  server: 'Tuvimos un problema. Inténtalo de nuevo en unos minutos.',
  offline: 'Sin conexión. Revisa tu internet e inténtalo de nuevo.',
  unknown: 'No pudimos completar la acción. Inténtalo de nuevo.',
} as const;

const FRIENDLY_MESSAGE_BY_STATUS: Readonly<Record<number, string>> = {
  400: FRIENDLY_ERROR_MESSAGES.invalid,
  401: FRIENDLY_ERROR_MESSAGES.sessionExpired,
  403: FRIENDLY_ERROR_MESSAGES.forbidden,
  404: FRIENDLY_ERROR_MESSAGES.notFound,
  408: FRIENDLY_ERROR_MESSAGES.timeout,
  409: FRIENDLY_ERROR_MESSAGES.conflict,
  422: FRIENDLY_ERROR_MESSAGES.invalid,
  429: FRIENDLY_ERROR_MESSAGES.tooMany,
};

// "no" is left out on purpose: it is also English ("no payment recorded").
const SPANISH_MARKERS = /[áéíóúñ¿¡]|\b(?:el|la|los|las|un|una|para|con|que|debe|debes|ya|tu|tus|se|es|está|por|del|al|antes|sin|revisa|puedes|pudimos|pudo|intenta|falta|faltan|correo|contraseña|usuario)\b/i;
const TECHNICAL_MARKERS = /[{}<>]|\bHTTP \d{3}\b|\b[a-z]+_[a-z_]+\b|\bat [\w.$]+ \(|Exception|Traceback|SQL|stack/;
const NETWORK_FAILURE_MARKERS = /failed to fetch|networkerror|load failed|network request failed/i;
const HTTP_STATUS_LABEL = /^HTTP (\d{3})$/;
const MAX_USER_FACING_LENGTH = 300;

/** True when a server message reads like Spanish copy written for the person, not a technical trace. */
export const looksUserFacingSpanish = (value: string): boolean => {
  const text = value.trim();
  if (text === '' || text.length > MAX_USER_FACING_LENGTH) return false;
  if (TECHNICAL_MARKERS.test(text)) return false;
  return SPANISH_MARKERS.test(text);
};

const readStatus = (error: unknown): number | null => {
  if (!error || typeof error !== 'object') return null;
  const status = (error as { status?: unknown }).status;
  return typeof status === 'number' && Number.isFinite(status) ? status : null;
};

/** The untouched server/transport text, for logs and for code that branches on it. */
export const rawErrorMessage = (error: unknown): string => {
  if (error instanceof Error) return error.message;
  if (typeof error === 'string') return error;
  return '';
};

/**
 * One Spanish, actionable sentence for any error.
 * - 4xx: server text is kept only when it already reads as user-facing Spanish.
 * - 5xx (or a bare "HTTP 5xx" label): always the generic retry message.
 * - no status: network failures become the offline message; any other error was
 *   raised by this app (already worded for people) and is shown as written.
 */
export const friendlyErrorMessage = (error: unknown, fallback?: string): string => {
  const raw = rawErrorMessage(error).trim();
  const labelled = HTTP_STATUS_LABEL.exec(raw);
  const status = readStatus(error) ?? (labelled ? Number(labelled[1]) : null);

  if (status !== null && status >= 500) return FRIENDLY_ERROR_MESSAGES.server;
  if (status !== null && status >= 400) {
    if (looksUserFacingSpanish(raw)) return raw;
    return FRIENDLY_MESSAGE_BY_STATUS[status] ?? fallback ?? FRIENDLY_ERROR_MESSAGES.invalid;
  }
  if (error instanceof TypeError || NETWORK_FAILURE_MARKERS.test(raw)) return FRIENDLY_ERROR_MESSAGES.offline;
  return raw !== '' ? raw : fallback ?? FRIENDLY_ERROR_MESSAGES.unknown;
};
