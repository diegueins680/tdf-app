import { extractErrorDetails } from './errorMessage';

describe('extractErrorDetails', () => {
  it('returns the body for malformed JSON error payloads', () => {
    const body = '{"message":"broken"';

    expect(extractErrorDetails(body, 'application/json')).toBe(body);
  });
});

describe('friendlyErrorMessage', () => {
  const httpError = (message: string, status: number) => Object.assign(new Error(message), { status });

  it('replaces technical English server text with a Spanish sentence per status', async () => {
    const { friendlyErrorMessage, FRIENDLY_ERROR_MESSAGES } = await import('./errorMessage');
    expect(friendlyErrorMessage(httpError('Party must have a primary email before creating a user', 400)))
      .toBe(FRIENDLY_ERROR_MESSAGES.invalid);
    expect(friendlyErrorMessage(httpError('Unauthorized', 401))).toBe(FRIENDLY_ERROR_MESSAGES.sessionExpired);
    expect(friendlyErrorMessage(httpError('Forbidden', 403))).toBe(FRIENDLY_ERROR_MESSAGES.forbidden);
    expect(friendlyErrorMessage(httpError('Not Found', 404))).toBe(FRIENDLY_ERROR_MESSAGES.notFound);
    expect(friendlyErrorMessage(httpError('duplicate key', 409))).toBe(FRIENDLY_ERROR_MESSAGES.conflict);
    expect(friendlyErrorMessage(httpError('slow down', 429))).toBe(FRIENDLY_ERROR_MESSAGES.tooMany);
  });

  it('keeps user-facing Spanish text on client errors', async () => {
    const { friendlyErrorMessage } = await import('./errorMessage');
    expect(friendlyErrorMessage(httpError('El correo ya está registrado.', 409))).toBe('El correo ya está registrado.');
    expect(friendlyErrorMessage(httpError('La sala no está disponible en ese horario', 422)))
      .toBe('La sala no está disponible en ese horario');
  });

  it('never shows server text for 5xx, including a bare status label', async () => {
    const { friendlyErrorMessage, FRIENDLY_ERROR_MESSAGES } = await import('./errorMessage');
    expect(friendlyErrorMessage(httpError('SMTP not configured', 500))).toBe(FRIENDLY_ERROR_MESSAGES.server);
    expect(friendlyErrorMessage(httpError('No se pudo guardar por un error interno', 503)))
      .toBe(FRIENDLY_ERROR_MESSAGES.server);
    expect(friendlyErrorMessage(new Error('HTTP 502'))).toBe(FRIENDLY_ERROR_MESSAGES.server);
  });

  it('treats technical-looking text as not user-facing even when it has Spanish words', async () => {
    const { looksUserFacingSpanish } = await import('./errorMessage');
    expect(looksUserFacingSpanish('{"error":"no se pudo"}')).toBe(false);
    expect(looksUserFacingSpanish('interaction_not_activated')).toBe(false);
    expect(looksUserFacingSpanish('Selecciona un cliente para la sesión.')).toBe(true);
  });

  it('maps network failures to the offline message and leaves app-raised errors as written', async () => {
    const { friendlyErrorMessage, FRIENDLY_ERROR_MESSAGES, rawErrorMessage } = await import('./errorMessage');
    expect(friendlyErrorMessage(new TypeError('Failed to fetch'))).toBe(FRIENDLY_ERROR_MESSAGES.offline);
    expect(friendlyErrorMessage(new Error('Selecciona un servicio.'))).toBe('Selecciona un servicio.');
    expect(friendlyErrorMessage(null, 'No se pudo crear.')).toBe('No se pudo crear.');
    expect(rawErrorMessage(httpError('SMTP not configured', 500))).toBe('SMTP not configured');
  });
});
