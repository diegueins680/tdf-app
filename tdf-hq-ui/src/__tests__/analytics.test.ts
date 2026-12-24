/**
 * Smoke tests for the web analytics module.
 *
 * Mocks posthog-js so we never reach the network from a unit test.
 */
import { jest } from '@jest/globals';
import { readFileSync } from 'node:fs';

const initMock = jest.fn();
const captureMock = jest.fn();
const identifyMock = jest.fn();
const resetMock = jest.fn();
const loggerLogMock = jest.fn();
const loggerWarnMock = jest.fn();
const loggerErrorMock = jest.fn();

jest.unstable_mockModule('posthog-js', () => ({
  __esModule: true,
  default: {
    init: initMock,
    capture: captureMock,
    identify: identifyMock,
    reset: resetMock,
  },
}));

jest.unstable_mockModule('../utils/logger', () => ({
  logger: {
    error: loggerErrorMock,
    log: loggerLogMock,
    warn: loggerWarnMock,
  },
}));

const {
  __analyticsSettledForTests,
  __resetAnalyticsForTests,
  getAnalyticsClient,
  redactSensitiveQueryValues,
  sanitizeAnalyticsProperties,
} = await import('../analytics/posthog');
const { reportClientError, __resetClientErrorReportsForTests } = await import('../analytics/errorReporting');

type AnalyticsFixtureIds = Readonly<{
  noKeyEventId: string;
  forwardedEventId: string;
  forwardedArtistId: string;
  identifiedUserId: string;
}>;

// Invariant: analytics IDs are opaque strings; these tests assert passthrough behavior only.
const analyticsFixtureIds: AnalyticsFixtureIds = Object.freeze({
  noKeyEventId: 'event-rsvp-no-key',
  forwardedEventId: 'event-rsvp-forwarded',
  forwardedArtistId: 'artist-aria',
  identifiedUserId: 'user-aria',
});

type AnalyticsTestWindow = Window & {
  __ENV__?: Record<string, string | undefined>;
};

describe('analytics/posthog (web)', () => {
  const testWindow = window as AnalyticsTestWindow;

  beforeEach(() => {
    delete testWindow.__ENV__;
    __resetAnalyticsForTests();
    __resetClientErrorReportsForTests();
    initMock.mockReset();
    captureMock.mockReset();
    identifyMock.mockReset();
    resetMock.mockReset();
    loggerLogMock.mockReset();
    loggerWarnMock.mockReset();
    loggerErrorMock.mockReset();
  });

  it.each(['/event-team/accept#synthetic-private-link', '/social/eventos/7002/crm'])('suppresses all analytics on private event page %s', async route => {
    const original = window.location.pathname + window.location.search + window.location.hash;
    window.history.replaceState({}, '', route);
    try {
      testWindow.__ENV__ = { VITE_POSTHOG_KEY: 'phc_unit_test' };
      getAnalyticsClient();
      await __analyticsSettledForTests();
      const options = initMock.mock.calls[0]?.[1] as { before_send: (event: { properties: Record<string, unknown> }) => unknown };
      expect(options.before_send({ properties: { token: 'phc_unit_test', $current_url: window.location.href, recipientEmail: 'synthetic@example.invalid' } })).toBeNull();
    } finally { window.history.replaceState({}, '', original); }
  });


  afterAll(() => {
    delete testWindow.__ENV__;
    __resetAnalyticsForTests();
  });

  test('returns a no-op client when no key is configured', async () => {
    const noopAnalyticsClient = getAnalyticsClient();
    expect(noopAnalyticsClient.ready).toBe(false);
    noopAnalyticsClient.capture('rsvp_created', { eventId: analyticsFixtureIds.noKeyEventId });
    noopAnalyticsClient.identify(analyticsFixtureIds.identifiedUserId);
    noopAnalyticsClient.reset();
    noopAnalyticsClient.page('Home');
    expect(initMock).not.toHaveBeenCalled();
    expect(captureMock).not.toHaveBeenCalled();
    expect(identifyMock).not.toHaveBeenCalled();
    expect(resetMock).not.toHaveBeenCalled();
    expect(loggerLogMock).toHaveBeenCalledWith(
      '[analytics] PostHog disabled: VITE_POSTHOG_KEY is unset. Events will not be sent.',
    );
  });

  test('disables the SDK request path that bypasses event sanitization', async () => {
    testWindow.__ENV__ = { VITE_POSTHOG_KEY: 'phc_unit_test' };
    expect(getAnalyticsClient().ready).toBe(true);
    await __analyticsSettledForTests();
    // advanced_disable_feature_flags only changes evaluation, not transmission.
    expect(initMock.mock.calls[0]?.[1]).toEqual(expect.objectContaining({
      advanced_disable_flags: true,
      capture_pageview: true,
      capture_pageleave: true,
    }));
  });

  test('filters routed failures through the real reporter, analytics client and SDK envelope', async () => {
    testWindow.__ENV__ = { VITE_POSTHOG_KEY: 'phc_unit_test' };
    const { default: RouteErrorBoundary } = await import('../components/RouteErrorBoundary');
    const consoleError = jest.spyOn(console, 'error').mockImplementation(() => undefined);
    const captureException = jest.fn();
    const previous = Object.getOwnPropertyDescriptor(window, 'posthog');
    Object.defineProperty(window, 'posthog', { configurable: true, value: { captureException } });
    window.history.replaceState({}, '', '/eventos/141/orden/private-order?lookupToken=private-query#private-fragment');
    try {
      const error = new Error('ana@example.com password="private alpha beta" token=private-token https://tdf.test/reset?code=private-code');
      error.name = 'Failure ana@example.com';
      error.stack = 'private-stack';
      Object.assign(error, { cause: 'private-cause', account: 'private-account' });
      new RouteErrorBoundary({ children: null }).componentDidCatch(error, { componentStack: 'private-component-stack' });
      reportClientError('auth_flow', new Error('benign'), {
        kind: 'private-kind', route: 'private-route', error_name: 'private-name',
        error_message: 'private-message', commit: 'private-commit',
        online: 'private-online', visibility: 'private-visibility', account: 'private-account',
      });
      await new Promise((resolve) => setTimeout(resolve, 0));
      expect(captureException).not.toHaveBeenCalled();
      await __analyticsSettledForTests();
      expect(captureMock).toHaveBeenCalledTimes(2);
      const beforeSend = (initMock.mock.calls[0]?.[1] as {
        before_send: (event: { properties: Record<string, unknown> }) => unknown;
      }).before_send;
      const outbound = captureMock.mock.calls.map(([event, properties]) => beforeSend({ properties: {
        ...properties as Record<string, unknown>, event,
        $current_url: window.location.href, token: 'phc_unit_test',
      } }));
      const output = JSON.stringify([consoleError.mock.calls, outbound]);
      for (const sentinel of ['private-', 'alpha', 'beta', 'ana@example.com']) expect(output).not.toContain(sentinel);
      expect(outbound).toEqual(expect.arrayContaining([
        expect.objectContaining({ properties: expect.objectContaining({ kind: 'app_render', boundary: 'route', token: 'phc_unit_test' }) }),
        expect.objectContaining({ properties: expect.objectContaining({ kind: 'auth_flow', error_message: 'benign', online: navigator.onLine }) }),
      ]));
    } finally {
      consoleError.mockRestore();
      window.history.replaceState({}, '', '/');
      if (previous) Object.defineProperty(window, 'posthog', previous);
      else Reflect.deleteProperty(window, 'posthog');
    }
  });

  test('forwards calls to PostHog when a key is configured', async () => {
    testWindow.__ENV__ = { VITE_POSTHOG_KEY: 'phc_unit_test' };
    const configuredAnalyticsClient = getAnalyticsClient();
    expect(configuredAnalyticsClient.ready).toBe(true);
    await __analyticsSettledForTests();
    expect(initMock).toHaveBeenCalledTimes(1);

    configuredAnalyticsClient.capture('rsvp_created', {
      eventId: analyticsFixtureIds.forwardedEventId,
      artistId: analyticsFixtureIds.forwardedArtistId,
    });
    configuredAnalyticsClient.identify(analyticsFixtureIds.identifiedUserId, { username: 'aria' });
    configuredAnalyticsClient.page('Home');
    configuredAnalyticsClient.reset();
    await __analyticsSettledForTests();

    expect(captureMock).toHaveBeenCalledWith('rsvp_created', {
      eventId: analyticsFixtureIds.forwardedEventId,
      artistId: analyticsFixtureIds.forwardedArtistId,
    });
    expect(identifyMock).toHaveBeenCalledWith(analyticsFixtureIds.identifiedUserId, undefined);
    expect(captureMock).toHaveBeenCalledWith('$pageview', { name: 'Home' });
    expect(resetMock).toHaveBeenCalled();
  });

  test('redacts credentials while preserving PostHog\'s required project token', async () => {
    const secret = 'reset-secret-sentinel';
    const source = `https://tdf.test/reset?token=${secret}&redirect=%2Ffans`;
    const sanitizedUrl = redactSensitiveQueryValues(source);
    const sanitizedProperties = sanitizeAnalyticsProperties({
      $current_url: source,
      $referrer: `https://tdf.test/oauth?redirect=${encodeURIComponent(`/reset?token=${secret}`)}`,
      route: '/reset',
      token: secret,
      nested: {
        email: 'private@example.com',
        password: secret,
        returnUrl: source,
      },
    });

    expect(sanitizedUrl).not.toContain(secret);
    expect(JSON.stringify(sanitizedProperties)).not.toContain(secret);
    expect(JSON.stringify(sanitizedProperties)).not.toContain('private@example.com');
    expect(sanitizedProperties).toMatchObject({ route: '/reset' });

    testWindow.__ENV__ = { VITE_POSTHOG_KEY: 'phc_unit_test' };
    getAnalyticsClient();
    await __analyticsSettledForTests();
    const initOptions = initMock.mock.calls[0]?.[1] as {
      autocapture?: boolean;
      before_send?: (event: { properties: Record<string, unknown> }) => {
        properties: Record<string, unknown>;
      } | null;
    };
    expect(initOptions.autocapture).toBe(false);
    const outgoing = initOptions.before_send?.({
      properties: {
        $current_url: source,
        token: 'phc_unit_test',
        nested: { token: secret },
      },
    });
    expect(JSON.stringify(outgoing)).not.toContain(secret);
    expect(outgoing?.properties.token).toBe('phc_unit_test');

    const outgoingWithApplicationToken = initOptions.before_send?.({
      properties: { token: secret },
    });
    expect(outgoingWithApplicationToken?.properties).not.toHaveProperty('token');
  });

  test('masks ticket credentials and buyer data in SDK and explicit properties', async () => {
    const sentinel = 'PRIVATE-TICKET-SENTINEL';
    const properties = sanitizeAnalyticsProperties({
      event_id: 141,
      tier_id: 2,
      quantity: 2,
      lookupToken: sentinel,
      buyer_email: sentinel,
      buyerName: sentinel,
      holder: { name: sentinel },
      ticketCodes: [sentinel],
      qr_payload: sentinel,
      nested: { transferCode: sentinel, resourcePath: sentinel, order_id: sentinel },
      $current_url: `https://www.tdfrecords.net/eventos/141/orden/${sentinel}?id=${sentinel}`,
      $pathname: `/eventos/141/orden/${sentinel}`,
      $referrer: `https://tdf.test/pagos/retorno?reference=${sentinel}#${sentinel}`,
      landingPath: `/social-events/ticket-transfers/${sentinel}/accept`,
    });
    expect(JSON.stringify(properties)).not.toContain(sentinel);
    expect(properties).toMatchObject({ event_id: 141, tier_id: 2, quantity: 2 });
    expect(properties.$current_url).toContain('/eventos/141/orden/');
    expect(redactSensitiveQueryValues('https://tdf.test/eventos/141?utm_source=artist'))
      .toBe('https://tdf.test/eventos/141?utm_source=artist');
  });

  test('sanitizes SDK initial and identify person-property envelopes before sending', async () => {
    testWindow.__ENV__ = { VITE_POSTHOG_KEY: 'phc_unit_test' };
    getAnalyticsClient();
    await __analyticsSettledForTests();
    interface Event {
      event: string;
      properties: Record<string, unknown>;
      $set?: Record<string, unknown>;
      $set_once?: Record<string, unknown>;
    }
    const initOptions = initMock.mock.calls[0]?.[1] as {
      before_send: (event: Event | null) => Event | null;
    };
    const sentinel = 'PRIVATE-INITIAL-PERSON-URL';
    const initialUrl = `https://tdf.test/eventos/141/orden/${sentinel}?lookupToken=${sentinel}`;
    for (const event of ['$pageview', '$identify']) {
      const outgoing = initOptions.before_send({
        event,
        properties: { token: 'phc_unit_test', $current_url: initialUrl },
        $set: { email: sentinel, landing_url: initialUrl, campaign: 'patch-culture' },
        $set_once: { $initial_current_url: initialUrl, $initial_referrer: initialUrl,
          $initial_pathname: `/eventos/141/orden/${sentinel}`, $initial_utm_source: 'artist' },
      });
      expect(JSON.stringify(outgoing)).not.toContain(sentinel);
      expect(outgoing?.properties.token).toBe('phc_unit_test');
      expect(outgoing?.$set).toMatchObject({ campaign: 'patch-culture' });
      expect(outgoing?.$set_once).toMatchObject({ $initial_utm_source: 'artist' });
    }
    expect(initOptions.before_send(null)).toBeNull();
  });

  test('masks camel-case credentials, fragments and nested redirect URLs', async () => {
    const sentinel = 'PRIVATE-LOOKUP-SENTINEL';
    let redirect = `/eventos/141?lookupToken=${sentinel}&buyerEmail=${sentinel}`;
    for (let index = 0; index < 5; index += 1) redirect = `/return?next=${encodeURIComponent(redirect)}`;
    for (const url of [redirect, `/eventos/141#access_token=${sentinel}`,
      `/eventos/141?resourcePath=${sentinel}`, `https://${sentinel}@tdf.test/eventos/141`,
      `/social-events/ticket-transfers/${sentinel}/accept`, `tdf://tickets/${sentinel}`]) {
      expect(redactSensitiveQueryValues(url)).not.toContain(sentinel);
    }
  });

  test('redacts every payment return route including encoded and case variants', async () => {
    const sentinel = 'PRIVATE-PROVIDER-RESOURCE';
    for (const path of ['/marketplace/pago-datafast', '/mezcla-mastering/pago-datafast',
      '/pagos/retorno/', '/PAGOS/RETORNO', '/marketplace/%70ago-datafast',
      '/eventos/141/%6Frden/92', '/domo-del-pululahua/cotizaciones/92',
      '/curso/produccion/orden/92', '/live-sessions/registro',
      '/mezcla-mastering/pedido/PRIVATE-PROVIDER-RESOURCE']) {
      expect(redactSensitiveQueryValues(`https://tdf.test${path}?id=${sentinel}&reference=${sentinel}&t=${sentinel}`))
        .not.toContain(sentinel);
    }
  });

  test('never exports the administrator invitation token carried in the URL fragment', () => {
    const token = 'ab'.repeat(32);
    const url = `https://tdf.test/eventos/141#admin=${token}`;
    expect(redactSensitiveQueryValues(url)).toBe('https://tdf.test/eventos/141');
    expect(redactSensitiveQueryValues(`/eventos/141#admin=${token}`)).toBe('/eventos/141');
    const sanitized = JSON.stringify(sanitizeAnalyticsProperties({
      $current_url: url,
      $initial_current_url: url,
      $referrer: url,
      $pathname: '/eventos/141',
      redirect: `/login?redirect=${encodeURIComponent(`/eventos/141#admin=${token}`)}`,
    }));
    expect(sanitized).not.toContain(token);
  });

  test('keeps configured private navigation identifiers out of automatic pageviews', () => {
    const sentinel = 'PRIVATE-ROUTE-CAPABILITY';
    const privateParam = /^(?:orderId|orderNumber|registrationId|bookingId|quoteId|token|notificationId|partyId|reportId|taskId|planId|destinationId|id)$/;
    let checked = 0;
    for (const file of ['publicRoutes.tsx', 'protectedRoutes.tsx']) {
      const source = readFileSync(new URL(`../routes/${file}`, import.meta.url), 'utf8');
      for (const match of source.matchAll(/path="([^"]*:[^"]+)"/g)) {
        const route = match[1]!;
        let sensitive = false;
        const path = route.replace(/:([A-Za-z0-9_]+)/g, (_value, name: string) => {
          if (privateParam.test(name)) { sensitive = true; return sentinel; }
          return 'public';
        });
        if (!sensitive) continue;
        checked += 1;
        const url = `https://tdf.test/${path.replace(/^\//, '')}`;
        expect(redactSensitiveQueryValues(url)).not.toContain(sentinel);
      }
    }
    expect(checked).toBeGreaterThan(15);
    expect(redactSensitiveQueryValues(`/inscripcion/produccion?lead=${sentinel}&t=${sentinel}`))
      .not.toContain(sentinel);
  });

  test('masks arbitrary navigation queries while retaining reviewed attribution parameters', async () => {
    const sentinel = 'PRIVATE-NOTIFICATION-IDENTIFIER';
    for (const key of ['application', 'invitation', 'review', 'alert', 'request', 'futurePrivateKey']) {
      const value = redactSensitiveQueryValues(`https://tdf.test/mis-clasificados?${key}=${sentinel}&utm_source=artist&ref=partner&referral_code=artist-code`);
      expect(value).not.toContain(sentinel);
      expect(new URL(value).searchParams.get('utm_source')).toBe('artist');
      expect(new URL(value).searchParams.get('ref')).toBe('partner');
      expect(new URL(value).searchParams.get('referral_code')).toBe('artist-code');
    }
    const campaign = redactSensitiveQueryValues('https://tdf.test/eventos/141?utm_campaign=%23release');
    expect(new URL(campaign).searchParams.get('utm_campaign')).toBe('#release');
  });

  test('redacts malformed referral values even on SDK-generated public URL and person properties', () => {
    for (const key of ['ref', 'referral', 'referral_code']) {
      const invalid = 'private@example.test';
      const rawUrl = 'https://tdf.test/eventos/141?' + key + '=' + encodeURIComponent(invalid);
      const safe = sanitizeAnalyticsProperties({ $current_url: rawUrl, $set_once: { $initial_referral_code: invalid }, referral_code: invalid });
      expect(JSON.stringify(safe)).not.toContain(invalid);
      expect(JSON.stringify(safe)).not.toContain(encodeURIComponent(invalid));
      expect(new URL(safe.$current_url).searchParams.get(key)).toBe('[REDACTED]');
      expect(safe.referral_code).toBe('[REDACTED]');
    }
    expect(sanitizeAnalyticsProperties({ referral_code: 'TDF-01' }).referral_code).toBe('TDF-01');
  });

  test('preserves ordinary fragment-like campaign names outside URL values', async () => {
    expect(sanitizeAnalyticsProperties({ attribution_campaign: '#release' }))
      .toEqual({ attribution_campaign: '#release' });
    expect(redactSensitiveQueryValues('https://tdf.test/eventos/141#private-token'))
      .not.toContain('private-token');
  });

  test('preserves question-mark campaign labels while masking relative URL properties', async () => {
    const properties = sanitizeAnalyticsProperties({
      attribution_campaign: 'fall?sale',
      $initial_utm_campaign: 'fall?sale',
      $current_url: 'https://tdf.test/eventos/141?utm_campaign=fall%3Fsale',
      nested: { returnUrl: 'receipt?lookupToken=PRIVATE-RELATIVE-TOKEN' },
    });
    expect(properties.attribution_campaign).toBe('fall?sale');
    expect(properties.$initial_utm_campaign).toBe('fall?sale');
    expect(new URL(properties.$current_url).searchParams.get('utm_campaign')).toBe('fall?sale');
    expect(JSON.stringify(properties)).not.toContain('PRIVATE-RELATIVE-TOKEN');
  });

  test('does not reinterpret scheme-like scalar labels as custom URL schemes', async () => {
    for (const campaign of ['launch:fall?sale', 'instagram:stories#launch']) {
      const properties = sanitizeAnalyticsProperties({
        attribution_campaign: campaign,
        $initial_utm_campaign: campaign,
        $current_url: `https://tdf.test/eventos/141?utm_campaign=${encodeURIComponent(campaign)}`,
      });
      expect(properties.attribution_campaign).toBe(campaign);
      expect(properties.$initial_utm_campaign).toBe(campaign);
      expect(new URL(properties.$current_url).searchParams.get('utm_campaign')).toBe(campaign);
    }
    const privateLinks = sanitizeAnalyticsProperties({
      returnUrl: 'custom:receipt?lookupToken=PRIVATE-CUSTOM-URI',
      sharedLink: 'tdf://tickets/PRIVATE-CUSTOM-URI',
    });
    expect(JSON.stringify(privateLinks)).not.toContain('PRIVATE-CUSTOM-URI');
  });

  test('logs PostHog failures through the app logger', async () => {
    testWindow.__ENV__ = { VITE_POSTHOG_KEY: 'phc_unit_test' };
    const resilientAnalyticsClient = getAnalyticsClient();
    const captureError = new Error('capture failed');
    const identifyError = new Error('identify failed');
    const resetError = new Error('reset failed');
    const pageError = new Error('page failed');
    const consoleWarnSpy = jest.spyOn(console, 'warn').mockImplementation(() => undefined);

    captureMock
      .mockImplementationOnce(() => {
        throw captureError;
      })
      .mockImplementationOnce(() => {
        throw pageError;
      });
    identifyMock.mockImplementationOnce(() => {
      throw identifyError;
    });
    resetMock.mockImplementationOnce(() => {
      throw resetError;
    });

    try {
      resilientAnalyticsClient.capture('rsvp_created', { eventId: analyticsFixtureIds.forwardedEventId });
      resilientAnalyticsClient.identify(analyticsFixtureIds.identifiedUserId);
      resilientAnalyticsClient.reset();
      resilientAnalyticsClient.page('Home');
      await __analyticsSettledForTests();

      expect(loggerWarnMock).toHaveBeenCalledWith('[analytics] capture failed');
      expect(loggerWarnMock).toHaveBeenCalledWith('[analytics] identify failed');
      expect(loggerWarnMock).toHaveBeenCalledWith('[analytics] reset failed');
      expect(loggerWarnMock).toHaveBeenCalledWith('[analytics] page failed');
      expect(consoleWarnSpy).not.toHaveBeenCalled();
    } finally {
      consoleWarnSpy.mockRestore();
    }
  });

  test('keeps working and drops events when the SDK cannot start', async () => {
    testWindow.__ENV__ = { VITE_POSTHOG_KEY: 'phc_unit_test' };
    initMock.mockImplementationOnce(() => {
      throw new Error('blocked');
    });
    const client = getAnalyticsClient();
    expect(() => {
      client.capture('rsvp_created', { eventId: analyticsFixtureIds.forwardedEventId });
      client.page('Home');
      client.reset();
    }).not.toThrow();
    await __analyticsSettledForTests();
    expect(loggerWarnMock).toHaveBeenCalledWith('[analytics] load failed');
    expect(captureMock).not.toHaveBeenCalled();
    expect(resetMock).not.toHaveBeenCalled();
  });

  test('memoizes the client across calls', async () => {
    testWindow.__ENV__ = { VITE_POSTHOG_KEY: 'phc_unit_test' };
    const firstAnalyticsClient = getAnalyticsClient();
    const secondAnalyticsClient = getAnalyticsClient();
    await __analyticsSettledForTests();
    expect(firstAnalyticsClient).toBe(secondAnalyticsClient);
    expect(initMock).toHaveBeenCalledTimes(1);
  });
});
