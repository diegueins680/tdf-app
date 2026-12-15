import { expect, test } from '@playwright/test';
import axe from 'axe-core';

const fictionalCityId = '22222222-2222-4222-8222-222222222222';
const directoryResponse = {
  items: [{
    id: '11111111-1111-4111-8111-111111111111',
    type: 'profile',
    slug: 'synthetic-bassist',
    title: 'Bajista Sintética de Quito',
    summary: 'Perfil público inequívocamente ficticio para pruebas aisladas.',
    imageUrl: null,
    location: { city: 'Quito', countryCode: 'EC', precision: 'city' },
    sponsored: false,
    score: 0.8,
  }],
  sponsoredItems: [],
  facets: { entityTypes: { profile: 1 }, cities: [], total: 1 },
  nextCursor: null,
};
const taxonomies = {
  locale: 'es', professions: [], classifiedCategories: [], compensationTypes: [],
  serviceOfferings: [], currencies: [], instruments: [], genres: [],
  cities: [{ id: fictionalCityId, code: 'quito-ec-p', name: 'Quito', countryId: '33333333-3333-4333-8333-333333333333' }],
};
const publicTicketStorefront = {
  eventId: 41,
  title: 'Festival Sintético TDF',
  description: 'Evento inequívocamente ficticio para pruebas aisladas.',
  startsAt: '2030-08-20T22:00:00Z',
  endsAt: '2030-08-21T02:00:00Z',
  timezone: 'America/Guayaquil',
  venueName: 'Sala Ficticia Quito',
  venueAddress: null,
  policy: {
    policyVersion: 'fictional-policy-v1', currency: 'USD',
    buyerFeeBps: 200, organizerFeeBps: 200, taxBps: 0, holdMinutes: 15,
    termsVersion: 'fictional-ticket-terms-v1',
    termsSummary: 'Aceptas el precio, las tarifas y las condiciones mostradas.',
    refundPolicy: 'Reembolso total.', transferAllowed: true,
  },
  checkoutAvailable: true,
  unavailableReason: null,
  tiers: [{
    tierId: 8, code: 'GENERAL', name: 'General', description: null,
    unitPriceMinor: 2500, currency: 'USD', remaining: 25,
    salesStart: null, salesEnd: null, transfersAllowed: true,
  }],
};
const publicTicketCheckout = {
  orderId: 91,
  eventId: 41,
  checkoutId: '44444444-4444-4444-8444-444444444444',
  lookupToken: 'fictional-order-capability',
  paymentStatus: 'unpaid',
  fulfillmentStatus: 'seat_held',
  holdExpiresAt: '2030-08-20T21:00:00Z',
  quote: {
    policyVersion: 'fictional-policy-v1', currency: 'USD', quantity: 1,
    unitPriceMinor: 2500, grossFaceValueMinor: 2500, discountMinor: 0,
    netFaceValueMinor: 2500, buyerPlatformFeeMinor: 50,
    organizerPlatformFeeMinor: 50, taxMinor: 0, checkoutTotalMinor: 2550,
    organizerPayableMinor: 2450, platformFeeMinor: 100,
    termsVersion: 'fictional-ticket-terms-v1',
  },
  paymentMethods: [],
  tickets: [],
};
const publicBookingService = {
  scId: '77777777-7777-4777-8777-777777777777',
  scCode: 'synthetic-studio-session',
  scName: 'Sesión sintética de estudio',
  scNameEs: 'Sesión sintética de estudio',
  scNameEn: 'Synthetic studio session',
  scCategoryId: '88888888-8888-4888-8888-888888888888',
  scKind: 'recording',
  scPricingModelId: '99999999-9999-4999-8999-999999999999',
  scPricingModel: 'manual_quote',
  scRateCents: null,
  scCurrency: 'USD',
  scCurrencyId: 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa',
  scBillingUnit: null,
  scTaxRateCode: null,
  scTaxRateId: null,
  scDefaultDurationMinutes: 60,
  scRequiresEngineer: false,
  scDefaultResources: [],
  scSortOrder: 10,
  scActive: true,
};
const publicDomoFallbackService = {
  ...publicBookingService,
  scId: '77777777-7777-4777-8777-777777777778',
  scCode: 'event-production',
  scName: 'Producción sintética de eventos',
  scNameEs: 'Producción sintética de eventos',
  scNameEn: 'Synthetic event production',
  scKind: 'event-production',
  scDefaultDurationMinutes: 480,
};
const publicDomoFallbackStorefront = {
  checkoutAvailable: false,
  unavailableReason: 'No existe un tarifario aprobado para esta prueba aislada.',
  rateCardVersion: null,
  currency: null,
  eventTypes: [],
  maximumGuests: null,
  maximumDurationHours: null,
  maximumSetupHours: null,
  quoteHoldMinutes: null,
  timezone: 'America/Guayaquil',
};

async function mockIsolatedPublicApi(page) {
  await page.route('**/health', (route) => route.fulfill({ json: { status: 'ok' } }));
  await page.route('**/session', (route) => route.fulfill({ status: 401, contentType: 'application/json', body: '{"error":"unauthenticated"}' }));
  await page.route('**/fans/artists', (route) => route.fulfill({ json: [] }));
  await page.route('**/directory/taxonomies?*', (route) => route.fulfill({ json: taxonomies }));
  await page.route('**/directory/search?*', (route) => route.fulfill({ json: directoryResponse }));
  await page.route('**/directory/suggestions?*', (route) => route.fulfill({ json: [] }));
  await page.route('**/directory/profiles/synthetic-bassist/reviews?*', (route) => route.fulfill({
    json: { items: [], nextCursor: null, summary: { reviewAverage: null, reviewCount: 0 } },
  }));
  await page.route('**/directory/profiles/synthetic-bassist', (route) => route.fulfill({
    json: {
      id: '11111111-1111-4111-8111-111111111111', slug: 'synthetic-bassist',
      name: 'Bajista Sintética de Quito', bio: 'Perfil inequívocamente ficticio.',
      kind: 'person', status: 'published', portfolio: [], professions: [], instruments: [], genres: [],
      location: { city: 'Quito', countryCode: 'EC', precision: 'city' },
    },
  }));
  await page.route('**/reviews/**', (route) => {
    if (!['fetch', 'xhr'].includes(route.request().resourceType())) return route.fallback();
    const match = new URL(route.request().url()).pathname.match(/\/reviews\/([^/]+)\/([^/]+)/);
    if (!match) return route.fulfill({ json: [] });
    return route.fulfill({
      json: {
        items: [],
        nextCursor: null,
        summary: {
          targetKind: decodeURIComponent(match[1]),
          targetId: decodeURIComponent(match[2]),
          average: null,
          count: 0,
        },
      },
    });
  });
  // A malformed 200 response reproduces a common proxy/provider failure and verifies that
  // catalog-dependent shell preferences fall back without blanking the application.
  await page.route('**/catalogs/batch?*', (route) => route.fulfill({ json: {} }));
  await page.route('https://api.frankfurter.dev/**', (route) => route.fulfill({ json: { base: 'USD', rates: { USD: 1 } } }));
}

function observeRuntime(page) {
  const consoleErrors = [];
  const failedRequests = [];
  page.on('console', (message) => {
    const expectedAuthRejection = message.type() === 'error'
      && /401 \(Unauthorized\)/.test(message.text())
      && ['/session', '/login'].some((suffix) => message.location().url.endsWith(suffix));
    if (message.type() === 'error' && !expectedAuthRejection) {
      consoleErrors.push(message.text().replace(/(Bearer|token|secret|password)\s+\S+/gi, '$1 [redacted]'));
    }
  });
  page.on('requestfailed', (request) => {
    const reason = request.failure()?.errorText ?? 'unknown';
    // Browser navigation cancels in-flight optional rate/catalog reads. This is not a network
    // failure presented to the user and must not obscure genuine request failures.
    if (
      reason === 'net::ERR_ABORTED'
      || reason === 'cancelled'
      || reason === 'Load request cancelled'
      || reason === 'NS_BINDING_ABORTED'
    ) return;
    failedRequests.push(`${request.method()} ${new URL(request.url()).pathname}: ${reason}`);
  });
  return { consoleErrors, failedRequests };
}

async function expectNoSeriousAxeViolations(page, testInfo, contextSelector = null) {
  await page.evaluate(async () => {
    await document.fonts.ready;
    await Promise.all(document.getAnimations()
      .filter(animation => animation.effect?.getTiming().iterations !== Infinity)
      .map(animation => animation.finished.catch(() => undefined)));
    await new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve)));
  });
  await page.addScriptTag({ content: axe.source });
  const violations = await page.evaluate(async (selector) => {
    const result = await globalThis.axe.run(selector ? document.querySelector(selector) : document, {
      resultTypes: ['violations'],
      rules: { 'color-contrast': { enabled: true } },
    });
    return result.violations
      .filter((violation) => violation.impact === 'critical' || violation.impact === 'serious')
      .map((violation) => ({
        id: violation.id,
        impact: violation.impact,
        help: violation.help,
        nodes: violation.nodes.map((node) => ({
          target: node.target,
          html: node.html,
          failureSummary: node.failureSummary,
        })),
      }));
  }, contextSelector);
  await testInfo.attach('axe-serious-critical.json', { body: JSON.stringify(violations, null, 2), contentType: 'application/json' });
  expect(violations).toEqual([]);
}

test.beforeEach(async ({ page }) => {
  await mockIsolatedPublicApi(page);
});

for (const denial of ['operations', 'access']) {
  test(`@critical PW-PER-STORAGE keeps login available when browser storage denies ${denial}`, async ({ page }, testInfo) => {
    const errors = [];
    page.on('pageerror', error => errors.push(error.message));
    await page.addInitScript((mode) => {
      const denied = () => { throw new DOMException('Storage denied for isolated test', 'SecurityError'); };
      if (mode === 'access') {
        Object.defineProperty(window, 'localStorage', { get: denied });
        Object.defineProperty(window, 'sessionStorage', { get: denied });
      } else {
        Storage.prototype.getItem = denied;
        Storage.prototype.setItem = denied;
        Storage.prototype.removeItem = denied;
      }
    }, denial);
    // Nonempty catalogs exercise preference application after the initial render.
    await page.route('**/catalogs/batch?*', route => route.fulfill({ json: { catalogs: [
      { catalog: { code: 'locales' }, items: [{ id: 'synthetic-es', code: 'es' }], defaults: [] },
      { catalog: { code: 'currencies' }, items: [{ id: 'synthetic-usd', code: 'USD' }], defaults: [] },
    ] } }));
    await page.goto('/login');
    await expect(page.getByRole('heading', { name: 'Iniciar sesión' })).toBeVisible();
    await page.getByLabel('Usuario o correo *').fill('storage@persona.test');
    await page.getByLabel('Contraseña *').fill('synthetic-password');
    await page.getByRole('button', { name: 'Cambiar tema' }).click();
    await expect(page.getByLabel('Usuario o correo *')).toHaveValue('storage@persona.test');
    await expectNoSeriousAxeViolations(page, testInfo);
    expect(errors).toEqual([]);
    await page.screenshot({ path: testInfo.outputPath(`storage-${denial}.png`), fullPage: true });
  });
}

test('@critical PW-PER-01-AUTH redirects protected URLs and explains rejected login', async ({ page }, testInfo) => {
  const runtime = observeRuntime(page);
  let loginPayload;
  await page.route('**/login', async (route) => {
    loginPayload = route.request().postDataJSON();
    await route.fulfill({ status: 401, contentType: 'application/json', json: { error: 'Credenciales inválidas. Revisa los datos e intenta otra vez.' } });
  });

  await page.goto('/crm/contactos');
  await expect(page).toHaveURL(/\/login\?redirect=%2Fcrm%2Fcontactos/);
  await expect(page.locator('main#main-content')).toHaveCount(1);
  await expect(page.getByRole('heading', { name: 'Iniciar sesión' })).toBeVisible();
  await page.getByLabel('Usuario o correo *').fill('per-01.elena@persona.test');
  await page.getByLabel('Contraseña *').fill('fictional-password-not-a-secret');
  await page.getByRole('button', { name: 'Ingresar' }).click();
  await expect(page.getByRole('alert')).toContainText('Credenciales inválidas');
  expect(loginPayload).toMatchObject({ username: 'per-01.elena@persona.test' });
  await expectNoSeriousAxeViolations(page, testInfo);
  expect(runtime.failedRequests).toEqual([]);
  expect(runtime.consoleErrors).toEqual([]);
});

test('PW-PER-01-AUTH registers a fictional user through the UI', async ({ page }, testInfo) => {
  let signupPayload;
  await page.route('**/signup', async (route) => {
    signupPayload = route.request().postDataJSON();
    await route.fulfill({
      json: { token: 'fictional-browser-token', partyId: 101, roles: ['Fan', 'Customer'], modules: [] },
    });
  });

  await page.goto('/login');
  await page.getByRole('button', { name: 'Crear cuenta general' }).click();
  const signupDialog = page.getByRole('dialog', { name: /crear cuenta/i });
  await expect(signupDialog).toBeVisible();
  // Signup asks only for email and password; terms are acknowledged next to the CTA.
  await expect(signupDialog.getByLabel('Nombre')).toHaveCount(0);
  await expect(signupDialog.getByRole('checkbox')).toHaveCount(0);
  await expect(signupDialog.locator('#signup-consent-notice')).toContainText('Al crear tu cuenta aceptas');
  const signupEmail = signupDialog.locator('input[name="email"]');
  const signupPassword = signupDialog.locator('input[name="newPassword"]');
  await expect(signupEmail).toHaveAttribute('autocomplete', 'email');
  await expect(signupPassword).toHaveAttribute('autocomplete', 'new-password');
  await expectNoSeriousAxeViolations(page, testInfo);
  await signupEmail.fill('per-01.elena@persona.test');
  await signupPassword.fill('fictional-password-not-a-secret');
  await signupPassword.press('Enter');

  await expect(page).toHaveURL(/\/fans$/);
  expect(signupPayload).toMatchObject({
    firstName: 'Cuenta TDF', lastName: '', email: 'per-01.elena@persona.test',
    termsAccepted: true, termsVersion: 'tdf-account-terms-v1',
    password: 'fictional-password-not-a-secret',
    marketingOptIn: false,
  });
  expect(signupPayload.fanArtistIds).toBeUndefined();
});

test('PW-PER-01-AUTH keeps signup labels readable in light theme', async ({ page }, testInfo) => {
  test.skip(testInfo.project.name !== 'chromium-desktop', 'One desktop theme check is sufficient.');
  await page.goto('/login');
  await page.getByRole('button', { name: 'Cambiar tema' }).click();
  await page.getByRole('button', { name: 'Crear cuenta general' }).click();
  await expect(page.getByRole('dialog', { name: /crear cuenta/i })).toBeVisible();
  await expectNoSeriousAxeViolations(page, testInfo);
});

test('PW-PER-01-AUTH reports a reset transport failure instead of false success', async ({ page }) => {
  await page.route(/\/v1\/password-reset(?:\?.*)?$/, (route) => route.abort('failed'));
  await page.goto('/login');
  await page.getByRole('button', { name: /recuperar acceso/i }).click();
  const recoveryEmail = page.getByLabel('Correo asociado a tu cuenta');
  await expect(recoveryEmail).toHaveAttribute('autocomplete', 'email');
  await recoveryEmail.fill('per-01.elena@persona.test');
  await recoveryEmail.press('Enter');
  await expect(page.getByRole('alert')).toContainText('No pudimos solicitar el enlace');
  await expect(page.getByRole('alert')).not.toContainText('te enviaremos un enlace');
});

test('PW-PER-01-DISCOVERY completes public city discovery and preserves search state', async ({ page }, testInfo) => {
  const runtime = observeRuntime(page);
  await page.goto('/buscar');
  await expect(page.locator('main#main-content')).toHaveCount(1);
  await expect(page.getByRole('heading', { level: 1 })).toContainText('Encuentra a la gente');
  await expect(page.getByText('Bajista Sintética de Quito')).toBeVisible();
  // City scope is deliberate; global discovery no longer silently selects Quito.
  await page.getByRole('combobox', { name: 'Ciudad', exact: true }).click();
  await page.getByRole('option', { name: 'Quito', exact: true }).click();
  await page.getByLabel('Buscar artistas, profesionales o eventos').fill('bajista');
  await page.getByRole('button', { name: 'Buscar' }).click();
  await expect(page).toHaveURL(new RegExp(`q=bajista.*cityId=${fictionalCityId}`));
  await page.getByRole('link', { name: 'Ver detalle' }).click();
  await expect(page).toHaveURL(/\/directorio\/synthetic-bassist/);
  await page.goBack();
  await expect(page.getByLabel('Buscar artistas, profesionales o eventos')).toHaveValue('bajista');
  await expectNoSeriousAxeViolations(page, testInfo);
  expect(runtime.failedRequests).toEqual([]);
  expect(runtime.consoleErrors).toEqual([]);
});

test('PW-PER-01-DISCOVERY reflows at an effective 320 CSS pixel viewport', async ({ page }, testInfo) => {
  test.skip(testInfo.project.name !== 'chromium-phone', 'Phone-specific zoom inspection.');
  // WCAG 1.4.10's 320 CSS pixel target represents 400% browser zoom on a
  // 1280-pixel desktop viewport while still exercising responsive breakpoints.
  await page.setViewportSize({ width: 320, height: 800 });
  await page.goto('/buscar');
  await expect(page.getByRole('heading', { level: 1 })).toBeVisible();
  const overflow = await page.evaluate(() => ({ width: document.documentElement.clientWidth, scrollWidth: document.documentElement.scrollWidth }));
  expect(overflow.scrollWidth).toBeLessThanOrEqual(overflow.width + 1);
  await expectNoSeriousAxeViolations(page, testInfo);
});

test('PW-PER-01-TICKET-OFFER distinguishes a guest hold from payment and issuance', async ({ page }, testInfo) => {
  let checkoutRequest;
  let idempotencyKey;
  await page.route('**/public/events/41/tickets', (route) => route.fulfill({ json: publicTicketStorefront }));
  await page.route('**/public/events/41/ticket-orders', async (route) => {
    checkoutRequest = route.request().postDataJSON();
    idempotencyKey = route.request().headers()['idempotency-key'];
    await route.fulfill({ json: publicTicketCheckout });
  });
  await page.route('**/public/events/41/ticket-orders/91', (route) => route.fulfill({ json: publicTicketCheckout }));

  await page.goto('/eventos/41/entradas');
  await expect(page.locator('main#main-content')).toHaveCount(1);
  await expect(page.getByRole('heading', { level: 1 })).toHaveText('Festival Sintético TDF');
  await expect(page.getByText(/General.*25[,.]00/)).toBeVisible();
  // Terms and refund policy start collapsed; the buyer can open each before accepting.
  const ticketTerms = page.getByRole('button', { name: /Términos de las entradas/ });
  const refundPolicy = page.getByRole('button', { name: /Política de reembolso/ });
  await expect(ticketTerms).toHaveAttribute('aria-expanded', 'false');
  await expect(refundPolicy).toHaveAttribute('aria-expanded', 'false');
  await ticketTerms.click();
  await expect(page.getByText('Aceptas el precio, las tarifas y las condiciones mostradas.')).toBeVisible();
  await refundPolicy.click();
  await expect(page.getByText('Reembolso total.')).toBeVisible();
  await page.getByLabel('Nombre completo').fill('Elena Paredes');
  await page.getByLabel('Correo').fill('per-01.elena@persona.test');
  await page.getByLabel(/Acepto los términos, las tarifas/).check();
  await page.getByRole('button', { name: 'Continuar al pago' }).click();

  await expect(page).toHaveURL(/\/eventos\/41\/orden\/91$/);
  await expect(page.getByText(/La orden no está pagada/)).toBeVisible();
  await expect(page.getByText(/no hay un método de pago en línea/)).toBeVisible();
  await expect(page.getByText(/Total:.*25[,.]50/)).toBeVisible();
  expect(checkoutRequest).toMatchObject({
    tierId: 8, quantity: 1, buyerName: 'Elena Paredes',
    buyerEmail: 'per-01.elena@persona.test', termsAccepted: true,
  });
  expect(idempotencyKey).toMatch(/^event-ticket-checkout-/);
  await expectNoSeriousAxeViolations(page, testInfo);
});

test('PW-PER-01-DOMO retries one truthful manual request in Ecuador time', async ({ page }, testInfo) => {
  const bookingPayloads = [];
  const bookingIdempotencyKeys = [];
  const heroVideoRequests = [];
  let bookingAttempts = 0;
  let authoritativeQuoteAttempts = 0;
  await page.addInitScript(() => {
    Object.defineProperty(HTMLMediaElement.prototype, 'paused', {
      configurable: true,
      get() {
        return this.getAttribute('data-test-playing') !== 'true';
      },
    });
    HTMLMediaElement.prototype.play = function play() {
      this.setAttribute('data-test-playing', 'true');
      this.dispatchEvent(new Event('play'));
      return Promise.resolve();
    };
    HTMLMediaElement.prototype.pause = function pause() {
      this.removeAttribute('data-test-playing');
      this.dispatchEvent(new Event('pause'));
    };
  });
  page.on('request', (request) => {
    if (new URL(request.url()).pathname.startsWith('/videos/')) heroVideoRequests.push(request.url());
  });
  let agendaAvailable = false;
  await page.route('**/directory/venues/7/upcoming-events', (route) => agendaAvailable
    ? route.fulfill({ json: [{ id: '71', title: 'Encuentro del Domo', startTime: '2030-01-16T15:00:00Z' }] })
    : route.fulfill({ status: 200, contentType: 'text/html', body: '<!doctype html><title>TDF</title>' }));
  await page.route('**/public/domo', (route) => route.fulfill({ json: publicDomoFallbackStorefront }));
  await page.route('**/public/domo/quotes', (route) => {
    authoritativeQuoteAttempts += 1;
    return route.fulfill({ status: 503, json: { message: 'La cotización autoritativa no debe ejecutarse.' } });
  });
  await page.route('**/services/catalog/public*', (route) => route.fulfill({
    json: {
      sceSchemaVersion: 1,
      sceRevision: 1,
      sceLocale: 'es',
      sceItems: [publicDomoFallbackService],
    },
  }));
  await page.route('**/bookings/public', async (route) => {
    if (route.request().method() !== 'POST') return route.fallback();
    bookingAttempts += 1;
    bookingPayloads.push(route.request().postDataJSON());
    bookingIdempotencyKeys.push(route.request().headers()['idempotency-key']);
    if (bookingAttempts === 1) {
      await route.fulfill({
        status: 503,
        contentType: 'application/json',
        body: JSON.stringify({ message: 'No pudimos confirmar la solicitud. Intenta nuevamente.' }),
      });
      return;
    }
    await route.fulfill({
      json: {
        bookingId: 321,
        title: publicDomoFallbackService.scName,
        startsAt: '2030-01-15T15:00:00Z',
        endsAt: '2030-01-15T23:00:00Z',
        status: 'Tentative',
        serviceOfferingId: publicDomoFallbackService.scId,
        serviceType: publicDomoFallbackService.scName,
        resources: [],
      },
    });
  });

  const storefrontReady = page.waitForResponse((response) =>
    new URL(response.url()).pathname === '/public/domo',
  );
  const catalogReady = page.waitForResponse((response) =>
    new URL(response.url()).pathname === '/services/catalog/public',
  );
  await page.goto('/domo-del-pululahua#cotizar');
  await Promise.all([storefrontReady, catalogReady]);
  const heroMediaControl = page.getByRole('button', { name: 'Reproducir fondo' });
  await expect(heroMediaControl).toBeVisible();
  await expect(heroMediaControl).toHaveAttribute('aria-pressed', 'false');
  expect((await heroMediaControl.boundingBox())?.height ?? 0).toBeGreaterThanOrEqual(44);
  expect(heroVideoRequests).toEqual([]);
  await heroMediaControl.click();
  const pauseHeroMedia = page.getByRole('button', { name: 'Pausar fondo' });
  await expect(pauseHeroMedia).toHaveAttribute('aria-pressed', 'true');
  await pauseHeroMedia.click();
  await expect(page.getByRole('button', { name: 'Reproducir fondo' })).toHaveAttribute('aria-pressed', 'false');
  await expect(page.getByRole('heading', { name: 'Solicitud de cotización' })).toBeVisible();
  const agenda = page.getByRole('region', { name: 'Agenda del Domo' });
  await expect(agenda.getByText(/No pudimos actualizar la agenda/)).toBeVisible({ timeout: 15_000 });
  agendaAvailable = true;
  await agenda.getByRole('button', { name: 'Reintentar' }).click();
  await expect(agenda.getByRole('link', { name: /Encuentro del Domo/ })).toHaveAttribute('href', '/eventos/71');
  const name = page.getByLabel('Nombre');
  const email = page.getByLabel('Correo');
  const phone = page.getByLabel('WhatsApp');
  await expect(name).toHaveAttribute('autocomplete', 'name');
  await expect(email).toHaveAttribute('autocomplete', 'email');
  await expect(phone).toHaveAttribute('autocomplete', 'tel');
  await name.fill('Elena Paredes');
  await email.fill('per-01.elena@persona.test');
  await page.getByLabel('Fecha y hora').fill('2030-01-15T10:00');

  const submit = page.getByRole('button', { name: 'Enviar solicitud manual' });
  const submitBox = await submit.boundingBox();
  expect(submitBox?.height ?? 0).toBeGreaterThanOrEqual(44);
  const failedAttempt = page.waitForResponse((response) =>
    response.request().method() === 'POST'
      && new URL(response.url()).pathname === '/bookings/public',
  );
  await submit.focus();
  await expect(submit).toBeFocused();
  await submit.press('Enter');
  expect((await failedAttempt).status()).toBe(503);
  // A 5xx never shows server text, even Spanish; the page keeps the generic retry sentence.
  await expect(page.getByRole('alert').filter({
    hasText: 'Tuvimos un problema. Inténtalo de nuevo en unos minutos.',
  })).toBeVisible();
  await expect(submit).toBeEnabled();

  const successfulAttempt = page.waitForResponse((response) =>
    response.request().method() === 'POST'
      && new URL(response.url()).pathname === '/bookings/public',
  );
  await submit.click();
  expect((await successfulAttempt).status()).toBe(200);
  await expect(page.getByRole('alert').filter({
    hasText: 'Solicitud enviada. Aún no está confirmada, no aparta el horario',
  })).toBeVisible();

  expect(bookingPayloads).toHaveLength(2);
  expect(bookingPayloads[0]).toMatchObject({
    pbFullName: 'Elena Paredes',
    pbEmail: 'per-01.elena@persona.test',
    pbServiceOfferingId: publicDomoFallbackService.scId,
    pbStartsAt: '2030-01-15T15:00:00Z',
    pbDurationMinutes: 480,
  });
  expect(bookingPayloads[0].pbNotes).toContain('Disponibilidad: por confirmar');
  expect(bookingPayloads[0].pbNotes).not.toContain('apartado');
  expect(bookingPayloads[1]).toEqual(bookingPayloads[0]);
  expect(bookingIdempotencyKeys).toHaveLength(2);
  expect(bookingIdempotencyKeys[0]).toMatch(/^service-booking-/);
  expect(bookingIdempotencyKeys[1]).toBe(bookingIdempotencyKeys[0]);
  expect(authoritativeQuoteAttempts).toBe(0);
  await expect(page.locator('body')).not.toContainText('fecha reservada');
  await expect(page.locator('body')).not.toContainText('pago confirmado');
  await expectNoSeriousAxeViolations(page, testInfo);
  await page.screenshot({ path: testInfo.outputPath('domo-manual-request-safe.png'), fullPage: true });
  if (testInfo.project.name === 'chromium-phone') {
    await page.setViewportSize({ width: 320, height: 800 });
    const reflow = await page.evaluate(() => ({
      width: document.documentElement.clientWidth,
      scrollWidth: document.documentElement.scrollWidth,
    }));
    expect(reflow.scrollWidth).toBeLessThanOrEqual(reflow.width + 1);
    await expectNoSeriousAxeViolations(page, testInfo);
  }
  if (testInfo.project.name === 'chromium-desktop') {
    const experienceNavigation = page.getByRole('navigation', { name: 'Experiencias del Domo' });
    for (const experience of ['Eventos', 'Música', 'Ceremonias']) {
      const experienceButton = experienceNavigation.getByRole('button', { name: experience });
      await experienceButton.click();
      await expect(experienceButton).toHaveAttribute('aria-pressed', 'true');
      await expectNoSeriousAxeViolations(page, testInfo);
    }
  }
});

test('PW-PER-01-BOOKING keeps legacy confirmation on customer-safe public actions', async ({ page }, testInfo) => {
  const bookingIdempotencyKeys = [];
  let bookingAttempts = 0;
  await page.route('**/services/catalog/public*', (route) => route.fulfill({
    json: {
      sceSchemaVersion: 1,
      sceRevision: 1,
      sceLocale: 'es',
      sceItems: [publicBookingService],
    },
  }));
  await page.route('**/engineers', (route) => route.fulfill({ json: [] }));
  await page.route('**/rooms/public', (route) => route.fulfill({ json: [] }));
  await page.route('**/bookings/public/availability?*', (route) => route.fulfill({
    json: {
      available: true,
      serviceOfferingId: publicBookingService.scId,
      startsAt: '2030-01-01T17:00:00Z',
      endsAt: '2030-01-01T18:00:00Z',
      resourceIds: [],
      resourceNames: [],
      quote: null,
    },
  }));
  await page.route('**/bookings/public', async (route) => {
    if (route.request().method() !== 'POST') return route.fallback();
    bookingAttempts += 1;
    bookingIdempotencyKeys.push(route.request().headers()['idempotency-key']);
    if (bookingAttempts === 1) {
      await route.fulfill({
        status: 503,
        contentType: 'application/json',
        body: JSON.stringify({ message: 'Synthetic ambiguous upstream response' }),
      });
      return;
    }
    await route.fulfill({
      json: {
        bookingId: 123,
        title: publicBookingService.scName,
        startsAt: '2030-01-01T17:00:00Z',
        endsAt: '2030-01-01T18:00:00Z',
        status: 'Tentative',
        serviceOfferingId: publicBookingService.scId,
        serviceType: publicBookingService.scName,
        resources: [],
      },
    });
  });

  const catalogReady = page.waitForResponse((response) =>
    new URL(response.url()).pathname === '/services/catalog/public',
  );
  const engineersReady = page.waitForResponse((response) =>
    new URL(response.url()).pathname === '/engineers',
  );
  const bookingEntry = '/reservar?service=synthetic-studio-session&utm_source=persona-booking#horario';
  await page.goto(bookingEntry);
  await Promise.all([catalogReady, engineersReady]);
  const encodedBookingEntry = encodeURIComponent(bookingEntry);
  await expect(page.getByRole('link', { name: 'Iniciar sesión' })).toHaveAttribute(
    'href',
    `/login?redirect=${encodedBookingEntry}`,
  );
  await expect(page.getByRole('link', { name: 'Crear cuenta' })).toHaveAttribute(
    'href',
    `/login?redirect=${encodedBookingEntry}&signup=1`,
  );
  await expect(page.getByText(/no necesitas cuenta/i).first()).toBeVisible();
  await expect(page.getByText(/crearemos tu acceso automáticamente/i)).toHaveCount(0);
  const fullNameInput = page.getByLabel('Nombre completo');
  await expect(fullNameInput).toBeVisible();
  await fullNameInput.fill('Elena Paredes');
  await page.getByLabel('Correo').fill('per-01.elena@persona.test');
  await page.getByRole('button', { name: 'Continuar' }).click();
  await page.getByLabel('Fecha y hora').fill('2030-01-01T12:00');
  const confirmBookingButton = page.getByRole('button', { name: 'Confirmar reserva' });
  const failedAttempt = page.waitForResponse((response) =>
    response.request().method() === 'POST'
      && new URL(response.url()).pathname === '/bookings/public',
  );
  await confirmBookingButton.click();
  expect((await failedAttempt).status()).toBe(503);
  await expect(confirmBookingButton).toBeEnabled();
  await confirmBookingButton.click();

  await expect(page.getByRole('heading', { name: 'Reserva enviada' })).toBeVisible();
  expect(bookingIdempotencyKeys).toHaveLength(2);
  expect(bookingIdempotencyKeys[0]).toMatch(/^service-booking-/);
  expect(bookingIdempotencyKeys[1]).toBe(bookingIdempotencyKeys[0]);
  await expect(page.getByText('Solicitud registrada')).toBeVisible();
  await expect(page.getByText(/Guarda el ID de reserva\./).first()).toBeVisible();
  await expect(page.getByText(/Revisa tu correo para la confirmación/)).toHaveCount(0);
  await expect(page.getByRole('link', { name: 'Ver mi reserva' })).toHaveCount(0);
  await expect(page.locator('a[href*="/estudio/calendario"]')).toHaveCount(0);
  await expect(page.getByRole('link', { name: 'Agregar a Google Calendar' })).toBeVisible();
  await expectNoSeriousAxeViolations(page, testInfo);
  await page.locator('main#main-content').focus();
  await page.evaluate(() => window.scrollTo(0, 0));
  await page.screenshot({ path: testInfo.outputPath('booking-customer-safe.png'), fullPage: true });
});

test('PW-PER-01-MARKETPLACE removes fake notification capture and persistent contact data', async ({ page }, testInfo) => {
  await page.addInitScript(() => {
    window.localStorage.setItem(
      'tdf-marketplace-buyer',
      JSON.stringify({ name: 'Elena Paredes', email: 'per-01.elena@persona.test', pref: 'email' }),
    );
  });
  await page.route('**/marketplace', (route) => {
    if (route.request().resourceType() === 'document') return route.fallback();
    return route.fulfill({ json: [] });
  });

  await page.goto('/marketplace');
  await expect(page.getByText('No encontramos resultados con estos filtros.')).toBeVisible();
  await expect(page.getByText('¿Te avisamos cuando vuelva a estar disponible?')).toHaveCount(0);
  await expect(page.getByRole('button', { name: 'Guardar contacto' })).toHaveCount(0);
  await expect(page.getByRole('link', { name: 'Explorar servicios de TDF' })).toBeVisible();
  const storage = await page.evaluate(() => ({
    persistent: window.localStorage.getItem('tdf-marketplace-buyer'),
    currentTab: window.sessionStorage.getItem('tdf-marketplace-buyer'),
  }));
  expect(storage.persistent).toBeNull();
  expect(storage.currentTab).toBeNull();
  await expectNoSeriousAxeViolations(page, testInfo);
  await page.locator('main#main-content').focus();
  await page.evaluate(() => window.scrollTo(0, 0));
  await page.screenshot({ path: testInfo.outputPath('marketplace-truthful-empty-state.png'), fullPage: true });
});

test('recovery keeps the result with the submitted address after editing or reopening', async ({ page }) => {
  let releaseFirst;
  const firstResponse = new Promise(resolve => { releaseFirst = resolve; });
  const emails = [];
  await page.route(/\/v1\/password-reset(?:\?.*)?$/, async route => {
    const { email } = route.request().postDataJSON();
    emails.push(email);
    if (email === 'first@persona.test') await firstResponse;
    if (email === 'a..b@persona.test') {
      await route.fulfill({ status: 400, contentType: 'text/plain', body: 'Invalid email address' });
    } else {
      await route.fulfill({ status: 200, body: '' });
    }
  });
  await page.goto('/login?recover=1&lang=es');
  const dialog = page.getByRole('dialog', { name: 'Recuperar acceso' });
  const email = dialog.getByRole('textbox');
  await email.fill('first@persona.test');
  await email.press('Enter');
  await expect.poll(() => emails.length).toBe(1);
  await dialog.getByRole('button', { name: 'Cerrar' }).click();
  await page.getByText('Recuperar acceso', { exact: true }).click();
  await email.fill('a..b@persona.test');
  const completed = page.waitForResponse(response =>
    new URL(response.url()).pathname === '/v1/password-reset'
      && response.request().method() === 'POST'
      && response.request().postDataJSON()?.email === 'first@persona.test');
  releaseFirst();
  expect((await completed).status()).toBe(200);
  await email.press('Enter');
  await expect(email).toHaveAccessibleDescription(/Escribe un correo válido/);
  await expect(email).toBeFocused();
  await expect(dialog.getByText(/Si el correo existe/)).toHaveCount(0);
  await email.fill('corrected@persona.test');
  await email.press('Enter');
  await expect(dialog.getByRole('alert')).toContainText('Si el correo existe');
  expect(emails).toEqual(['first@persona.test', 'a..b@persona.test', 'corrected@persona.test']);
});

for (const locale of ['es', 'en']) {
  test(`@critical PW-PER-RESET-OFFLINE ${locale} reset confirmation retains language`, async ({ page }) => {
    const en = locale === 'en';
    await page.addInitScript(language => localStorage.setItem('tdf-hq-ui/locale', language), locale);
    await page.route(/\/v1\/password-reset\/confirm$/, route => route.abort('failed'));
    await page.goto(`/reset?token=22222222-2222-4222-8222-222222222222&lang=${locale}`);
    await page.getByLabel(en ? 'New password' : 'Nueva contraseña', { exact: true }).fill('SyntheticValidPassword42!');
    await page.getByLabel(en ? 'Confirm password' : 'Confirmar contraseña', { exact: true }).fill('SyntheticValidPassword42!');
    await page.getByRole('button', { name: en ? 'Save password' : 'Guardar contraseña', exact: true }).click();
    await expect(page.getByRole('alert')).toContainText(en ? 'Could not connect' : 'No se pudo conectar');
    await expect(page).not.toHaveURL(/token=/);
  });
  test(`@critical PW-PER-LOCALE ${locale} signup and recovery retain language and destination`, async ({ page }, testInfo) => {
    const en = locale === 'en';
    await page.addInitScript(language => localStorage.setItem('tdf-hq-ui/locale', language), locale);
    await page.goto('/login?signup=1&intent=follow_artists&redirect=%2Ffans');
    await expect(page.locator('html')).toHaveAttribute('lang', locale);
    const signup = page.getByRole('dialog', { name: en ? 'Create account' : 'Crear cuenta' });
    await expect(signup).toBeVisible();
    await expect(signup.getByText(en ? /continue to “follow artists”/ : /continuarás con “seguir artistas”/)).toBeVisible();
    await expect(signup.getByRole('link', { name: en ? 'account terms' : 'términos de la cuenta', exact: true })).toHaveAttribute('href', en ? '/account/terms.html' : '/account/terms-es.html');
    // Clickwrap: no consent checkbox gates the CTA; the notice is tied to it.
    await expect(signup.getByRole('checkbox')).toHaveCount(0);
    const create = signup.getByRole('button', { name: en ? 'Create account and sign in' : 'Crear e ingresar', exact: true });
    await expect(create).toBeEnabled();
    await expect(create).toHaveAttribute('aria-describedby', 'signup-consent-notice');
    await expect(signup.locator('#signup-consent-notice')).toContainText(en ? 'By creating your account you accept' : 'Al crear tu cuenta aceptas');
    await expectNoSeriousAxeViolations(page, testInfo);
    await page.goto('/reset?redirect=%2Ffans');
    await expect(page.getByRole('heading', { name: en ? 'Incomplete link' : 'Enlace incompleto' })).toBeVisible();
    const recovery = page.getByRole('link', { name: en ? 'Request a new link' : 'Solicitar nuevo enlace', exact: true });
    await expect(recovery).toHaveAttribute('href', `/login?redirect=%2Ffans&recover=1&lang=${locale}`);
    await expectNoSeriousAxeViolations(page, testInfo);
    await recovery.click();
    const dialog = page.getByRole('dialog', { name: en ? 'Recover access' : 'Recuperar acceso' });
    await expect(dialog).toBeVisible();
    await expect(page).toHaveURL(/redirect=%2Ffans&recover=1/);
    let requestedDestination;
    let requestedLocale;
    await page.route(/\/v1\/password-reset(?:\?.*)?$/, route => {
      requestedDestination = new URL(route.request().url()).searchParams.get('redirect');
      requestedLocale = new URL(route.request().url()).searchParams.get('locale');
      expect(route.request().postDataJSON()).toEqual({ email: 'locale@persona.test' });
      return route.abort('failed');
    });
    const email = dialog.getByLabel(en ? 'Account email' : 'Correo asociado a tu cuenta');
    await email.fill('synthetic-invalid');
    await dialog.getByRole('button', { name: en ? 'Send link' : 'Enviar enlace' }).click();
    await expect(email).toBeFocused();
    await expect(email).toHaveAttribute('aria-invalid', 'true');
    await expect(email).toHaveAccessibleDescription(en ? /Enter a valid email/ : /Escribe un correo válido/);
    expect(requestedLocale).toBeUndefined();
    await expectNoSeriousAxeViolations(page, testInfo, '[role="dialog"][aria-labelledby="login-reset-dialog-title"]');
    await email.fill('locale@persona.test');
    await expect(email).toHaveAttribute('aria-invalid', 'false');
    await email.press('Enter');
    await expect(dialog.getByRole('alert')).toContainText(en ? 'Check your connection and try again' : 'Revisa tu conexión e inténtalo de nuevo');
    await expect(email).toHaveValue('locale@persona.test');
    expect(requestedDestination).toBe('/fans');
    expect(requestedLocale).toBe(locale);
    await expect(page.locator('#root')).toHaveAttribute('aria-hidden', 'true');
    await expect(dialog).toHaveAttribute('aria-modal', 'true');
    for (let step = 0; step < 5; step += 1) {
      await page.keyboard.press('Tab');
      await expect.poll(() => dialog.evaluate(node => node.contains(document.activeElement))).toBe(true);
    }
    // Measure the active modal. Its intentionally dimmed, inactive background
    // is measured in full after close; keep all rules/contrast thresholds.
    await expectNoSeriousAxeViolations(page, testInfo, '[role="dialog"][aria-labelledby="login-reset-dialog-title"]');
    await page.screenshot({ path: testInfo.outputPath(`recovery-${locale}.png`), fullPage: true });
    await dialog.getByRole('button', { name: en ? 'Close' : 'Cerrar', exact: true }).click();
    await expect(dialog).not.toBeVisible();
    await expect(page).toHaveURL(new RegExp(`/login\\?redirect=%2Ffans&lang=${locale}$`));
    await expect(page.locator('#root')).not.toHaveAttribute('aria-hidden', 'true');
    await expectNoSeriousAxeViolations(page, testInfo);
  });
}


for (const locale of ['es', 'en']) {
  test(`@critical PW-PER-POLICY ${locale} policy documents retain language and version`, async ({ page }, testInfo) => {
    const suffix = locale === 'es' ? '-es' : '';
    await page.goto(`/account/terms${suffix}.html`);
    await expect(page.locator('html')).toHaveAttribute('lang', locale === 'es' ? 'es-EC' : 'en');
    await expect(page.getByRole('heading', { level: 1 })).toHaveText(locale === 'es' ? 'Términos de la cuenta de TDF Records' : 'TDF Records Account Terms');
    await expect(page.locator('body')).toContainText('tdf-account-terms-v1');
    await expectNoSeriousAxeViolations(page, testInfo);
    await page.getByRole('navigation').getByRole('link', { name: locale === 'es' ? 'Privacidad' : 'Privacy', exact: true }).click();
    await expect(page).toHaveURL(new RegExp(`/account/privacy${suffix}\\.html$`));
    await expect(page.getByRole('heading', { level: 1 })).toHaveText(locale === 'es' ? 'Aviso de privacidad de la cuenta de TDF Records' : 'TDF Records Account Privacy Notice');
    await expectNoSeriousAxeViolations(page, testInfo);
    await page.getByRole('navigation').getByRole('link', { name: locale === 'es' ? 'English' : 'Español', exact: true }).click();
    await expect(page.locator('html')).toHaveAttribute('lang', locale === 'es' ? 'en' : 'es-EC');
  });
}

for (const locale of ['es', 'en']) {
  for (const failure of ['network', 'unauthorized']) {
    test(`@critical PW-PER-LOCALE-LOGIN ${locale} ${failure} preserves the selected language`, async ({ page }) => {
      const en = locale === 'en';
      await page.addInitScript(language => localStorage.setItem('tdf-hq-ui/locale', language), locale);
      await page.route('**/login', route => route.request().method() === 'POST'
        ? failure === 'network' ? route.abort('failed') : route.fulfill({ status: 401, body: '' })
        : route.continue());
      await page.goto('/login?redirect=%2Ffans');
      await page.getByLabel(en ? 'Username or email *' : 'Usuario o correo *').fill('synthetic@persona.test');
      await page.getByLabel(en ? 'Password *' : 'Contraseña *', { exact: true }).fill('fictional-password');
      await page.getByRole('button', { name: en ? 'Sign in' : 'Ingresar', exact: true }).click();
      const expected = failure === 'network'
        ? en ? 'Could not connect to the service' : 'No se pudo conectar con el servicio'
        : en ? 'Incorrect username or password' : 'Credenciales inválidas';
      await expect(page.getByRole('alert')).toContainText(expected, { timeout: 15000 });
      await expect(page).toHaveURL(/redirect=%2Ffans/);
      await expect(page.getByLabel(en ? 'Username or email *' : 'Usuario o correo *')).toHaveValue('synthetic@persona.test');
    });
  }
}
