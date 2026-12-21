import { expect, test } from '@playwright/test';
import axe from 'axe-core';

async function inspectField(page, input) {
  await expect(input).toHaveAttribute('aria-invalid', 'true');
  const helper = await input.getAttribute('aria-describedby');
  expect(helper).toBeTruthy();
  await expect(page.locator(`[id="${helper}"]`)).not.toBeEmpty();
  // Contrast is meaningful once MUI's floating label/color transitions settle.
  // Keep the actual WCAG rules and report offending nodes on persistent failure.
  await expect.poll(() => input.evaluate(node => node.closest('.MuiFormControl-root')
    .getAnimations({ subtree: true }).filter(animation => animation.playState === 'running').length)).toBe(0);
  await page.addScriptTag({ content: axe.source });
  expect(await input.evaluate(async node => (await globalThis.axe.run(node.closest('.MuiFormControl-root'), {
    runOnly: { type: 'tag', values: ['wcag2a', 'wcag2aa', 'wcag21aa', 'wcag22aa'] },
  })).violations.map(v => ({ id: v.id, impact: v.impact, nodes: v.nodes.map(n => ({ target: n.target, summary: n.failureSummary })) })))).toEqual([]);
}

async function showField(input) {
  await expect(async () => {
    await input.evaluate(node => node.scrollIntoView({ block: 'center', behavior: 'instant' }));
    await expect(input).toBeInViewport({ ratio: 1, timeout: 500 });
    expect(await input.evaluate(node => {
      const rect = node.getBoundingClientRect();
      return node.contains(document.elementFromPoint(rect.x + rect.width / 2, rect.y + rect.height / 2));
    })).toBe(true);
  }).toPass({ timeout: 8000 });
}

test('course prices retain exact cents with decimal entry and invalid drafts survive reload @critical @mobile-flow', async ({ page, baseURL }, info) => {
  const writes = [], origin = new URL(baseURL).origin;
  const metadata = { slug: 'sintetico-nov-2030', title: 'Curso sintético', subtitle: 'Fixture', format: 'Presencial', duration: 'Una sesión', price: 25.5,
    currency: 'USD', capacity: 16, sessions: [{ label: 'Sesión sintética', date: '2030-11-20' }], syllabus: [{ title: 'Tema sintético', topics: ['Tema'] }],
    daws: [], includes: [], instructorName: 'Instructor sintético', instructorBio: '', instructorAvatarUrl: '', sessionStartHour: 15, sessionDurationHours: 2 };
  await page.route('**/*', async route => {
    const request = route.request(), url = new URL(request.url());
    if (!['fetch', 'xhr'].includes(request.resourceType())) return url.origin === origin ? route.continue() : route.abort();
    const path = url.pathname.replace(/^\/api(?=\/)/, '');
    if (request.method() === 'POST' && (['/session/onboarding/reconcile', '/radio/presence'].includes(path) || /^\/navigation\/preferences\/[^/]+\/visit$/.test(path))) return route.fulfill({ json: {} });
    if (request.method() === 'DELETE' && path === '/radio/presence') return route.fulfill({ status: 204 });
    if (request.method() !== 'GET') {
      const body = request.postDataJSON(); writes.push({ path, method: request.method(), body });
      expect(path).toBe('/admin/courses'); expect(request.method()).toBe('POST');
      expect(body).not.toHaveProperty('priceInput'); expect(body).not.toHaveProperty('priceInputError');
      expect(body.priceCents).toBe(4099); metadata.price = 40.99;
      return route.fulfill({ json: metadata });
    }
    const preferences = { locale: 'es', currency: 'USD', timezone: 'America/Guayaquil' };
    if (path === '/session') return route.fulfill({ json: { username: 'synthetic-admin', displayName: 'Admin sintético', partyId: 42, roles: ['Admin'], modules: ['admin'], featureFlags: [], preferences } });
    if (path === '/session/preferences') return route.fulfill({ json: preferences });
    if (path === '/health') return route.fulfill({ json: { status: 'ok', db: 'ok' } });
    if (path.startsWith('/public/courses/')) return route.fulfill({ json: metadata });
    if (path.startsWith('/catalogs/')) return route.fulfill({ json: { catalogs: [], items: [] } });
    return route.fulfill({ json: [] });
  });
  await page.goto('/configuracion/cursos');
  const price = page.getByRole('textbox', { name: 'Precio (USD)', exact: true });
  await expect(price).toHaveValue('25.50');
  await price.fill('25,505'); await inspectField(page, price);
  const publish = page.getByRole('button', { name: 'Publicar curso', exact: true });
  await expect(publish).toBeDisabled(); expect(writes).toEqual([]);
  await expect.poll(() => page.evaluate(() => JSON.parse(localStorage.getItem('tdf-course-builder-draft') ?? '{}').priceInput)).toBe('25,505');
  expect(await page.evaluate(() => JSON.parse(localStorage.getItem('tdf-course-builder-draft')).priceCents)).toBeUndefined();
  await page.reload(); await expect(price).toHaveValue('25,505'); await expect(publish).toBeDisabled();
  await price.fill('40,99'); await expect(price).toHaveAttribute('aria-invalid', 'false');
  await publish.click(); await page.getByRole('button', { name: 'Sí, publicar', exact: true }).click();
  await expect.poll(() => writes.length).toBe(1);
  await expect.poll(() => page.evaluate(() => localStorage.getItem('tdf-course-builder-draft'))).toBeNull();
  await page.reload(); await expect(price).toHaveValue('40.99');
  await showField(price); await page.screenshot({ path: info.outputPath('course-price-decimals.png') });
  expect(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth)).toBe(true);
  expect(writes).toHaveLength(1);
});

for (const locale of ['es', 'en']) {
  test(`booking transfer errors identify the reference and preserve rejected evidence for retry (${locale}) @critical @mobile-flow`, async ({ page, baseURL }, info) => {
    const en = locale === 'en';
    await page.addInitScript(language => localStorage.setItem('tdf-hq-ui/locale', language), locale);
    const writes = [], origin = new URL(baseURL).origin; let evidenceAttempts = 0;
    const serviceId = '22222222-2222-4222-8222-222222222222';
    const quote = { policyVersion: 'synthetic-policy', currency: 'USD', durationMinutes: 60, subtotalMinor: 5000, taxMinor: 0,
      totalMinor: 5000, depositMinor: 2500, balanceMinor: 2500, depositBps: 5000, termsVersion: 'synthetic-terms' };
    const checkout = { booking: { bookingId: 456, title: 'Sesión sintética', startsAt: '2030-11-20T17:00:00Z', endsAt: '2030-11-20T18:00:00Z', status: 'Tentative', serviceOfferingId: serviceId, serviceType: 'Práctica sintética', resources: [] },
      checkoutId: 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa', lookupToken: 'synthetic-booking-capability', paymentStatus: 'awaiting_payment', fulfillmentStatus: 'on_hold',
      holdExpiresAt: '2030-11-20T16:15:00Z', quote, paymentMethods: ['bank_transfer'], manualPayment: null };
    await page.route('**/*', async route => {
      const request = route.request(), url = new URL(request.url());
      if (!['fetch', 'xhr'].includes(request.resourceType())) return url.origin === origin ? route.continue() : route.abort();
      const path = url.pathname.replace(/^\/api(?=\/)/, '');
      if (request.method() !== 'GET') {
        const body = request.postDataJSON(); writes.push({ path, method: request.method(), body });
        if (path === '/bookings/public/checkout') { expect(body.pbcTermsAccepted).toBe(true); return route.fulfill({ json: checkout }); }
        expect(request.headers()['x-order-lookup-token']).toBe('synthetic-booking-capability');
        if (path === '/bookings/public/orders/456/manual-payment') return route.fulfill({ json: { ...checkout, manualPayment: { paymentMethod: 'bank_transfer', status: 'awaiting_evidence' } } });
        expect(path).toBe('/bookings/public/orders/456/manual-payment/evidence'); expect(body.customerReference).toBe('REF-SYNTHETIC-77');
        evidenceAttempts += 1;
        if (evidenceAttempts === 1) return route.fulfill({ status: 503, json: { error: 'Synthetic evidence rejection; no payment confirmed' } });
        return route.fulfill({ json: { ...checkout, manualPayment: { paymentMethod: 'bank_transfer', status: 'submitted' } } });
      }
      if (path === '/bookings/public/orders/456') {
        expect(request.headers()['x-order-lookup-token']).toBe(checkout.lookupToken);
        return route.fulfill({ json: { ...checkout, manualPayment: { paymentMethod: 'bank_transfer', status: 'submitted' } } });
      }
      if (path === '/session') return route.fulfill({ status: 401, json: {} });
      if (path === '/health') return route.fulfill({ json: { status: 'ok', db: 'ok' } });
      if (path === '/services/catalog/public') return route.fulfill({ json: { sceSchemaVersion: 1, sceRevision: 1, sceLocale: 'es', sceItems: [{
        scId: serviceId, scCode: 'dj-booth-practice', scName: 'Práctica sintética', scNameEs: 'Práctica sintética', scNameEn: 'Synthetic session',
        scKind: 'dj-practice', scPricingModel: 'hourly', scRateCents: 5000, scCurrency: 'USD', scBillingUnit: 'hour', scDefaultDurationMinutes: 60, scRequiresEngineer: false, scDefaultResources: [], scActive: true, scSortOrder: 1,
      }] } });
      if (path === '/bookings/public/availability') return route.fulfill({ json: { available: true, quote } });
      if (path.startsWith('/catalogs/')) return route.fulfill({ json: { catalogs: [], items: [] } });
      if (path.startsWith('/reviews/')) return route.fulfill({ json: { items: [], summary: { count: 0, average: 0 }, nextCursor: null } });
      return route.fulfill({ json: [] });
    });
    await page.goto('/reservar?service=dj-booth-practice');
    const contact = page.getByTestId('public-booking-card');
    await expect(contact.getByRole('combobox')).toContainText(en ? 'Synthetic session' : 'Práctica sintética');
    await expect(page.getByRole('heading', { name: en ? 'Service reviews' : 'Reseñas del servicio' })).toBeVisible();
    await contact.getByRole('button', { name: en ? 'Continue' : 'Continuar', exact: true }).click();
    await expect(contact.getByRole('textbox', { name: en ? 'Full name' : 'Nombre completo', exact: true }))
      .toHaveAccessibleDescription(en ? 'Enter your name to continue.' : 'Agrega tu nombre para continuar.');
    await page.getByRole('textbox', { name: en ? 'Full name' : 'Nombre completo', exact: true }).fill('Contacto sintético');
    await page.getByRole('textbox', { name: en ? 'Email' : 'Correo', exact: true }).fill('contact@example.test');
    await page.getByRole('button', { name: en ? 'Continue' : 'Continuar', exact: true }).click();
    await page.getByLabel(en ? /^Date and time/ : /^Fecha y hora/).fill('2030-11-20T12:00');
    await page.getByLabel(en ? 'Duration (min)' : 'Duración (min)', { exact: true }).fill('60');
    await page.getByRole('checkbox', { name: en ? 'Accept booking price and policy' : 'Aceptar precio y política de reserva', exact: true }).check();
    await page.getByRole('button', { name: en ? 'Create order and hold time' : 'Crear orden y retener horario', exact: true }).click();
    await expect(page.getByText(en ? 'Order created · deposit pending' : 'Orden creada · depósito pendiente', { exact: true })).toBeVisible();
    expect(writes[0].body.pbcServiceOfferingId).toBe(serviceId);
    await page.getByRole('button', { name: en ? 'Register a bank transfer' : 'Registrar transferencia', exact: true }).click();
    const dialog = page.getByRole('dialog', { name: en ? 'Register a bank transfer' : 'Registrar transferencia bancaria', exact: true });
    const reference = dialog.getByRole('textbox', { name: en ? 'Bank reference or receipt number' : 'Referencia o comprobante bancario', exact: true });
    await expect(reference).toBeFocused();
    await reference.fill('aa'); await reference.press('Tab'); await inspectField(page, reference);
    const submit = dialog.getByRole('button', { name: en ? 'Submit for review' : 'Enviar para revisión', exact: true });
    await expect(submit).toBeDisabled(); expect(evidenceAttempts).toBe(0);
    await showField(reference); await page.screenshot({ path: info.outputPath('booking-transfer-reference-error.png') });
    await reference.fill('  REF-SYNTHETIC-77  '); await submit.click();
    await expect(dialog.getByText(en ? 'We couldn’t send the reference. Payment is still unconfirmed.' : 'No pudimos enviar la referencia. No se confirmó ningún pago.', { exact: true })).toBeVisible();
    await expect(reference).toHaveValue('  REF-SYNTHETIC-77  ');
    await submit.click(); await expect(dialog).toBeHidden();
    expect(evidenceAttempts).toBe(2); expect(writes).toHaveLength(4);
    expect(writes[2].body).toEqual(writes[3].body);
    await expect(page.getByText(en ? /We received your reference/ : /Referencia recibida. Permanece pendiente/)).toBeVisible();
    await page.getByRole('link', { name: en ? 'Track this order' : 'Seguir esta orden' }).click();
    await expect(page.getByRole('heading', { name: en ? 'Your order status' : 'Estado de tu orden' })).toBeVisible();
    await expect(page.getByText(en ? 'Deposit pending' : 'Depósito pendiente', { exact: true })).toBeVisible();
    await expect(page.getByText(en ? 'Service: on hold' : 'Servicio: en espera', { exact: true })).toBeVisible();
    await expect(page.getByText(en ? /We received your bank reference/ : /La referencia bancaria fue recibida/)).toBeVisible();
    await page.getByRole('button', { name: en ? 'Check again' : 'Verificar de nuevo' }).click();
    await expect(page.getByRole('button', { name: en ? 'Check again' : 'Verificar de nuevo' })).toBeEnabled();
    const statusCard = page.locator('.MuiCard-root').filter({
      has: page.getByRole('heading', { name: en ? 'Your order status' : 'Estado de tu orden' }),
    });
    await statusCard.screenshot({ path: info.outputPath('booking-order-tracking.png') });
    expect(writes).toHaveLength(4);
    expect(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth)).toBe(true);
  });
}
