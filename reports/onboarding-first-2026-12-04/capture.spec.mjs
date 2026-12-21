import { test, expect } from '@playwright/test';
import fs from 'node:fs/promises';
import path from 'node:path';

const offering = {
  scId: '22222222-2222-4222-8222-222222222222', scCode: 'dj-booth-practice', scName: 'Práctica en DJ Booth',
  scNameEs: 'Práctica en DJ Booth', scNameEn: 'DJ Booth practice',
  scCategoryId: '77777777-7777-4777-8777-777777777777', scKind: 'dj-practice',
  scPricingModelId: '44444444-4444-4444-8444-444444444444', scPricingModel: 'hourly',
  scRateCents: 5000, scCurrency: 'USD', scCurrencyId: '55555555-5555-4555-8555-555555555555',
  scBillingUnit: 'hour', scTaxRateCode: 'ec-iva-standard', scDefaultDurationMinutes: 30,
  scRequiresEngineer: false, scDefaultResources: [], scSortOrder: 20, scActive: true,
};

const out = process.env.UX_AUDIT_CAPTURE;
if (!out) throw new Error('Set UX_AUDIT_CAPTURE to an output directory.');
async function fieldObservation(page, field) {
  return {
    focused: await field.evaluate(node => node === document.activeElement),
    invalid: await field.getAttribute('aria-invalid'),
    timing: await page.evaluate(() => window.uxTiming),
  };
}

test('recovery and booking contact evidence', async ({ page, baseURL }, info) => {
  const origin = new URL(baseURL).origin;
  const data = { resetRequests: 0 };
  await page.addInitScript(() => {
    window.uxTiming = { lcp: null, cls: 0 };
    new PerformanceObserver(list => {
      for (const entry of list.getEntries()) window.uxTiming.lcp = entry.startTime;
    }).observe({ type: 'largest-contentful-paint', buffered: true });
    new PerformanceObserver(list => {
      for (const entry of list.getEntries()) if (!entry.hadRecentInput) window.uxTiming.cls += entry.value;
    }).observe({ type: 'layout-shift', buffered: true });
  });
  await page.route('**/*', route => {
    const request = route.request();
    const url = new URL(request.url());
    if (!['xhr', 'fetch'].includes(request.resourceType())) {
      return url.origin === origin ? route.continue() : route.abort();
    }
    if (url.pathname.endsWith('/password-reset')) {
      data.resetRequests++;
      return route.fulfill({ status: 400, contentType: 'text/plain', body: 'Invalid email address' });
    }
    if (url.pathname.endsWith('/health')) return route.fulfill({ json: { status: 'ok' } });
    if (url.pathname.endsWith('/session')) return route.fulfill({ status: 401, json: {} });
    if (url.pathname.endsWith('/services/catalog/public')) {
      return route.fulfill({ json: { sceSchemaVersion: 1, sceRevision: 1, sceLocale: 'es', sceItems: [offering] } });
    }
    return route.fulfill({ json: [] });
  });
  await page.goto('/login?recover=1&redirect=%2Ffans');
  const dialog = page.getByRole('dialog');
  const input = dialog.getByRole('textbox');
  await expect(input).toBeVisible();
  await input.fill('synthetic-invalid');
  await dialog.getByRole('button', { name: 'Enviar enlace' }).click();
  await expect(dialog.getByText(/Revisa tu conexión|Escribe un correo válido/)).toBeVisible();
  const base = path.join(out, info.project.name);
  await fs.mkdir(base, { recursive: true });
  await dialog.screenshot({ path: path.join(base, 'recovery.png'), animations: 'disabled' });
  data.recovery = { text: await dialog.innerText(), ...await fieldObservation(page, input) };
  await page.goto('/reservar');
  await page.getByLabel('Nombre completo').fill('Persona sintética');
  const email = page.getByRole('textbox', { name: 'Correo', exact: true });
  await email.fill('synthetic-invalid');
  await page.getByRole('button', { name: 'Continuar', exact: true }).click();
  await expect(page.getByText('Ingresa un correo válido para identificar tu reserva.')).toBeVisible();
  await page.locator('form').filter({ has: email }).screenshot({ path: path.join(base, 'booking.png'), animations: 'disabled' });
  data.booking = await fieldObservation(page, email);
  await fs.writeFile(path.join(base, 'observations.json'), JSON.stringify(data, null, 2) + '\n');
});
