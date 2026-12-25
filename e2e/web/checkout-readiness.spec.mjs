import { expect, test } from '@playwright/test';

// Synthetic transport: no payment, inventory mutation or account request reaches a service.
for (const locale of ['es', 'en']) {
  test(`The event page buys tickets through the public ticket page only (${locale}) @critical`, async ({ page, baseURL }) => {
    let intents = 0;
    const origin = new URL(baseURL).origin;
    const preferences = { locale, currency: 'USD', timezone: 'America/Guayaquil' };
    await page.addInitScript((language) => localStorage.setItem('tdf-locale', language), locale);
    await page.route('**/*', async (route) => {
      const request = route.request();
      const url = new URL(request.url());
      if (!['fetch', 'xhr'].includes(request.resourceType())) {
        return url.origin === origin ? route.continue() : route.abort('blockedbyclient');
      }
      const path = url.pathname.replace(/^\/api(?=\/)/, '');
      if (path === '/session') return route.fulfill({ json: {
        username: 'synthetic-buyer', displayName: 'Comprador sintético', partyId: 42,
        roles: ['Admin', 'Customer'], modules: [], featureFlags: [], preferences,
      } });
      if (path === '/session/preferences') return route.fulfill({ json: preferences });
      if (path === '/health') return route.fulfill({ json: { status: 'ok', db: 'ok' } });
      const event = {
        eventId: '9999', eventOrganizerPartyId: '999', eventTitle: 'Synthetic Checkout',
        eventStart: '2030-12-01T20:00:00Z', eventArtists: [], eventPublicListable: true,
        eventTicketPurchaseEnabled: true, eventCurrency: 'USD',
      };
      if (path === '/social-events/events') return route.fulfill({ json: [event] });
      if (path === '/social-events/events/9999') return route.fulfill({ json: event });
      if (path === '/social-events/events/9999/ticket-sale') return route.fulfill({ status: 403, json: {} });
      if (path === '/social-events/events/9999/ticket-tiers') return route.fulfill({ json: [{
        ticketTierId: '9999', ticketTierEventId: '9999', ticketTierCode: 'GENERAL',
        ticketTierName: 'General', ticketTierPriceCents: 500, ticketTierCurrency: 'USD',
        ticketTierQuantityTotal: 100, ticketTierQuantitySold: 0, ticketTierActive: true,
      }] });
      if (path === '/public/events/9999/tickets') return route.fulfill({ json: {
        eventId: 9999, title: 'Synthetic Checkout', description: null,
        startsAt: '2030-12-01T20:00:00Z', endsAt: null, timezone: 'America/Guayaquil',
        venueName: null, venueAddress: null, checkoutAvailable: true, unavailableReason: null,
        policy: {
          policyVersion: 'synthetic-v1', currency: 'USD', buyerFeeBps: 200, organizerFeeBps: 200, taxBps: 0,
          holdMinutes: 15, termsVersion: 'synthetic-terms-v1', termsSummary: 'Condiciones sintéticas.',
          refundPolicy: 'Reembolso total.', transferAllowed: true,
        },
        tiers: [{ tierId: 9999, code: 'GENERAL', name: 'General', description: null, unitPriceMinor: 500,
          currency: 'USD', remaining: 100, salesStart: null, salesEnd: null, transfersAllowed: true }],
      } });
      if (path === '/social-events/stripe/create-payment-intent') {
        intents++;
        return route.fulfill({ status: 503, json: { error: 'Unexpected payment request' } });
      }
      if (path.startsWith('/catalogs/')) return route.fulfill({ json: { catalogs: [], items: [] } });
      return route.fulfill({ json: [] });
    });
    await page.goto('/social/eventos?city=Quito');
    const card = page.getByRole('link', { name: 'Ver evento Synthetic Checkout', exact: true });
    await expect(card).toBeVisible();
    await expect(page.getByText('Invitar', { exact: true })).toHaveCount(0);
    await expect(page.getByRole('link', { name: 'Comprar entradas' })).toHaveCount(0);
    await expect(page.getByText('Finanzas del evento', { exact: true })).toHaveCount(0);
    await card.click();
    await expect(page).toHaveURL(/\/social\/eventos\/9999$/);
    await expect(page.locator('a[href="/social/eventos?city=Quito"]')).toHaveAccessibleName('Eventos');
    // A signed-in visitor gets the same purchase flow as everyone else, never the Stripe dialog.
    await page.getByRole('link', { name: 'Comprar entradas', exact: true }).click();
    await expect(page).toHaveURL(/\/eventos\/9999\/entradas$/);
    await expect(page.getByText(locale === 'es' ? 'Elige tus entradas' : 'Choose tickets', { exact: true })).toBeVisible();
    await expect(page.getByRole('dialog')).toHaveCount(0);
    expect(intents).toBe(0);
  });
}
