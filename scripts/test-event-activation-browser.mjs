import { expect } from '@playwright/test';

// Uses an empty mobile context and the real Vite, Servant and PostgreSQL fixture.
export async function verifyEventActivation({ context, config, origin, result }) {
  if (config.api !== 'http://127.0.0.1:18886' || origin !== 'http://127.0.0.1:5206') throw new Error('Local fixture only');
  const page = await context.newPage();
  const eventId = '919143004';
  const rsvp = config.api + '/social-events/events/' + eventId + '/rsvp';
  let writes = 0;
  page.on('request', request => {
    if (request.url() === rsvp && request.method() === 'PUT') writes += 1;
  });
  await page.goto(origin + '/eventos/' + eventId + '?utm_source=tdf_web&utm_campaign=event_rsvp');
  const going = page.getByRole('button', { name: 'Voy', exact: true });
  await going.click({ timeout: 30000 });
  const dialog = page.getByRole('dialog', { name: /crear cuenta/i });
  await dialog.locator('input[autocomplete="email"]').fill('activation.visitor@persona.test');
  await dialog.locator('input[autocomplete="new-password"]').fill('synthetic-activation-password-141');
  const receipt = page.waitForResponse(response => response.url() === rsvp && response.request().method() === 'PUT');
  await dialog.getByRole('button', { name: 'Crear e ingresar', exact: true }).click();
  const response = await receipt;
  expect(response.status()).toBe(200);
  expect((await response.json()).rsvpStatus).toBe('accepted');
  await expect(going).toHaveAttribute('aria-pressed', 'true');
  await page.reload();
  await expect(going).toHaveAttribute('aria-pressed', 'true', { timeout: 30000 });
  const artist = page.getByRole('link', { name: 'Quito Sur', exact: true });
  await expect(artist).toHaveAttribute('href', '/a/' + config.activationArtist, { timeout: 30000 });
  expect(writes).toBe(1);
  await artist.click();
  await page.getByRole('button', { name: 'Seguir a Quito Sur', exact: true }).click({ timeout: 30000 });
  await expect(page.getByRole('button', { name: 'Dejar de seguir a Quito Sur', exact: true })).toBeVisible({ timeout: 30000 });
  result.assertions.push('Phone guest RSVP survives signup and reload exactly once, then the fan explicitly follows the credited public artist');
  result.activation = { writes, status: 'accepted', followed: true };
}
