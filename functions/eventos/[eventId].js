import { injectEventPreview, isSafeEventId, renderEventMetadata } from '../_shared/event-preview.mjs';
import { fetchPublicApi } from '../_shared/page-preview.mjs';

// A wrong or withdrawn event link still gets the app, which shows its own
// "No encontramos este evento" page with a way back to the events list. The
// status tells crawlers the truth; the shell carries no event data at all.
function appShell(asset, status) {
  const headers = new Headers(asset.headers);
  headers.set('Cache-Control', 'no-store');
  headers.set('X-Robots-Tag', 'noindex, follow');
  return new Response(asset.body, { status: asset.ok ? status : asset.status, headers });
}

export async function onRequest(context) {
  const eventId = String(context.params.eventId ?? '').trim();
  if (!isSafeEventId(eventId)) return appShell(await context.next(), 404);

  const [assetResponse, eventResponse] = await Promise.all([
    context.next(),
    fetchPublicApi(context.env, `/directory/events/${eventId}`, 'tdf-pages-event-preview/1.0').catch(() => null),
  ]);

  if (!eventResponse) return appShell(assetResponse, 503);
  if (!eventResponse.ok) {
    return appShell(assetResponse, eventResponse.status === 404 || eventResponse.status === 403 ? 404 : 503);
  }

  // A body that never arrives (timeout, dropped connection) or is not JSON is
  // the API failing, not the event going away: say "try again", not "gone".
  let event;
  try {
    event = await eventResponse.json();
  } catch {
    return appShell(assetResponse, 503);
  }

  let preview;
  try {
    preview = renderEventMetadata(event, eventId);
  } catch {
    return appShell(assetResponse, 404);
  }

  try {
    const html = injectEventPreview(await assetResponse.text(), preview);
    const headers = new Headers(assetResponse.headers);
    headers.set('Content-Type', 'text/html; charset=utf-8');
    // Visibility can be revoked at any moment. Never let an edge cache keep a
    // formerly public title, venue, image, or schedule available afterwards.
    headers.set('Cache-Control', 'no-store');
    headers.set('Vary', 'Accept-Encoding');
    return new Response(html, { status: assetResponse.status, headers });
  } catch {
    return new Response('Not found', {
      status: 404,
      headers: { 'Cache-Control': 'no-store' },
    });
  }
}
