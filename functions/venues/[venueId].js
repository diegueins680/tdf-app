import { servePagePreview } from '../_shared/page-preview.mjs';
import { loadVenue } from '../_shared/public-records.mjs';

export function onRequestGet(context) {
  const id = String(context.params.venueId ?? '').trim();
  // The app sends this older address to /domo-del-pululahua.
  if (id === 'domo-del-pululahua') return Response.redirect(new URL('/domo-del-pululahua', context.request.url).toString(), 301);
  return servePagePreview(context, () => loadVenue(context.env, id));
}
