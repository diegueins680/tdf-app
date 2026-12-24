import { loadCityEvents } from '../_shared/city-events.mjs';
import { servePagePreview } from '../_shared/page-preview.mjs';

export function onRequestGet(context) {
  return servePagePreview(context, () => loadCityEvents(context.env, String(context.params.city ?? '').trim().toLowerCase()));
}
