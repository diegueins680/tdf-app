import { servePagePreview } from '../_shared/page-preview.mjs';
import { loadDirectoryProfile } from '../_shared/public-records.mjs';

export function onRequestGet(context) {
  return servePagePreview(context, () => loadDirectoryProfile(context.env, String(context.params.slug ?? '').trim()));
}
