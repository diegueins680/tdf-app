import { servePagePreview } from '../_shared/page-preview.mjs';
import { loadClassified } from '../_shared/public-records.mjs';

export function onRequestGet(context) {
  return servePagePreview(context, () => loadClassified(context.env, String(context.params.slug ?? '').trim()));
}
