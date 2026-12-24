import { servePagePreview } from '../_shared/page-preview.mjs';
import { loadArtist } from '../_shared/public-records.mjs';

export function onRequestGet(context) {
  const reference = String(context.params.slugOrId ?? '').trim();
  // /artista/crear is the form that creates a profile, not an artist.
  if (reference === 'crear') return context.next();
  return servePagePreview(context, () => loadArtist(context.env, reference));
}
