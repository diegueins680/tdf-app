import { injectCoursePreview, isSafeCourseSlug, renderCourseMetadata } from '../_shared/course-preview.mjs';

// Share previews for /curso/:slug. The preview is an enhancement: whatever
// goes wrong (unknown course, API down, unexpected payload) the visitor still
// gets the app shell, which shows its own "course not open" state.
export async function onRequest(context) {
  const assetResponse = await context.next();
  const slug = String(context.params.slug ?? '').trim().toLowerCase();
  const contentType = assetResponse.headers.get('Content-Type') ?? '';
  if (context.request.method !== 'GET' || !isSafeCourseSlug(slug) || !contentType.includes('text/html')) {
    return assetResponse;
  }
  const fallback = assetResponse.clone();
  try {
    const apiBase = String(context.env.PUBLIC_API_BASE ?? 'https://api.tdfrecords.net').replace(/\/$/, '');
    const courseResponse = await fetch(`${apiBase}/public/courses/${slug}`, {
      headers: { Accept: 'application/json', 'User-Agent': 'tdf-pages-course-preview/1.0' },
    });
    if (!courseResponse.ok) return fallback;
    const preview = renderCourseMetadata(await courseResponse.json(), slug);
    const html = injectCoursePreview(await assetResponse.text(), preview);
    const headers = new Headers(assetResponse.headers);
    headers.set('Content-Type', 'text/html; charset=utf-8');
    headers.delete('Content-Length');
    // A course can be renamed or closed at any time; do not let an edge cache keep the old preview.
    headers.set('Cache-Control', 'no-store');
    return new Response(html, { status: assetResponse.status, headers });
  } catch {
    return fallback;
  }
}
