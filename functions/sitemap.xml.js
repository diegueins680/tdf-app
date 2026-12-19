import { pathsInSitemap, publicPaths, renderSitemap } from './_shared/sitemap.mjs';

export async function onRequestGet(context) {
  try {
    const fixed = await context.env.ASSETS.fetch(new URL('/sitemap.xml', context.request.url));
    if (!fixed.ok) throw new Error(`Static sitemap answered ${fixed.status}.`);
    const xml = renderSitemap(await publicPaths(context.env, pathsInSitemap(await fixed.text())));
    return new Response(xml, {
      headers: { 'Content-Type': 'application/xml; charset=utf-8', 'Cache-Control': 'public, max-age=3600' },
    });
  } catch (error) {
    // Search engines keep the last good sitemap on a 503; a short one would drop pages.
    console.error('Sitemap unavailable:', error instanceof Error ? error.message : error);
    return new Response('Sitemap temporarily unavailable', {
      status: 503, headers: { 'Retry-After': '600', 'Cache-Control': 'no-store' },
    });
  }
}
