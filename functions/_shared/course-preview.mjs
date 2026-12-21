import { PUBLIC_ORIGIN, safeAbsoluteImage } from './event-preview.mjs';

const SAFE_COURSE_SLUG = /^[a-z0-9](?:[a-z0-9-]{0,78}[a-z0-9])?$/;
const DEFAULT_DESCRIPTION = 'Programa presencial de TDF Records con cupos limitados, práctica guiada y seguimiento del instructor.';

export function isSafeCourseSlug(value) {
  return SAFE_COURSE_SLUG.test(String(value ?? ''));
}

function escapeHtml(value) {
  return String(value ?? '')
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')
    .replaceAll("'", '&#39;');
}

// Share-preview tags for a public course page. Throws when the course has no
// title, so the caller serves the untouched app shell instead.
export function renderCourseMetadata(course, slug, origin = PUBLIC_ORIGIN) {
  if (!isSafeCourseSlug(slug)) throw new Error('Course slug is not valid.');
  const title = String(course?.title ?? '').trim().slice(0, 180);
  if (!title) throw new Error('Public course title is missing.');
  const description = (String(course.subtitle ?? '').trim() || DEFAULT_DESCRIPTION).slice(0, 300);
  const canonical = new URL(`/curso/${slug}`, origin).toString();
  const image = safeAbsoluteImage(course.instructorAvatarUrl, origin)
    ?? new URL('/tdf-app-icon-1024.png', origin).toString();
  const tags = [
    `<meta data-tdf-course-preview property="og:type" content="website" />`,
    `<meta data-tdf-course-preview property="og:title" content="${escapeHtml(title)}" />`,
    `<meta data-tdf-course-preview property="og:description" content="${escapeHtml(description)}" />`,
    `<meta data-tdf-course-preview property="og:image" content="${escapeHtml(image)}" />`,
    `<meta data-tdf-course-preview property="og:image:alt" content="${escapeHtml(title)}" />`,
    `<meta data-tdf-course-preview property="og:url" content="${escapeHtml(canonical)}" />`,
    `<meta data-tdf-course-preview name="twitter:card" content="summary_large_image" />`,
    `<meta data-tdf-course-preview name="twitter:title" content="${escapeHtml(title)}" />`,
    `<meta data-tdf-course-preview name="twitter:description" content="${escapeHtml(description)}" />`,
    `<meta data-tdf-course-preview name="twitter:image" content="${escapeHtml(image)}" />`,
    `<meta data-tdf-course-preview name="description" content="${escapeHtml(description)}" />`,
    `<link data-tdf-course-preview rel="canonical" href="${escapeHtml(canonical)}" />`,
  ].join('\n    ');
  return { title, description, canonical, image, tags };
}

export function injectCoursePreview(html, preview) {
  const withoutManaged = html.replace(/\s*<(?:meta|link)[^>]*data-tdf-course-preview[^>]*>/gi, '');
  const withTitle = withoutManaged.replace(
    /<title>[\s\S]*?<\/title>/i,
    () => `<title>${escapeHtml(preview.title)} · TDF Records</title>`,
  );
  return withTitle.replace(/<head(?:\s[^>]*)?>/i, (head) => `${head}\n    ${preview.tags}`);
}
