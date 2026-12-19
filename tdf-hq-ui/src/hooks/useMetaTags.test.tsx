import { act } from 'react';
import { createRoot } from 'react-dom/client';

import { useMetaTags } from './useMetaTags';

function Harness() {
  useMetaTags({
    title: 'Synthetic directory profile',
    description: 'Public SEO fixture',
    canonical: 'https://www.tdfrecords.net/directorio/synthetic-profile',
    ogImage: 'https://www.tdfrecords.net/artist-fallback.svg',
    structuredData: { '@context': 'https://schema.org', '@type': 'Person', name: 'Synthetic directory profile' },
  });
  return null;
}

(globalThis as typeof globalThis & { IS_REACT_ACT_ENVIRONMENT: boolean }).IS_REACT_ACT_ENVIRONMENT = true;

describe('useMetaTags directory SEO', () => {
  it('emits canonical, Open Graph, social preview, robots, and JSON-LD metadata', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const root = createRoot(container);
    try {
      await act(async () => root.render(<Harness />));
      expect(document.querySelector<HTMLLinkElement>('link[rel="canonical"]')?.href).toBe('https://www.tdfrecords.net/directorio/synthetic-profile');
      expect(document.querySelector<HTMLMetaElement>('meta[property="og:url"]')?.content).toBe('https://www.tdfrecords.net/directorio/synthetic-profile');
      expect(document.querySelector<HTMLMetaElement>('meta[name="twitter:card"]')?.content).toBe('summary_large_image');
      expect(document.querySelector<HTMLMetaElement>('meta[name="robots"]')?.content).toBe('index,follow,max-image-preview:large');
      expect(document.querySelector('script[type="application/ld+json"]')?.textContent).toContain('Synthetic directory profile');
    } finally {
      await act(async () => root.unmount());
      container.remove();
    }
  });

  it('keeps the title the page arrived with while its data loads', async () => {
    document.title = 'Skanka Fe · TDF Records';
    const Pending = () => { useMetaTags({ title: 'Artista', pending: true }); return null; };
    const root = createRoot(document.createElement('div'));
    await act(async () => root.render(<Pending />));
    expect(document.title).toBe('Skanka Fe · TDF Records');
    await act(async () => root.unmount());
  });

  it('replaces the structured data written at the edge, so a page is described once', async () => {
    const edge = document.createElement('script');
    edge.type = 'application/ld+json';
    edge.dataset['tdfEventPreview'] = '';
    document.head.appendChild(edge);
    const container = document.createElement('div');
    const root = createRoot(container);
    await act(async () => root.render(<Harness />));
    expect(document.querySelectorAll('script[type="application/ld+json"]')).toHaveLength(1);
    expect(edge.isConnected).toBe(false);
    await act(async () => root.unmount());
  });
});
