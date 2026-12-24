import { act } from 'react';
import { createRoot } from 'react-dom/client';
import { Link, MemoryRouter, Route, Routes } from 'react-router-dom';

import { useEdgeMetadataReset } from './useEdgeMetadataReset';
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

  it('does not leave a page\'s canonical address to the next page', async () => {
    const root = createRoot(document.createElement('div'));
    await act(async () => root.render(<Harness />));
    await act(async () => root.unmount());
    expect(document.querySelector('link[rel="canonical"]')).toBeNull();
    expect(document.querySelector('meta[property="og:url"]')).toBeNull();
    expect(document.querySelector('meta[name="description"]')).toBeNull();
  });

  it('drops the metadata the edge wrote for the first page once the app moves on', async () => {
    window.history.replaceState(null, '', '/tdf');
    delete document.documentElement.dataset['tdfPreviewPath'];
    document.head.insertAdjacentHTML('beforeend',
      '<link data-tdf-page-preview rel="canonical" href="https://www.tdfrecords.net/tdf" />'
      + '<meta data-tdf-page-preview name="description" content="Estudio" />');
    function Shell() {
      useEdgeMetadataReset();
      return (
        <Routes>
          <Route path="/tdf" element={<Link to="/records">Lanzamientos</Link>} />
          <Route path="/records" element={<p>Lanzamientos</p>} />
          <Route path="/directorio/x" element={<Harness />} />
        </Routes>
      );
    }
    const container = document.createElement('div');
    document.body.appendChild(container);
    const root = createRoot(container);
    await act(async () => root.render(<MemoryRouter initialEntries={['/tdf']}><Shell /></MemoryRouter>));
    expect(document.querySelector<HTMLLinkElement>('link[rel="canonical"]')?.href).toBe('https://www.tdfrecords.net/tdf');
    await act(async () => container.querySelector('a')?.click());
    expect(container.textContent).toBe('Lanzamientos');
    expect(document.querySelector('link[rel="canonical"]')).toBeNull();
    expect(document.querySelector('meta[name="description"]')).toBeNull();
    await act(async () => root.unmount());
    container.remove();
  });

  it('keeps the edge metadata a page claims, and the canonical address it sets on a later page', async () => {
    window.history.replaceState(null, '', '/tdf');
    delete document.documentElement.dataset['tdfPreviewPath'];
    document.head.insertAdjacentHTML('beforeend', '<link data-tdf-page-preview rel="canonical" href="https://www.tdfrecords.net/tdf" />');
    function Shell({ to }: { to: string }) {
      useEdgeMetadataReset();
      return <Routes><Route path="/tdf" element={<p>Estudio</p>} /><Route path="/directorio/x" element={<Harness />} /><Route path="*" element={<Link to={to}>ir</Link>} /></Routes>;
    }
    const root = createRoot(document.createElement('div'));
    await act(async () => root.render(<MemoryRouter initialEntries={['/directorio/x']}><Shell to="/tdf" /></MemoryRouter>));
    expect(document.querySelectorAll('link[rel="canonical"]')).toHaveLength(1);
    expect(document.querySelector<HTMLLinkElement>('link[rel="canonical"]')?.href).toBe('https://www.tdfrecords.net/directorio/synthetic-profile');
    await act(async () => root.unmount());
    expect(document.querySelector('link[rel="canonical"]')).toBeNull();
  });
});
