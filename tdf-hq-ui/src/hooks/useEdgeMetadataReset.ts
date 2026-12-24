import { useLayoutEffect } from 'react';
import { useLocation } from 'react-router-dom';

const EDGE_TAGS = 'head [data-tdf-page-preview], head [data-tdf-event-preview]';

/**
 * The edge writes the metadata of the page a visitor first opens. Once the app
 * moves to another path, that description and canonical address are no longer
 * true, so they go. A layout effect runs before every page's own useMetaTags,
 * which then describes the new page.
 */
export function useEdgeMetadataReset() {
  const { pathname } = useLocation();
  useLayoutEffect(() => {
    const edgePath = (document.documentElement.dataset['tdfPreviewPath'] ??= pathname);
    if (pathname !== edgePath) document.querySelectorAll(EDGE_TAGS).forEach((tag) => tag.remove());
  }, [pathname]);
}
