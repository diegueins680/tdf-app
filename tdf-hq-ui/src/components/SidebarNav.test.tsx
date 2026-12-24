import { jest } from '@jest/globals';
import { act, isValidElement } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { MemoryRouter } from 'react-router-dom';
import type { NavGroup } from './SidebarNav';
import { featureRegistry } from '../utils/featureRegistry';
import { COURSE_REGISTRATIONS_NAV_LABEL } from '../utils/navigationLabels';
import { expectNoSeriousAccessibilityViolations } from '../test/accessibility';

const session = {
  username: 'admin',
  displayName: 'Admin',
  roles: ['admin'],
  featureFlags: [] as string[],
  modules: ['admin', 'crm', 'label', 'ops', 'scheduling', 'school', 'invoicing', 'internships'],
};

const chatUnreadCount = { unreadCount: 0 };

jest.unstable_mockModule('../session/SessionContext', () => ({
  useSession: () => ({
    session,
  }),
  getStoredSessionToken: () => null,
}));

jest.unstable_mockModule('../hooks/useChatUnreadCount', () => ({
  useChatUnreadCount: () => chatUnreadCount,
}));

// The store entry depends on two cached reads of the seller API; here the
// answer is given directly (the reads themselves: useMerchSellerAccess.test.tsx).
const sellerAccess = { value: false };
jest.unstable_mockModule('../hooks/useMerchSellerAccess', () => ({
  useMerchSellerAccess: () => sellerAccess.value,
}));

jest.unstable_mockModule('../hooks/useNavigationPreferences', () => ({
  useNavigationPreferences: () => ({
    query: { data: [] },
    update: { mutate: jest.fn(), mutateAsync: jest.fn() },
    visit: { mutate: jest.fn() },
  }),
}));

const {
  default: SidebarNav,
  formatUnreadBadgeContent,
  NAV_GROUPS,
  SIDEBAR_NAV_HIGHLIGHTED_LABEL_STYLE,
  SIDEBAR_NAV_ICON_LAYOUT,
  SIDEBAR_NAV_NO_RESULTS_BOUNDARY_NAME,
  SIDEBAR_NAV_UNREAD_BADGE_DISPLAY,
  SidebarNavErrorBoundary,
} = await import('./SidebarNav');

const flushPromises = () => new Promise<void>((resolve) => setTimeout(resolve, 0));

const setInputValue = (input: HTMLInputElement, value: string) => {
  const descriptor = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value');
  if (descriptor?.set) {
    descriptor.set.call(input, value);
  } else {
    input.value = value;
  }
  input.dispatchEvent(new Event('input', { bubbles: true }));
  input.dispatchEvent(new Event('change', { bubbles: true }));
};

const getGroupIconFontSize = (icon: NavGroup['icon']): unknown => {
  if (!isValidElement(icon)) return undefined;
  return (icon.props as { sx?: { fontSize?: unknown } }).sx?.fontSize;
};

const renderNav = async (container: HTMLElement, initialEntry: string) => {
  let root: Root | null = createRoot(container);

  await act(async () => {
    root?.render(
      <MemoryRouter
        initialEntries={[initialEntry]}
      >
        <SidebarNav open />
      </MemoryRouter>,
    );
    await flushPromises();
  });

  return {
    cleanup: async () => {
      if (!root) return;
      await act(async () => {
        root?.unmount();
        await flushPromises();
      });
      root = null;
      document.body.removeChild(container);
    },
  };
};

const setSearchFilter = async (container: HTMLElement, value: string) => {
  const input = container.querySelector<HTMLInputElement>('input[aria-label="Buscar sección"]');
  if (!input) throw new Error('Sidebar search input not found');

  await act(async () => {
    setInputValue(input, value);
    await flushPromises();
  });
};

describe('SidebarNav', () => {
  beforeAll(() => {
    (globalThis as unknown as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT = true;
  });

  beforeEach(() => {
    window.localStorage.clear();
    chatUnreadCount.unreadCount = 0;
    session.featureFlags = [];
  });

  it('gives every usable standalone feature a unique menu destination in its registered group', () => {
    const items = NAV_GROUPS.flatMap(group => group.items);
    expect(new Set(items.map(item => item.path)).size).toBe(items.length);
    expect(items.every(item => !/[:*]/.test(item.path))).toBe(true);
    for (const feature of featureRegistry) {
      const route = feature.webRoute;
      if (!route || /[:*]/.test(route) || feature.technical || feature.id === 'access-requests.create' || ['incomplete', 'broken'].includes(feature.maturity)) continue;
      expect(items.filter(item => item.path === route)).toHaveLength(1);
    }
    for (const route of ['/admin/directorio', '/admin/artistas-enriquecimiento', '/admin/merch', '/label/ddex', '/musica/biblioteca']) {
      expect(items.some(item => item.path === route)).toBe(true);
    }
    expect(items.some(item => item.path === '/mi-artista')).toBe(true);
    expect(items.some(item => item.path === '/label/releases/nuevo')).toBe(true);
    expect(items.some(item => item.path === '/oauth/google-drive/callback')).toBe(false);
    expect(items.some(item => item.path === '/pagos/retorno')).toBe(false);
    expect(items.some(item => item.path === '/solicitudes-acceso/nueva')).toBe(false);
    expect(items.some(item => item.path === '/solicitudes-acceso')).toBe(true);
  });

  it('makes artist enrichment and directory review discoverable in the rendered admin menu', async () => {
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderNav(container, '/admin/directorio');
    try {
      await setSearchFilter(container, 'enriquecimiento');
      expect(container.querySelector('a[href="/admin/artistas-enriquecimiento"]')?.textContent).toContain('Enriquecimiento de artistas');
      await setSearchFilter(container, 'directorio');
      expect(container.querySelector('a[href="/admin/directorio"]')).not.toBeNull();
    } finally { await cleanup(); }
  });

  it('uses current session flags for newly available feature links and removes them when disabled', async () => {
    const container = document.createElement('div'); document.body.appendChild(container);
    session.featureFlags = ['operations_enabled'];
    const { cleanup } = await renderNav(container, '/dashboard/operations');
    try {
      await setSearchFilter(container, 'Centro de operaciones');
      expect(container.querySelector('a[href="/dashboard/operations"]')).not.toBeNull();
    } finally { await cleanup(); }
    session.featureFlags = [];
    const hidden = document.createElement('div'); document.body.appendChild(hidden);
    const view = await renderNav(hidden, '/fans');
    try {
      await setSearchFilter(hidden, 'Centro de operaciones');
      expect(hidden.querySelector('a[href="/dashboard/operations"]')).toBeNull();
    } finally { await view.cleanup(); }
  });

  it('keeps every top-level group icon on the shared compact-size contract', () => {
    /**
     * @precondition top-level nav group icons are React elements with MUI sx props.
     * @invariant every group header icon uses the same compact pixel dimension.
     * @postcondition any ad hoc per-group fontSize drift fails this contract.
     */
    const iconSizesByGroup = NAV_GROUPS.map((group) => [group.title, getGroupIconFontSize(group.icon)]);

    expect(iconSizesByGroup).toEqual(
      NAV_GROUPS.map((group) => [group.title, SIDEBAR_NAV_ICON_LAYOUT.groupHeaderIconSizePx]),
    );
  });

  it('caps unread badge content through the named compact-display contract', () => {
    /**
     * @precondition unread counts are positive integers by the time badge
     * content is formatted.
     * @invariant the exact-count ceiling and overflow label stay in sync.
     * @postcondition one count past the ceiling renders the overflow label.
     */
    const { maxExactCount, overflowLabel } = SIDEBAR_NAV_UNREAD_BADGE_DISPLAY;

    expect(Number.isSafeInteger(maxExactCount)).toBe(true);
    expect(maxExactCount).toBeGreaterThan(0);
    expect(overflowLabel).toBe(`${maxExactCount}+`);
    expect(formatUnreadBadgeContent(maxExactCount)).toBe(maxExactCount);
    expect(formatUnreadBadgeContent(maxExactCount + 1)).toBe(overflowLabel);
  });

  it('renders chat overflow badges with the compact-display contract', async () => {
    chatUnreadCount.unreadCount = SIDEBAR_NAV_UNREAD_BADGE_DISPLAY.maxExactCount + 1;

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderNav(container, '/chat');

    try {
      expect(container.textContent).toContain(SIDEBAR_NAV_UNREAD_BADGE_DISPLAY.overflowLabel);
    } finally {
      await cleanup();
    }
  });

  it('keeps search highlight emphasis in a named positive font-weight contract', () => {
    /**
     * @invariant highlighted label emphasis is represented by a safe integer
     * style contract rather than an inline magic number.
     */
    expect(Number.isSafeInteger(SIDEBAR_NAV_HIGHLIGHTED_LABEL_STYLE.matchFontWeight)).toBe(true);
    expect(SIDEBAR_NAV_HIGHLIGHTED_LABEL_STYLE.matchFontWeight).toBeGreaterThan(0);
  });

  it('renders a bounded fallback when the no-results subtree fails', async () => {
    const consoleError = jest.spyOn(console, 'error').mockImplementation(() => undefined);
    const container = document.createElement('div');
    document.body.appendChild(container);
    let root: Root | null = createRoot(container);

    const ThrowingChild = () => {
      throw new Error('No-results subtree failure');
    };

    try {
      await act(async () => {
        root?.render(
          <SidebarNavErrorBoundary boundaryName={SIDEBAR_NAV_NO_RESULTS_BOUNDARY_NAME}>
            <ThrowingChild />
          </SidebarNavErrorBoundary>,
        );
        await flushPromises();
      });

      expect(container.textContent).toContain('No pudimos mostrar esta sección.');
      expect(consoleError).toHaveBeenCalled();
    } finally {
      if (root) {
        await act(async () => {
          root?.unmount();
          await flushPromises();
        });
        root = null;
      }
      document.body.removeChild(container);
      consoleError.mockRestore();
    }
  });

  it('hides default shortcut duplicates until there are actual recent admin destinations', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderNav(container, '/configuracion/inscripciones-curso');

    try {
      expect(container.textContent).not.toContain('ATAJOS');
      expect(container.querySelector('a[href="/inicio"]')).toBeNull();
      expect(container.querySelector('a[href="/crm/contactos"]')).toBeNull();
      expect(container.querySelector('a[href="/configuracion/inscripciones-curso"]')).not.toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('keeps the current admin page out of shortcuts so navigation does not repeat the active destination', async () => {
    window.localStorage.setItem(
      'tdf-quick-nav-recents',
      JSON.stringify(['/configuracion/inscripciones-curso', '/configuracion/usuarios-admin']),
    );

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderNav(container, '/configuracion/inscripciones-curso');

    try {
      const currentLinks = Array.from(
        container.querySelectorAll<HTMLAnchorElement>('a[href="/configuracion/inscripciones-curso"]'),
      );

      expect(container.textContent).toContain('ATAJOS');
      expect(currentLinks).toHaveLength(1);
      expect(currentLinks[0]?.textContent).toContain(COURSE_REGISTRATIONS_NAV_LABEL);
      expect(currentLinks[0]?.getAttribute('aria-current')).toBe('page');
    } finally {
      await cleanup();
    }
  });

  it('leaves out groups the viewer cannot use instead of showing them locked', async () => {
    const roles = session.roles; const modules = session.modules;
    session.roles = ['fan']; session.modules = [];
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderNav(container, '/fans');
    try {
      expect(container.textContent).not.toContain('No tienes acceso a esta sección');
      expect(container.textContent).not.toContain('Solicitar acceso');
      expect(container.textContent).not.toContain('ADMIN');
    } finally { session.roles = roles; session.modules = modules; await cleanup(); }
  });

  it('shows an admin one entry per page family and finds each page by name through search', async () => {
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderNav(container, '/configuracion/logs');
    try {
      const system = container.querySelector('a[href="/configuracion/actividad"]');
      expect(system?.textContent).toContain('Sistema');
      expect(system?.getAttribute('aria-current')).toBe('page');
      expect(container.querySelector('a[href="/configuracion/logs"]')).toBeNull();
      expect(container.querySelector('a[href="/configuracion/usuarios-admin"]')?.textContent).toContain('Usuarios y permisos');
      expect(container.querySelector('a[href="/configuracion/roles-permisos"]')).toBeNull();
      expect(container.querySelector('a[href="/crm/leads"]')).toBeNull();
      expect(container.querySelector('a[href="/estudio/ordenes"]')).toBeNull();
      expect(container.querySelector('a[href="/buscar"]')).toBeNull();
      expect(container.querySelector('a[href="/manual"]')).toBeNull();
      await setSearchFilter(container, 'logs');
      expect(container.querySelector('a[href="/configuracion/logs"]')?.textContent).toContain('Logs');
      await setSearchFilter(container, 'manual');
      expect(container.querySelector('a[href="/manual"]')).not.toBeNull();
    } finally { await cleanup(); }
  });

  it('lists the calendar but not the internal studio pages for an artist', async () => {
    const roles = session.roles; const modules = session.modules;
    session.roles = ['Artist']; session.modules = ['scheduling'];
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderNav(container, '/estudio/calendario');
    try {
      expect(container.querySelector('a[href="/estudio/calendario"]')?.textContent).toContain('Calendario');
      for (const path of ['/estudio/ordenes', '/estudio/pipelines', '/estudio/reportes', '/estudio/campanas/tdf-sessions-domo']) {
        expect(container.querySelector(`a[href="${path}"]`)).toBeNull();
      }
      await setSearchFilter(container, 'pipelines');
      expect(container.querySelector('a[href="/estudio/pipelines"]')).not.toBeNull();
    } finally { session.roles = roles; session.modules = modules; await cleanup(); }
  });

  it('lists globalMenu:false destinations only through search or while they are open', async () => {
    const searchOnly = NAV_GROUPS.flatMap(group => group.items).filter(item => item.searchOnly).map(item => item.path);
    expect(searchOnly).toContain('/mi-tienda');
    expect(searchOnly).not.toContain('/admin/directorio');
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderNav(container, '/admin/merch');
    try {
      expect(container.querySelector('a[href="/admin/merch"]')).not.toBeNull();
      await setSearchFilter(container, '/mi-tienda');
      expect(container.querySelector('a[href="/mi-tienda"]')).not.toBeNull();
    } finally { await cleanup(); }
  });

  it('lists "Mi tienda" after "Mis perfiles y anuncios" for an account that sells, without a search', async () => {
    const roles = session.roles; const modules = session.modules;
    session.roles = ['fan']; session.modules = [];
    const container = document.createElement('div'); document.body.appendChild(container);
    const without = await renderNav(container, '/mis-clasificados');
    try {
      expect(container.querySelector('a[href="/mis-clasificados"]')).not.toBeNull();
      expect(container.querySelector('a[href="/mi-tienda"]')).toBeNull();
    } finally { await without.cleanup(); }
    sellerAccess.value = true;
    const withStore = document.createElement('div'); document.body.appendChild(withStore);
    const { cleanup } = await renderNav(withStore, '/mis-clasificados');
    try {
      const links = Array.from(withStore.querySelectorAll('a[href]')).map((link) => link.getAttribute('href'));
      expect(links.indexOf('/mi-tienda')).toBe(links.indexOf('/mis-clasificados') + 1);
      expect(withStore.querySelector('a[href="/mi-tienda"]')?.textContent).toContain('Mi tienda');
    } finally { sellerAccess.value = false; session.roles = roles; session.modules = modules; await cleanup(); }
  });

  it('keeps support and tool links collapsed away from the active admin section', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderNav(container, '/configuracion/inscripciones-curso');

    try {
      expect(container.textContent).toContain('ADMIN');
      expect(container.textContent).toContain('HERRAMIENTAS');
      expect(container.textContent).toContain('AYUDA');
      expect(container.querySelector('a[href="/configuracion/inscripciones-curso"]')).not.toBeNull();
      expect(container.querySelector('a[href="/manual"]')).toBeNull();
      expect(container.querySelector('a[href="/docs"]')).toBeNull();
      expect(container.querySelector('a[href="/herramientas/chatkit"]')).toBeNull();
      expect(container.querySelector('a[href="/herramientas/token-admin"]')).toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('trims search text before toggling shortcut and filtered-result state', async () => {
    window.localStorage.setItem(
      'tdf-quick-nav-recents',
      JSON.stringify(['/configuracion/usuarios-admin']),
    );

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderNav(container, '/configuracion/inscripciones-curso');

    try {
      expect(container.textContent).toContain('ATAJOS');
      expect(container.querySelector('a[href="/configuracion/usuarios-admin"]')).not.toBeNull();

      await setSearchFilter(container, '   ');
      expect(container.textContent).toContain('ATAJOS');
      expect(container.textContent).not.toContain('Sin coincidencias.');

      await setSearchFilter(container, '  USUARIOS  ');
      expect(container.textContent).not.toContain('ATAJOS');
      expect(container.querySelector('a[href="/configuracion/usuarios-admin"]')).not.toBeNull();
      expect(container.querySelector('a[href="/configuracion/inscripciones-curso"]')).toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('has no serious automated accessibility violations in the expanded navigation', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderNav(container, '/inicio');
    try {
      await expectNoSeriousAccessibilityViolations(container);
    } finally {
      await cleanup();
    }
  });
});
