import i18n from '../i18n';
import { jest } from '@jest/globals';
import { act } from 'react';
import { waitFor } from '@testing-library/dom';
import { createRoot, type Root } from 'react-dom/client';
import { MemoryRouter } from 'react-router-dom';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { expectNoSeriousAccessibilityViolations } from '../test/accessibility';

let activeSession: {
  username: string;
  displayName: string;
  roles: string[];
  partyId: number;
} | null = null;
const logoutMock = jest.fn();

jest.unstable_mockModule('../session/SessionContext', () => ({
  // The session menu's account dialog loads the API client, which reads these.
  getStoredSessionToken: () => null,
  getActiveSession: () => activeSession,
  useSession: () => ({
    session: activeSession,
    loading: false,
    login: jest.fn(),
    logout: logoutMock,
    setApiToken: jest.fn(),
  }),
}));



// The session menu's account dialog has its own suite and needs providers this shell test does not mount.
jest.unstable_mockModule('./AccountDialog', () => ({ default: () => null }));

jest.unstable_mockModule('./BrandLogo', () => ({
  default: () => <span>TDF Records</span>,
}));

jest.unstable_mockModule('./events/UpcomingEventsCarousel', () => ({
  EVENTS_PATH: '/social/eventos',
  default: () => null,
}));

jest.unstable_mockModule('./SidebarNav', () => ({
  default: ({ onNavigate }: { onNavigate?: () => void }) => (
    <nav aria-label="Navegación de la aplicación"><a href="/admin/directorio" onClick={(event) => { event.preventDefault(); onNavigate?.(); }}>Revisar directorio</a></nav>
  ),
}));

jest.unstable_mockModule('./NotificationBell', () => ({
  default: () => <button type="button" aria-label="Notificaciones">campana</button>,
}));

const { default: PublicBranding } = await import('./PublicBranding');
const { useQuietPublicShell } = await import('../utils/publicShellQuiet');
const { ThemeModeContext } = await import('../theme/themeModeContext');

// The invitation to TDF Mobile only appears while the published manifest confirms open access.
const openChannel = { capacity: 'available', verifiedAt: new Date(Date.now() - 60_000).toISOString(), validUntil: new Date(Date.now() + 86_400_000).toISOString() };
const openDistribution = {
  ios: { ...openChannel, status: 'testflight_external', url: 'https://testflight.apple.com/join/7k3VE2JJ' },
  android: { ...openChannel, status: 'closed_testing', admission: 'direct', url: 'https://play.google.com/apps/testing/com.tdf.records' },
};
const serveDistribution = (distribution: unknown) => {
  global.fetch = jest.fn<typeof fetch>().mockResolvedValue({ ok: true, json: async () => distribution } as Response);
};
beforeEach(() => serveDistribution(openDistribution));

const flushPromises = () => new Promise<void>((resolve) => setTimeout(resolve, 0));

const renderBranding = async (container: HTMLElement, route: string | { pathname: string; state: { mobileInvitation: boolean } }) => {
  let root: Root | null = createRoot(container);
  await act(async () => {
    root?.render(
      <QueryClientProvider client={new QueryClient({ defaultOptions: { queries: { retry: false } } })}>
        <MemoryRouter initialEntries={[route]}>
          <PublicBranding>
            <div>Contenido publico</div>
          </PublicBranding>
        </MemoryRouter>
      </QueryClientProvider>,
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

const linkHrefByText = (container: HTMLElement, label: string) => {
  const banner = container.querySelector<HTMLElement>('[aria-label="Opciones para visitantes desde Instagram"]');
  if (!banner) throw new Error('Instagram banner not found');
  const link = Array.from(banner.querySelectorAll<HTMLAnchorElement>('a')).find(
    (candidate) => candidate.textContent?.trim() === label,
  );
  if (!link) throw new Error(`Link not found: ${label}`);
  return link.getAttribute('href');
};

describe('PublicBranding', () => {
  beforeAll(() => {
    (globalThis as unknown as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT = true;
  });

  beforeEach(async () => {
    await i18n.changeLanguage('es');
    activeSession = null;
    logoutMock.mockClear();
    window.sessionStorage.clear();
  });

  it('shows service and course links for Instagram-tagged traffic', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderBranding(container, '/tdf?utm_source=instagram');

    try {
      expect(container.textContent).toContain('TDF desde Instagram');
      expect(container.textContent).toContain('Reservas, cursos y clases en un solo lugar.');
      expect(linkHrefByText(container, 'Reservar servicios')).toBe(
        '/reservar?utm_source=instagram&utm_medium=social&utm_campaign=instagram_public_links',
      );
      expect(linkHrefByText(container, 'Inscribirme: cursos')).toBe(
        '/curso/produccion-musical?utm_source=instagram&utm_medium=social&utm_campaign=instagram_public_links',
      );
      expect(linkHrefByText(container, 'Clases de prueba')).toBe(
        '/trials?utm_source=instagram&utm_medium=social&utm_campaign=instagram_public_links',
      );
    } finally {
      await cleanup();
    }
  });

  it('keeps the Instagram links visible for the rest of the browser session', async () => {
    const firstContainer = document.createElement('div');
    document.body.appendChild(firstContainer);
    const first = await renderBranding(firstContainer, '/tdf?utm_source=ig');
    await first.cleanup();

    const secondContainer = document.createElement('div');
    document.body.appendChild(secondContainer);
    const second = await renderBranding(secondContainer, '/records');

    try {
      expect(secondContainer.textContent).toContain('TDF desde Instagram');
    } finally {
      await second.cleanup();
    }
  });

  it('does not show Instagram-specific links for normal public traffic', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderBranding(container, '/tdf');

    try {
      expect(container.textContent).not.toContain('TDF desde Instagram');
      expect(container.textContent).not.toContain('Reservar servicios');
    } finally {
      await cleanup();
    }
  });

  it('tells a visitor on a public page when the connection drops', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderBranding(container, '/eventos/141/entradas');
    const notice = () => container.querySelector('[role="alert"]')?.closest('.MuiCollapse-root');

    try {
      expect(notice()?.textContent).toContain('Sin conexión');
      expect(notice()?.classList.contains('MuiCollapse-hidden')).toBe(true);
      await act(async () => {
        window.dispatchEvent(new Event('offline'));
        await flushPromises();
      });
      expect(notice()?.classList.contains('MuiCollapse-hidden')).toBe(false);
    } finally {
      await cleanup();
    }
  });

  it('keeps the header row to five destinations', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderBranding(container, '/tdf');

    try {
      const nav = container.querySelector('nav[aria-label="Navegación principal"]');
      const paths = Array.from(nav?.querySelectorAll<HTMLAnchorElement>('a') ?? []).map((link) => link.getAttribute('href'));
      expect(paths).toEqual(['/social/eventos', '/tdf', '/fans', '/marketplace', '/reservar']);
      expect(container.querySelector('a[href="/buscar"][aria-label="Buscar"]')).not.toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('offers exactly one events entry in the main navigation', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderBranding(container, '/buscar');

    try {
      const nav = container.querySelector('nav');
      const eventLinks = Array.from(nav?.querySelectorAll<HTMLAnchorElement>('a[href="/social/eventos"]') ?? []);
      expect(eventLinks).toHaveLength(1);
      expect(Array.from(nav?.querySelectorAll('a') ?? []).filter((link) => /event/i.test(link.textContent ?? ''))).toHaveLength(1);
    } finally {
      await cleanup();
    }
  });

  it('provides semantic landmarks and a keyboard skip target', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderBranding(container, '/tdf');

    try {
      const skipLink = container.querySelector<HTMLAnchorElement>('a[href="#main-content"]');
      const main = container.querySelector<HTMLElement>('main#main-content');
      expect(skipLink?.textContent).toContain('Saltar al contenido principal');
      expect(main?.getAttribute('tabindex')).toBe('-1');
      expect(container.querySelector('header')).not.toBeNull();
      expect(container.querySelector('nav[aria-label="Navegación principal"]')).not.toBeNull();
      expect(container.querySelector('footer')).not.toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('shows the session menu instead of a login action for authenticated visitors', async () => {
    activeSession = {
      username: 'fabro',
      displayName: 'Fabro',
      roles: ['artist'],
      partyId: 42,
    };
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderBranding(container, '/fans');

    try {
      expect(container.textContent).not.toContain('Ingresar');
      const sessionButton = container.querySelector<HTMLButtonElement>(
        'button[aria-label="Abrir menú de sesión"]',
      );
      expect(sessionButton).not.toBeNull();

      await act(async () => {
        sessionButton?.dispatchEvent(new MouseEvent('click', { bubbles: true }));
        await flushPromises();
      });

      expect(document.body.textContent).toContain('Cerrar sesión');
      const logoutItem = Array.from(document.body.querySelectorAll<HTMLElement>('[role="menuitem"]'))
        .find((item) => item.textContent?.includes('Cerrar sesión'));
      expect(logoutItem).not.toBeUndefined();

      await act(async () => {
        logoutItem?.dispatchEvent(new MouseEvent('click', { bubbles: true }));
        await flushPromises();
      });

      expect(logoutMock).toHaveBeenCalledTimes(1);
    } finally {
      await cleanup();
    }
  });

  it('has no critical or serious automated accessibility violations', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderBranding(container, '/tdf');

    try {
      await expectNoSeriousAccessibilityViolations(container);
    } finally {
      await cleanup();
    }
  });
});

it('does not duplicate profile recruitment with a generic mobile banner', async () => {
  Object.defineProperty(navigator, 'userAgent', { configurable: true, value: 'Android' });
  const container = document.createElement('div'); document.body.appendChild(container);
  const view = await renderBranding(container, '/artista/demo');
  try {
    await waitFor(() => expect(container.querySelector('main aside[aria-label="TDF Mobile"]')).toBeTruthy());
    expect(container.querySelectorAll('main aside[aria-label="TDF Mobile"]').length).toBe(1);
    expect(Array.from(container.querySelectorAll('button')).some(button => button.textContent === 'Ahora no')).toBe(false);
  } finally { await view.cleanup(); }
});
it('places the signup invitation before public destination content inside main', async () => {
  activeSession = { username: 'tester', displayName: 'Tester', roles: ['fan'], partyId: 1 };
  const container = document.createElement('div'); document.body.appendChild(container);
  const view = await renderBranding(container, { pathname: '/fans', state: { mobileInvitation: true } });
  try {
    await waitFor(() => expect(container.querySelector('main aside[aria-label="TDF Mobile"]')).toBeTruthy());
    const invitation = container.querySelector('main aside[aria-label="TDF Mobile"]')!;
    const content = Array.from(container.querySelectorAll('main div')).find(node => node.textContent === 'Contenido publico')!;
    expect(invitation.compareDocumentPosition(content) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
    expect(container.querySelectorAll('main aside[aria-label="TDF Mobile"]').length).toBe(1);
  } finally { await view.cleanup(); activeSession = null; }
});

it('sends the TDF Mobile entry under more options to the landing with its surface', async () => {
  await i18n.changeLanguage('es');
  const container = document.createElement('div');
  document.body.appendChild(container);
  const view = await renderBranding(container, '/tdf');
  try {
    expect(container.querySelector('nav a[href^="/app"]')).toBeNull();
    const more = container.querySelector<HTMLButtonElement>(`button[aria-label="${i18n.t('authEntry.more')}"]`);
    expect(more).not.toBeNull();
    await act(async () => { more!.click(); await flushPromises(); });
    const entries = Array.from(document.querySelectorAll('[role="menu"] a')).map((a) => a.getAttribute('href'));
    expect(entries).toContain('/app?surface=nav');
    for (const path of ['/buscar', '/comercio', '/domo-del-pululahua', '/records', '/donar']) expect(entries).toContain(path);
  } finally {
    await view.cleanup();
    container.remove();
  }
});


it('opens the shared feature menu from a signed-in public page and closes it after navigation', async () => {
  await i18n.changeLanguage('es');
  activeSession = { username: 'menu-admin', displayName: 'Admin', roles: ['Admin'], partyId: 42 };
  const container = document.createElement('div'); document.body.appendChild(container);
  const view = await renderBranding(container, '/fans');
  try {
    const button = container.querySelector<HTMLButtonElement>('button[aria-label="Menú de funciones"]');
    expect(button).not.toBeNull();
    await act(async () => { button!.click(); await flushPromises(); });
    await waitFor(() => expect(document.querySelector('[role="dialog"][aria-label="Menú de funciones"] nav')).not.toBeNull());
    await act(async () => { document.querySelector<HTMLAnchorElement>('[role="dialog"] a[href="/admin/directorio"]')!.click(); await flushPromises(); });
    await waitFor(() => expect(document.querySelector('[role="dialog"][aria-label="Menú de funciones"]')).toBeNull());
    expect(button!.getAttribute('aria-expanded')).toBe('false');
  } finally { await view.cleanup(); container.remove(); activeSession = null; }
});

it('shows the notification bell on public pages for signed-in visitors only', async () => {
  activeSession = { username: 'fan', displayName: 'Fan', roles: ['Fan'], partyId: 77 };
  const signedIn = document.createElement('div'); document.body.appendChild(signedIn);
  const signedInView = await renderBranding(signedIn, '/fans');
  try {
    await waitFor(() => expect(signedIn.querySelector('button[aria-label="Notificaciones"]')).not.toBeNull());
  } finally { await signedInView.cleanup(); signedIn.remove(); activeSession = null; }

  const guest = document.createElement('div'); document.body.appendChild(guest);
  const guestView = await renderBranding(guest, '/fans');
  try { expect(guest.querySelector('button[aria-label="Notificaciones"]')).toBeNull(); }
  finally { await guestView.cleanup(); guest.remove(); }
});

it('keeps the authenticated feature menu out of the guest header', async () => {
  activeSession = null;
  const container = document.createElement('div'); document.body.appendChild(container);
  const view = await renderBranding(container, '/fans');
  try { expect(container.querySelector('button[aria-haspopup="dialog"]')).toBeNull(); }
  finally { await view.cleanup(); container.remove(); }
});


it.each([
  ['/social/eventos/141?utm_source=invitation#momentos', '/social/eventos/141?utm_source=invitation#momentos'],
  // The legacy public alias deliberately strips query/hash in the shared redirect sanitizer.
  ['/eventos/141?utm_campaign=community#momentos', '/eventos/141'],
])(
  'retains the approved event return target in the public signup invitation: %s', async (route, expectedTarget) => {
    activeSession = null;
    const container = document.createElement('div'); document.body.appendChild(container);
    const view = await renderBranding(container, route);
    try {
      const links = [...container.querySelectorAll<HTMLAnchorElement>('a[href*="signup=1"]')];
      expect(links.length).toBeGreaterThan(0);
      for (const link of links) {
        const destination = new URL(link.getAttribute('href') ?? '', 'https://tdf.test');
        expect(destination.searchParams.get('signup')).toBe('1');
        expect(destination.searchParams.get('redirect')).toBe(expectedTarget);
      }
    } finally { await view.cleanup(); }
  },
);

it('shows one TDF Mobile invitation per page: the footer link only where the page has none', async () => {
  activeSession = null;
  const userAgent = navigator.userAgent;
  const cases = [
    ['Android', '/tdf', false, '/app?surface=tdf_landing'],
    ['Android', '/servicios', false, '/app?surface=mobile_banner'],
    ['Mozilla/5.0 (X11; Linux x86_64)', '/tdf', false, '/app?surface=tdf_landing'],
    ['Mozilla/5.0 (X11; Linux x86_64)', '/servicios', true, '/app?surface=footer'],
  ] as const;
  try {
    for (const [agent, route, inFooter, href] of cases) {
      Object.defineProperty(navigator, 'userAgent', { configurable: true, value: agent });
      localStorage.clear();
      const container = document.createElement('div'); document.body.appendChild(container);
      const view = await renderBranding(container, route);
      try {
        await act(async () => { await flushPromises(); await flushPromises(); });
        const invitations = [...container.querySelectorAll('aside')];
        expect(invitations).toHaveLength(1);
        expect(invitations[0]?.querySelector('a')?.getAttribute('href')).toBe(href);
        expect(Boolean(invitations[0]?.closest('footer'))).toBe(inFooter);
      } finally { await view.cleanup(); }
    }
  } finally { Object.defineProperty(navigator, 'userAgent', { configurable: true, value: userAgent }); }
});

it('keeps the footer to help and WhatsApp preferences without repeating the navigation', async () => {
  activeSession = null;
  const container = document.createElement('div'); document.body.appendChild(container);
  const view = await renderBranding(container, '/tdf');
  try {
    const footer = container.querySelector('footer')!;
    expect(footer.querySelector('nav')).toBeNull();
    expect(footer.querySelector('a[href="/buscar"]')).toBeNull();
    expect(footer.querySelector('a[href="/whatsapp/consentimiento"]')?.textContent).toBe('Preferencias de WhatsApp');
    expect(footer.textContent).toContain('¿Necesitas ayuda?');
    expect(footer.querySelector('a[href*="/login"]')).not.toBeNull();
  } finally { await view.cleanup(); container.remove(); }
});

it('shows the terms, the privacy policy and the contact details in the footer of every public page', async () => {
  activeSession = null;
  for (const route of ['/', '/marketplace', '/eventos/245/entradas', '/pago-datafast']) {
    const container = document.createElement('div'); document.body.appendChild(container);
    const view = await renderBranding(container, route);
    try {
      const footer = container.querySelector('footer')!;
      expect(footer.querySelector('a[href="/terminos-y-condiciones.html"]')?.textContent).toBe('Términos y Condiciones');
      expect(footer.querySelector('a[href="/politica-de-privacidad.html"]')?.textContent).toBe('Política de Privacidad');
      expect(footer.querySelector('a[href="/contacto.html"]')?.textContent).toBe('Contacto');
      expect(footer.querySelector('a[href="mailto:info@tdfrecords.net"]')).not.toBeNull();
      expect(footer.querySelector('a[href="https://wa.me/593984755301"]')?.textContent).toContain('+593 98 475 5301');
      expect(footer.textContent).toContain('Félix Oralabal N45-55, Quito, Ecuador');
    } finally { await view.cleanup(); container.remove(); }
  }
});

it('offers no login or signup actions in the footer to a signed-in visitor', async () => {
  activeSession = { username: 'fan', displayName: 'Fan', roles: ['fan'], partyId: 7 };
  const container = document.createElement('div'); document.body.appendChild(container);
  const view = await renderBranding(container, '/tdf');
  try {
    const footer = container.querySelector('footer')!;
    expect(footer.querySelector('a[href*="/login"]')).toBeNull();
    expect(footer.textContent).not.toContain('Crear cuenta');
    expect(footer.querySelector('a[href="/whatsapp/consentimiento"]')).not.toBeNull();
  } finally { await view.cleanup(); container.remove(); activeSession = null; }
});

it.each(['/eventos/141/entradas', '/eventos/141/orden/9', '/pagos/retorno'])(
  'keeps promotion and site navigation out of the purchase task: %s', async (route) => {
    activeSession = null;
    const container = document.createElement('div'); document.body.appendChild(container);
    const view = await renderBranding(container, route);
    try {
      expect(container.querySelector('nav[aria-label="Navegación principal"]')).toBeNull();
      expect(container.querySelector('aside[aria-label="TDF Mobile"]')).toBeNull();
      expect(container.querySelector('header a[href="/buscar"]')).toBeNull();
      const footer = container.querySelector('footer')!;
      expect(footer.querySelector('a[href*="signup=1"]')).toBeNull();
      expect(footer.querySelector('a[href="/whatsapp/consentimiento"]')).not.toBeNull();
      expect(footer.textContent).toContain('WhatsApp');
      expect(container.querySelector('header a[href*="/login"]')).not.toBeNull();
    } finally { await view.cleanup(); container.remove(); }
  },
);

it.each(['/mis-entradas', '/reservar', '/reservas/orden/9', '/tienda/demo/carrito'])(
  'does not recruit app testers in the middle of a ticket, order or booking task: %s', async (route) => {
    activeSession = null;
    const container = document.createElement('div'); document.body.appendChild(container);
    const view = await renderBranding(container, route);
    try {
      await act(async () => { await flushPromises(); await flushPromises(); });
      expect(container.querySelector('aside[aria-label="TDF Mobile"]')).toBeNull();
    } finally { await view.cleanup(); container.remove(); }
  },
);

it('drops the TDF Mobile invitation when the page reports a dead end, and when the platform has no open access', async () => {
  activeSession = null;
  const userAgent = navigator.userAgent;
  Object.defineProperty(navigator, 'userAgent', { configurable: true, value: 'Android' });
  const DeadEnd = () => { useQuietPublicShell(); return <p>No encontramos este artista.</p>; };
  const mount = async (children: React.ReactNode) => {
    const container = document.createElement('div'); document.body.appendChild(container);
    const root = createRoot(container);
    await act(async () => {
      root.render(<MemoryRouter initialEntries={['/artista/demo']}><PublicBranding>{children}</PublicBranding></MemoryRouter>);
      await flushPromises(); await flushPromises(); await flushPromises();
    });
    return { container, cleanup: async () => { await act(async () => { root.unmount(); await flushPromises(); }); container.remove(); } };
  };
  try {
    const found = await mount(<p>Perfil</p>);
    await waitFor(() => expect(found.container.querySelector('aside[aria-label="TDF Mobile"]')).not.toBeNull());
    await found.cleanup();

    const missing = await mount(<DeadEnd />);
    expect(missing.container.querySelector('aside[aria-label="TDF Mobile"]')).toBeNull();
    await missing.cleanup();

    serveDistribution({ ...openDistribution, android: { status: 'unavailable', verifiedAt: '2026-01-01', validUntil: '2027-01-01' } });
    const closed = await mount(<p>Perfil</p>);
    expect(closed.container.querySelector('aside[aria-label="TDF Mobile"]')).toBeNull();
    await closed.cleanup();
  } finally { Object.defineProperty(navigator, 'userAgent', { configurable: true, value: userAgent }); }
});

it('lists "Mis entradas" under more options and keeps the two phone links in the header navigation', async () => {
  activeSession = null;
  const container = document.createElement('div'); document.body.appendChild(container);
  const view = await renderBranding(container, '/tdf');
  try {
    const nav = container.querySelector('header nav[aria-label="Navegación principal"]')!;
    expect(nav.querySelector('a[href="/social/eventos"]')?.textContent).toBe('Eventos');
    expect(nav.querySelector('a[href="/reservar"]')?.textContent).toBe('Reservar');
    const more = container.querySelector<HTMLButtonElement>('button[aria-label="Más opciones"]')!;
    await act(async () => { more.click(); await flushPromises(); });
    expect(document.querySelector('[role="menu"] a[href="/mis-entradas"]')?.textContent).toBe('Mis entradas');
  } finally { await view.cleanup(); container.remove(); }
});

it('lets a visitor choose light, dark or system appearance from more options', async () => {
  activeSession = null;
  const setModeById = jest.fn();
  const options = [
    { id: 'mode-system', code: 'system', label: 'Usar configuración del sistema' },
    { id: 'mode-light', code: 'light', label: 'Tema claro' },
    { id: 'mode-dark', code: 'dark', label: 'Tema oscuro' },
  ] as const;
  const container = document.createElement('div'); document.body.appendChild(container);
  const root = createRoot(container);
  await act(async () => {
    root.render(
      <ThemeModeContext.Provider value={{ mode: 'light', preference: 'system', preferenceId: 'mode-system', options, catalogSource: 'emergency', catalogLoading: false, catalogError: false, toggleMode: jest.fn(), setModeById }}>
        <MemoryRouter initialEntries={['/tdf']}><PublicBranding><p>Contenido</p></PublicBranding></MemoryRouter>
      </ThemeModeContext.Provider>,
    );
    await flushPromises();
  });
  try {
    await act(async () => { container.querySelector<HTMLButtonElement>('button[aria-label="Más opciones"]')!.click(); await flushPromises(); });
    const choices = Array.from(document.querySelectorAll<HTMLElement>('[role="menu"] [role="menuitemradio"]'));
    expect(choices.map((choice) => [choice.textContent, choice.getAttribute('aria-checked')])).toEqual([
      ['Usar configuración del sistema', 'true'], ['Tema claro', 'false'], ['Tema oscuro', 'false'],
    ]);
    await act(async () => { choices[2]!.click(); await flushPromises(); });
    expect(setModeById).toHaveBeenCalledWith('mode-dark');
  } finally { await act(async () => { root.unmount(); await flushPromises(); }); container.remove(); }
});
