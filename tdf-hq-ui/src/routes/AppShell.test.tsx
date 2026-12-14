import { jest } from '@jest/globals';
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { MemoryRouter, Route, Routes } from 'react-router-dom';
import { expectNoSeriousAccessibilityViolations } from '../test/accessibility';
import { canonicalizeLegacySocialEventsPath } from '../utils/socialEventRoutes';

const session: {
  username: string;
  displayName: string;
  roles: string[];
  modules: string[];
  partyId?: number;
} = {
  username: 'admin',
  displayName: 'Admin',
  roles: ['admin'],
  modules: ['admin', 'crm', 'ops'],
};

jest.unstable_mockModule('../session/SessionContext', () => ({
  getStoredSessionToken: () => null,
  getActiveSession: () => null,
  isSessionRemembered: () => true,
  useSession: () => ({
    session,
    loading: false,
    logout: jest.fn(),
  }),
}));

jest.unstable_mockModule('../hooks/useNavigationPreferences', () => ({
  useNavigationPreferences: () => ({ visit: { mutate: jest.fn() } }),
}));

const retryPendingFirstValueCompletionMock = jest.fn(async () => false);

jest.unstable_mockModule('../analytics/onboardingProgress', () => ({
  retryPendingFirstValueCompletion: retryPendingFirstValueCompletionMock,
}));

const retryPendingOnboardingIntentMock = jest.fn(async () => false);

jest.unstable_mockModule('../session/onboardingIntentRecovery', () => ({
  retryPendingOnboardingIntent: retryPendingOnboardingIntentMock,
}));

jest.unstable_mockModule('../components/SidebarNav', () => ({
  default: () => <aside data-testid="sidebar-nav" />,
}));

jest.unstable_mockModule('../components/MenuFamilyTabs', () => ({
  default: () => null,
}));

jest.unstable_mockModule('../components/TopBar', () => ({
  default: () => <header data-testid="top-bar" />,
}));

jest.unstable_mockModule('../components/ApiActivityIndicator', () => ({
  default: () => <div data-testid="api-activity-indicator" />,
}));

jest.unstable_mockModule('../components/ApiStatusChip', () => ({
  default: () => <div data-testid="api-status-chip">API helper</div>,
}));

jest.unstable_mockModule('../components/ChatKitLauncher', () => ({
  default: () => <div data-testid="chatkit-launcher">Chat helper</div>,
}));

jest.unstable_mockModule('./RouteLoadingFallback', () => ({
  default: () => <div data-testid="route-loading" />,
}));

jest.unstable_mockModule('../components/events/UpcomingEventsCarousel', () => ({
  EVENTS_PATH: '/social/eventos',
  default: () => <div data-testid="upcoming-events-carousel" />,
}));

const { Shell } = await import('./AppShell');
const { default: OnboardingRecovery } = await import('../session/OnboardingRecovery');

const flushPromises = () => new Promise<void>((resolve) => setTimeout(resolve, 0));

const renderShell = async (container: HTMLElement, initialEntry: string) => {
  let root: Root | null = createRoot(container);

  await act(async () => {
    root?.render(
      <MemoryRouter
        initialEntries={[initialEntry]}
      >
        <OnboardingRecovery />
        <Routes>
          <Route path="/fans" element={<div>Public fan page</div>} />
          <Route element={<Shell />}>
            <Route
              path="/configuracion/inscripciones-curso"
              element={<div>Course registrations admin body</div>}
            />
            <Route path="/configuracion/usuarios-admin" element={<div>Admin users body</div>} />
            <Route path="/social/inbox" element={<div>Social inbox admin body</div>} />
            <Route path="/operacion/ordenes-marketplace" element={<div>Marketplace orders admin body</div>} />
            <Route path="/configuracion/estado" element={<div>System status body</div>} />
            <Route path="/inicio" element={<div>Home body</div>} />
            <Route path="/social/eventos" element={<div>Public events body</div>} />
            <Route path="/social/events" element={<div>Legacy events body</div>} />
            <Route path="/social/eventos/:eventId/logistica" element={<div>Event logistics body</div>} />
            <Route path="/estudio/calendario" element={<div>Studio calendar body</div>} />
          </Route>
        </Routes>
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

describe('Shell', () => {
  beforeAll(() => {
    (globalThis as unknown as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT = true;
  });

  beforeEach(() => {
    window.localStorage.clear();
    delete session.partyId;
    retryPendingFirstValueCompletionMock.mockReset();
    retryPendingFirstValueCompletionMock.mockResolvedValue(false);
    retryPendingOnboardingIntentMock.mockReset();
    retryPendingOnboardingIntentMock.mockResolvedValue(false);
  });

  it('replays pending onboarding state for the authenticated Party', async () => {
    session.partyId = 42;
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/fans');

    try {
      expect(retryPendingOnboardingIntentMock).toHaveBeenCalledWith(42);
      expect(retryPendingFirstValueCompletionMock).toHaveBeenCalledWith(expect.anything(), 42);
    } finally {
      await cleanup();
    }
  });

  it('replays pending onboarding on a public route when connectivity returns and cleans up on unmount', async () => {
    session.partyId = 42;
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/fans');

    expect(retryPendingOnboardingIntentMock).toHaveBeenCalledTimes(1);
    expect(retryPendingFirstValueCompletionMock).toHaveBeenCalledTimes(1);

    await act(async () => {
      window.dispatchEvent(new Event('online'));
      await flushPromises();
    });

    expect(retryPendingOnboardingIntentMock).toHaveBeenCalledTimes(2);
    expect(retryPendingOnboardingIntentMock).toHaveBeenLastCalledWith(42);
    expect(retryPendingFirstValueCompletionMock).toHaveBeenCalledTimes(2);
    expect(retryPendingFirstValueCompletionMock).toHaveBeenLastCalledWith(expect.anything(), 42);

    await cleanup();
    window.dispatchEvent(new Event('online'));

    expect(retryPendingOnboardingIntentMock).toHaveBeenCalledTimes(2);
    expect(retryPendingFirstValueCompletionMock).toHaveBeenCalledTimes(2);
  });

  it('deduplicates reconnect signals while Party recovery is already in flight', async () => {
    session.partyId = 42;
    let resolveIntent: ((value: boolean) => void) | undefined;
    let resolveFirstValue: ((value: boolean) => void) | undefined;
    retryPendingOnboardingIntentMock.mockImplementation(() => new Promise<boolean>((resolve) => {
      resolveIntent = resolve;
    }));
    retryPendingFirstValueCompletionMock.mockImplementation(() => new Promise<boolean>((resolve) => {
      resolveFirstValue = resolve;
    }));
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/inicio');

    await act(async () => {
      window.dispatchEvent(new Event('online'));
      window.dispatchEvent(new Event('online'));
      await flushPromises();
    });

    expect(retryPendingOnboardingIntentMock).toHaveBeenCalledTimes(1);
    expect(retryPendingFirstValueCompletionMock).toHaveBeenCalledTimes(1);

    resolveIntent?.(false);
    resolveFirstValue?.(false);
    await act(async () => {
      await flushPromises();
    });
    await cleanup();
  });

  it('canonicalizes the legacy social events route and preserves deep links', () => {
    expect(canonicalizeLegacySocialEventsPath('/social/events', '?city=Quito', '#agenda'))
      .toBe('/social/eventos?city=Quito#agenda');
    expect(canonicalizeLegacySocialEventsPath('/social/events/94'))
      .toBe('/social/eventos/94');
    expect(canonicalizeLegacySocialEventsPath('/social/events-descubiertos'))
      .toBeNull();
  });

  it('redirects the legacy social events route to the canonical agenda', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/social/events?city=Quito#agenda');

    try {
      expect(container.textContent).toContain('Public events body');
    } finally {
      await cleanup();
    }
  });

  it('keeps the upcoming-events promotion off team work surfaces', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/configuracion/inscripciones-curso');

    try {
      expect(container.textContent).toContain('Course registrations admin body');
      expect(container.querySelector('[data-testid="upcoming-events-carousel"]')).toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('keeps the upcoming-events promotion on fan-facing surfaces', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/inicio');

    try {
      expect(container.textContent).toContain('Home body');
      expect(container.querySelector('[data-testid="upcoming-events-carousel"]')).not.toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('hides global floating helpers on the dense course registrations admin page', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/configuracion/inscripciones-curso');

    try {
      expect(container.textContent).toContain('Course registrations admin body');
      expect(container.querySelector('[data-testid="api-status-chip"]')).toBeNull();
      expect(container.querySelector('[data-testid="chatkit-launcher"]')).toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('hides global floating helpers on the dense admin users page', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/configuracion/usuarios-admin');

    try {
      expect(container.textContent).toContain('Admin users body');
      expect(container.querySelector('[data-testid="api-status-chip"]')).toBeNull();
      expect(container.querySelector('[data-testid="chatkit-launcher"]')).toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('hides global floating helpers on the dense social inbox admin page', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/social/inbox?review=1');

    try {
      expect(container.textContent).toContain('Social inbox admin body');
      expect(container.querySelector('[data-testid="api-status-chip"]')).toBeNull();
      expect(container.querySelector('[data-testid="chatkit-launcher"]')).toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('hides global floating helpers on the dense marketplace orders admin page', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/operacion/ordenes-marketplace');

    try {
      expect(container.textContent).toContain('Marketplace orders admin body');
      expect(container.querySelector('[data-testid="api-status-chip"]')).toBeNull();
      expect(container.querySelector('[data-testid="chatkit-launcher"]')).toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('keeps global floating helpers available on lighter admin pages', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/configuracion/estado');

    try {
      expect(container.textContent).toContain('System status body');
      expect(container.querySelector('[data-testid="api-status-chip"]')).not.toBeNull();
      expect(container.querySelector('[data-testid="chatkit-launcher"]')).not.toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('opens event logistics without the Scheduling module and still refuses module-gated pages', async () => {
    const original = { roles: session.roles, modules: session.modules };
    session.roles = ['Fan', 'Customer'];
    session.modules = [];
    try {
      const logisticsContainer = document.createElement('div');
      document.body.appendChild(logisticsContainer);
      const logistics = await renderShell(logisticsContainer, '/social/eventos/42/logistica');
      try {
        expect(logisticsContainer.textContent).toContain('Event logistics body');
        expect(logisticsContainer.textContent).not.toContain('Acceso restringido');
      } finally {
        await logistics.cleanup();
      }

      const calendarContainer = document.createElement('div');
      document.body.appendChild(calendarContainer);
      const calendar = await renderShell(calendarContainer, '/estudio/calendario');
      try {
        expect(calendarContainer.textContent).toContain('Acceso restringido');
        expect(calendarContainer.textContent).not.toContain('Studio calendar body');
      } finally {
        await calendar.cleanup();
      }
    } finally {
      session.roles = original.roles;
      session.modules = original.modules;
    }
  });

  it('exposes one main landmark, a skip target, and no serious automated violations', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderShell(container, '/inicio');

    try {
      expect(container.querySelectorAll('main#main-content')).toHaveLength(1);
      expect(container.querySelector('a[href="#main-content"]')).not.toBeNull();
      await expectNoSeriousAccessibilityViolations(container);
    } finally {
      await cleanup();
    }
  });
});
