import { jest } from '@jest/globals';
import { act, Component, type ReactNode } from 'react';
import { createRoot } from 'react-dom/client';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { BrowserRouter, Link, MemoryRouter } from 'react-router-dom';
import { waitFor } from '@testing-library/dom';
import i18n from '../i18n';
import { rememberBookingRecoveryLocale } from '../utils/bookingRecoveryLocale';
import type { LocalePreferences } from '../api/preferences';

let session: { preferences: LocalePreferences } | null = null;

jest.unstable_mockModule('../session/SessionContext', () => ({
  useSession: () => ({ session }),
}));
jest.unstable_mockModule('../api/preferences', () => ({
  Preferences: { get: jest.fn(), update: jest.fn() },
}));
jest.unstable_mockModule('../api/catalogs', () => ({
  Catalogs: { listPublicBatch: async () => ({ catalogs: [
    { catalog: { code: 'locales' }, items: [{ id: 'synthetic-es', code: 'es' }, { id: 'synthetic-en', code: 'en' }], defaults: [] },
    { catalog: { code: 'currencies' }, items: [{ id: 'synthetic-usd', code: 'USD' }], defaults: [] },
  ] }) },
}));
const { LocalePreferencesProvider, useLocalePreferences } = await import('./LocalePreferencesContext');
class ErrorBoundary extends Component<{ children: ReactNode }, { failed: boolean }> {
  state = { failed: false };
  static getDerivedStateFromError() { return { failed: true }; }
  render() { return this.state.failed ? <p>Preference crash</p> : this.props.children; }
}
function Probe() {
  const preferences = useLocalePreferences();
  return <p>{preferences.localeId}/{preferences.currencyId}</p>;
}

beforeAll(() => {
  (globalThis as unknown as { IS_REACT_ACT_ENVIRONMENT: boolean }).IS_REACT_ACT_ENVIRONMENT = true;
});
afterEach(() => { jest.restoreAllMocks(); });

it.each(['operations', 'access'] as const)('applies fetched catalog preferences with storage %s denied', async (denial) => {
  await i18n.changeLanguage('es');
  const deny = () => { throw new DOMException('Synthetic storage denial', 'SecurityError'); };
  if (denial === 'access') jest.spyOn(window, 'localStorage', 'get').mockImplementation(deny);
  else jest.spyOn(Storage.prototype, 'setItem').mockImplementation(deny);
  const container = document.createElement('div');
  document.body.appendChild(container);
  const root = createRoot(container);
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  try {
    await act(async () => {
      root.render(<ErrorBoundary><QueryClientProvider client={client}>
        <BrowserRouter><LocalePreferencesProvider><Probe /></LocalePreferencesProvider></BrowserRouter>
      </QueryClientProvider></ErrorBoundary>);
    });
    await waitFor(() => expect(container.textContent).toBe('synthetic-es/synthetic-usd'));
    expect(i18n.language).toBe('es');
  } finally {
    await act(async () => { root.unmount(); });
    container.remove();
    client.clear();
  }
});

it('retains the recovery email language over a previous browser locale', async () => {
  window.history.replaceState({}, '', '/reset?token=synthetic&lang=en');
  localStorage.setItem('tdf-hq-ui/locale-preferences', JSON.stringify({ locale: 'es', localeId: 'synthetic-es' }));
  await i18n.changeLanguage('es');
  const container = document.createElement('div'); document.body.appendChild(container);
  const root = createRoot(container);
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  try {
    await act(async () => { root.render(<QueryClientProvider client={client}><BrowserRouter><LocalePreferencesProvider><Probe /></LocalePreferencesProvider></BrowserRouter></QueryClientProvider>); });
    await waitFor(() => expect(container.textContent).toBe('synthetic-en/synthetic-usd'));
    expect(i18n.language).toBe('en');
  } finally {
    await act(async () => { root.unmount(); }); client.clear(); container.remove();
    localStorage.clear(); window.history.replaceState({}, '', '/');
  }
});

it('uses the email language on the resumed booking and the account language after leaving it', async () => {
  rememberBookingRecoveryLocale(456, 'es');
  session = { preferences: {
    locale: 'en', localeId: 'synthetic-en', currency: 'USD', currencyId: 'synthetic-usd',
    timezone: 'America/Guayaquil', showEventRsvpsOnProfile: true, countryCode: null, countryId: null,
  } };
  const container = document.createElement('div');
  document.body.appendChild(container);
  const root = createRoot(container);
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  try {
    await act(async () => {
      root.render(
        <MemoryRouter initialEntries={[{ pathname: '/reservar', state: { recoveryLocale: 'es' } }]}>
          <QueryClientProvider client={client}>
            <LocalePreferencesProvider><Probe /><Link to="/reservas/orden/456">Order</Link><Link to="/inicio">Home</Link></LocalePreferencesProvider>
          </QueryClientProvider>
        </MemoryRouter>,
      );
    });
    await waitFor(() => expect(container.querySelector('p')?.textContent).toBe('synthetic-es/synthetic-usd'));
    expect(i18n.language).toBe('es');
    await act(async () => { container.querySelector<HTMLAnchorElement>('a[href="/reservas/orden/456"]')!.click(); });
    expect(i18n.language).toBe('es');
    await act(async () => { container.querySelector<HTMLAnchorElement>('a[href="/inicio"]')!.click(); });
    await waitFor(() => expect(container.querySelector('p')?.textContent).toBe('synthetic-en/synthetic-usd'));
    expect(i18n.language).toBe('en');
  } finally {
    sessionStorage.clear();
    session = null;
    await act(async () => { root.unmount(); });
    client.clear();
    container.remove();
    localStorage.clear();
  }
});
