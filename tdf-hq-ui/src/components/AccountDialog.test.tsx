import { jest } from '@jest/globals';
import { act, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import '../i18n';

const changePasswordRequest = jest.fn<(payload: unknown) => Promise<unknown>>();
const login = jest.fn();
const savePreferences = jest.fn<(input: unknown) => Promise<void>>();
const setModeById = jest.fn();
const session = { username: 'ana@example.test', displayName: 'Ana Prueba', roles: ['Fan'], partyId: 7, apiToken: 'old-token' };

jest.unstable_mockModule('../api/auth', () => ({ changePasswordRequest }));
jest.unstable_mockModule('../api/catalogs', () => ({
  Catalogs: {
    listPublicBatch: () => Promise.resolve({
      catalogs: [{
        catalog: { code: 'locales' },
        items: [
          { id: 'loc-es', code: 'es', name: 'Español' },
          { id: 'loc-en', code: 'en', name: 'English' },
          { id: 'loc-fr', code: 'fr', name: 'Français' },
        ],
      }],
    }),
  },
}));
let activeSession: typeof session | null = session;
let remembered = true;
jest.unstable_mockModule('../session/SessionContext', () => ({
  useSession: () => ({ session, login }),
  getActiveSession: () => activeSession,
  isSessionRemembered: () => remembered,
}));
jest.unstable_mockModule('../contexts/LocalePreferencesContext', () => ({
  useLocalePreferences: () => ({
    locale: 'es', localeId: 'loc-es', currencyId: 'cur-usd', timezone: 'America/Guayaquil', countryId: null,
    saving: false, savePreferences,
  }),
}));
jest.unstable_mockModule('../theme/AppThemeProvider', () => ({
  useThemeMode: () => ({
    preferenceId: 'system',
    options: [{ id: 'system', code: 'system', label: 'Usar configuración del sistema' }, { id: 'dark', code: 'dark', label: 'Tema oscuro' }],
    setModeById,
  }),
}));

const { default: AccountDialog } = await import('./AccountDialog');
const { AuthRequestError } = await import('../utils/authErrorMessage');

const open = () => {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  return render(<QueryClientProvider client={client}><AccountDialog open onClose={jest.fn()} /></QueryClientProvider>);
};
const typePasswords = (current: string, next: string) => {
  fireEvent.change(screen.getByLabelText(/^Contraseña actual/), { target: { value: current } });
  fireEvent.change(screen.getByLabelText(/^Contraseña nueva/), { target: { value: next } });
};
const submit = () => screen.getByRole('button', { name: 'Cambiar contraseña' });

beforeEach(() => {
  changePasswordRequest.mockReset();
  login.mockReset();
  activeSession = session;
  remembered = true;
  savePreferences.mockReset().mockResolvedValue(undefined);
  setModeById.mockReset();
});

describe('AccountDialog', () => {
  it('keeps focus on the password field for mouse clicks and on the toggle for keyboard activation', async () => {
    open();
    const field = screen.getByLabelText<HTMLInputElement>(/^Contraseña nueva/);
    const toggle = screen.getByRole('button', { name: 'Mostrar contraseñas' });

    act(() => field.focus());
    // jsdom does not move focus on mouse down, so check that the browser default is canceled.
    await act(async () => {
      expect(fireEvent.mouseDown(toggle)).toBe(false);
      fireEvent.mouseUp(toggle);
    });
    fireEvent.click(toggle);
    expect(document.activeElement).toBe(field);
    expect(field.type).toBe('text');

    await act(async () => toggle.focus());
    fireEvent.click(screen.getByRole('button', { name: 'Ocultar contraseñas' }));
    expect(document.activeElement).toBe(toggle);
    expect(field.type).toBe('password');
  });

  it('requires the current password and a new one of at least eight characters', () => {
    open();
    expect((submit() as HTMLButtonElement).disabled).toBe(true);
    typePasswords('actual-123', 'corta');
    expect((submit() as HTMLButtonElement).disabled).toBe(true);
    typePasswords('actual-123', 'actual-123');
    expect((submit() as HTMLButtonElement).disabled).toBe(true);
    typePasswords('actual-123', 'nueva-clave-456');
    expect((submit() as HTMLButtonElement).disabled).toBe(false);
    expect(changePasswordRequest).not.toHaveBeenCalled();
  });

  it('changes the password and keeps working with the session the server issued', async () => {
    changePasswordRequest.mockResolvedValue({ token: 'new-token', partyId: 7, roles: ['Fan'], modules: [] });
    open();
    typePasswords('actual-123', 'nueva-clave-456');
    fireEvent.click(submit());
    await screen.findByText('Contraseña actualizada.');
    expect(changePasswordRequest).toHaveBeenCalledWith({
      username: 'ana@example.test', currentPassword: 'actual-123', newPassword: 'nueva-clave-456',
    });
    expect(login).toHaveBeenCalledWith({ ...session, apiToken: 'new-token' }, { remember: true });
    expect(screen.getByLabelText<HTMLInputElement>(/^Contraseña actual/).value).toBe('');
  });

  it('keeps a sign-in that was not remembered out of device storage', async () => {
    remembered = false;
    changePasswordRequest.mockResolvedValue({ token: 'new-token', partyId: 7, roles: ['Fan'], modules: [] });
    open();
    typePasswords('actual-123', 'nueva-clave-456');
    fireEvent.click(submit());
    await screen.findByText('Contraseña actualizada.');
    expect(login).toHaveBeenCalledWith({ ...session, apiToken: 'new-token' }, { remember: false });
  });

  it('does not bring the account back when the person signed out while the change was pending', async () => {
    let answer: (value: unknown) => void = () => undefined;
    changePasswordRequest.mockReturnValue(new Promise((resolve) => { answer = resolve; }));
    open();
    typePasswords('actual-123', 'nueva-clave-456');
    fireEvent.click(submit());
    await waitFor(() => expect(changePasswordRequest).toHaveBeenCalled());
    activeSession = null;
    answer({ token: 'new-token', partyId: 7, roles: ['Fan'], modules: [] });
    await waitFor(() => expect((submit() as HTMLButtonElement).disabled).toBe(false));
    expect(login).not.toHaveBeenCalled();
    expect(screen.queryByText('Contraseña actualizada.')).toBeNull();
  });

  it('explains a wrong current password in Spanish and hides technical server text', async () => {
    changePasswordRequest.mockRejectedValueOnce(new AuthRequestError('credentials', 'Invalid username or password'));
    open();
    typePasswords('equivocada', 'nueva-clave-456');
    fireEvent.click(submit());
    await screen.findByText('La contraseña actual no es correcta.');
    expect(login).not.toHaveBeenCalled();

    changePasswordRequest.mockRejectedValueOnce(new AuthRequestError('response', 'New password must be 72 bytes or fewer'));
    fireEvent.click(submit());
    await screen.findByText('No pudimos cambiar la contraseña. Inténtalo de nuevo.');
    expect(screen.queryByText(/72 bytes/)).toBeNull();
  });

  it('offers only languages with a complete translation and saves the choice', async () => {
    open();
    fireEvent.mouseDown(await waitFor(() => {
      const select = screen.getByLabelText('Idioma');
      expect(select.getAttribute('aria-disabled')).not.toBe('true');
      return select;
    }));
    expect(screen.getByRole('option', { name: 'English' })).toBeTruthy();
    expect(screen.queryByRole('option', { name: 'Français' })).toBeNull();
    fireEvent.click(screen.getByRole('option', { name: 'English' }));
    await waitFor(() => expect(savePreferences).toHaveBeenCalledWith({
      localeId: 'loc-en', currencyId: 'cur-usd', timezone: 'America/Guayaquil', countryId: null,
    }));
  });
});
