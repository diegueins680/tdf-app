import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { act, fireEvent, render as renderView, screen, waitFor } from '@testing-library/react';
import type { ReactElement, ReactNode } from 'react';
import { advanceAuthSessionEpoch } from '../auth/authEvents';
import type { FanProfileDTO, FanProfileUpdate } from '../api/types';
import '../i18n';

const getProfile = jest.fn<() => Promise<Partial<FanProfileDTO>>>();
const updateProfile = jest.fn<(profile: FanProfileUpdate) => Promise<Partial<FanProfileDTO>>>();
const login = jest.fn();
const ana = { username: 'ana', displayName: 'Cuenta TDF', roles: ['Fan'], partyId: 7 };
let session = ana;

jest.unstable_mockModule('../api/fans', () => ({ Fans: { getProfile, updateProfile } }));
jest.unstable_mockModule('../session/SessionContext', () => ({
  useSession: () => ({ session, login }),
  isSessionRemembered: () => true,
}));

const { default: AccountNamePrompt, needsAccountName } = await import('./AccountNamePrompt');

let queryClient: QueryClient;
const Providers = ({ children }: { children: ReactNode }) => (
  <QueryClientProvider client={queryClient}>{children}</QueryClientProvider>
);
const render = (ui: ReactElement) => renderView(ui, { wrapper: Providers });

const submitName = (name: string) => {
  const field = screen.getByRole('textbox');
  fireEvent.change(field, { target: { value: name } });
  fireEvent.submit(field);
};

beforeEach(() => {
  jest.clearAllMocks();
  window.sessionStorage.clear();
  session = ana;
  queryClient = new QueryClient();
});

describe('needsAccountName', () => {
  it('asks fans and customers still named with the placeholder', () => {
    expect(needsAccountName('Cuenta TDF', ['fan'])).toBe(true);
    expect(needsAccountName('  Cuenta TDF ', ['Customer'])).toBe(true);
  });

  it('does not ask people who already chose a name', () => {
    expect(needsAccountName('María José', ['fan'])).toBe(false);
    expect(needsAccountName('Cuenta TDF Sessions', ['fan'])).toBe(false);
  });

  it('does not ask accounts that cannot save a fan profile', () => {
    expect(needsAccountName('Cuenta TDF', ['admin'])).toBe(false);
    expect(needsAccountName('Cuenta TDF', [])).toBe(false);
  });
});

describe('AccountNamePrompt', () => {
  it('saves the name and keeps the rest of the profile', async () => {
    getProfile.mockResolvedValue({ fpBio: 'Bajista', fpCity: 'Quito', fpFavoriteGenreIds: ['g1'] });
    updateProfile.mockResolvedValue({ fpDisplayName: 'Ana Prueba' });
    render(<AccountNamePrompt />);
    submitName('  Ana Prueba ');
    await waitFor(() => expect(login).toHaveBeenCalledTimes(1));
    expect(updateProfile).toHaveBeenCalledWith({
      fpuDisplayName: 'Ana Prueba', fpuAvatarUrl: null, fpuFavoriteGenreIds: ['g1'], fpuBio: 'Bajista', fpuCity: 'Quito',
    });
    expect(login).toHaveBeenCalledWith(
      { ...ana, displayName: 'Ana Prueba' }, { refreshExistingSession: true, remember: true },
    );
  });

  it('gives an open profile editor the new name', async () => {
    const otherAccount = { fpArtistId: 8, fpDisplayName: 'Luis' };
    queryClient.setQueryData(['fan-profile', 7], { fpArtistId: 7, fpDisplayName: 'Cuenta TDF', fpBio: 'Bajista' });
    queryClient.setQueryData(['fan-profile', 8], otherAccount);
    getProfile.mockResolvedValue({ fpBio: 'Bajista' });
    updateProfile.mockResolvedValue({ fpDisplayName: 'Ana Prueba' });
    render(<AccountNamePrompt />);
    submitName('Ana Prueba');
    await waitFor(() => expect(login).toHaveBeenCalledTimes(1));
    expect(queryClient.getQueryData(['fan-profile', 7])).toEqual({ fpArtistId: 7, fpDisplayName: 'Ana Prueba', fpBio: 'Bajista' });
    expect(queryClient.getQueryState(['fan-profile', 7])?.isInvalidated).toBe(true);
    expect(queryClient.getQueryData(['fan-profile', 8])).toEqual(otherAccount);
  });

  it('never writes the profile when the session changes while it is loading', async () => {
    let finishRead: (profile: Partial<FanProfileDTO>) => void = () => undefined;
    getProfile.mockReturnValue(new Promise((resolve) => { finishRead = resolve; }));
    render(<AccountNamePrompt />);
    submitName('Ana Prueba');
    await waitFor(() => expect(getProfile).toHaveBeenCalledTimes(1));
    advanceAuthSessionEpoch();
    await act(async () => {
      finishRead({ fpBio: 'Bajista' });
      await Promise.resolve();
    });
    expect(updateProfile).not.toHaveBeenCalled();
    expect(login).not.toHaveBeenCalled();
  });

  it('starts empty for another account', () => {
    const view = render(<AccountNamePrompt />);
    fireEvent.change(screen.getByRole('textbox'), { target: { value: 'Ana' } });
    session = { ...ana, username: 'luis', partyId: 8 };
    view.rerender(<AccountNamePrompt />);
    expect(screen.getByRole<HTMLInputElement>('textbox').value).toBe('');
  });
});
