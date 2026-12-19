import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { fireEvent, render as renderView, screen, waitFor } from '@testing-library/react';
import type { ReactElement, ReactNode } from 'react';
import type { FanProfileDTO } from '../../api/types';
import '../../i18n';

const getProfile = jest.fn<() => Promise<Partial<FanProfileDTO>>>();
const uploadAvatar = jest.fn<(photo: Blob) => Promise<Partial<FanProfileDTO>>>();
let session: { username: string; displayName: string; roles: string[]; partyId: number } | null;

jest.unstable_mockModule('../../api/fans', () => ({ Fans: { getProfile, uploadAvatar } }));
jest.unstable_mockModule('../../session/SessionContext', () => ({
  useSession: () => ({ session }),
  getStoredSessionToken: () => null,
}));

const { default: AccountPhotoPrompt, resetAccountPhotoPromptForTests } = await import('./AccountPhotoPrompt');

let queryClient: QueryClient;
const Providers = ({ children }: { children: ReactNode }) => (
  <QueryClientProvider client={queryClient}>{children}</QueryClientProvider>
);
const render = (ui: ReactElement) => renderView(ui, { wrapper: Providers });
const title = /Ponle cara a tu perfil|Put a face to your profile/;

beforeEach(() => {
  jest.clearAllMocks();
  window.localStorage.clear();
  resetAccountPhotoPromptForTests();
  session = { username: 'ana', displayName: 'Ana Prueba', roles: ['Fan'], partyId: 7 };
  queryClient = new QueryClient({ defaultOptions: { queries: { retry: false } } });
});

describe('AccountPhotoPrompt', () => {
  it('asks a named fan without a photo', async () => {
    getProfile.mockResolvedValue({ fpArtistId: 7, fpAvatarUrl: null });
    render(<AccountPhotoPrompt />);
    expect(await screen.findByText(title)).toBeTruthy();
    expect(screen.getByText('AP')).toBeTruthy();
  });

  it('stays quiet when the profile already has a photo', async () => {
    getProfile.mockResolvedValue({ fpArtistId: 7, fpAvatarUrl: 'https://api.tdfrecords.net/assets/serve/avatars/7/a.jpg' });
    render(<AccountPhotoPrompt />);
    await waitFor(() => expect(getProfile).toHaveBeenCalled());
    expect(screen.queryByText(title)).toBeNull();
  });

  it('waits for the name prompt first', async () => {
    session = { ...session!, displayName: 'Cuenta TDF' };
    getProfile.mockResolvedValue({ fpArtistId: 7, fpAvatarUrl: null });
    render(<AccountPhotoPrompt />);
    await waitFor(() => expect(getProfile).toHaveBeenCalled());
    expect(screen.queryByText(title)).toBeNull();
  });

  it('does not load anything for staff accounts', () => {
    session = { ...session!, roles: ['Admin'] };
    render(<AccountPhotoPrompt />);
    expect(getProfile).not.toHaveBeenCalled();
  });

  it('ignores a profile that belongs to another account', async () => {
    getProfile.mockResolvedValue({ fpArtistId: 8, fpAvatarUrl: null });
    render(<AccountPhotoPrompt />);
    await waitFor(() => expect(getProfile).toHaveBeenCalled());
    expect(screen.queryByText(title)).toBeNull();
  });

  it('"Ahora no" hides it for a week on this browser', async () => {
    getProfile.mockResolvedValue({ fpArtistId: 7, fpAvatarUrl: null });
    const view = render(<AccountPhotoPrompt />);
    fireEvent.click(await screen.findByRole('button', { name: /Ahora no|Not now/ }));
    expect(screen.queryByText(title)).toBeNull();
    view.unmount();
    queryClient = new QueryClient();
    render(<AccountPhotoPrompt />);
    expect(screen.queryByText(title)).toBeNull();
  });

  it('opens the photo editor', async () => {
    getProfile.mockResolvedValue({ fpArtistId: 7, fpAvatarUrl: null });
    render(<AccountPhotoPrompt />);
    fireEvent.click(await screen.findByRole('button', { name: /Agregar foto|Add photo/ }));
    expect(await screen.findByRole('dialog')).toBeTruthy();
    expect(screen.getByRole('button', { name: /Elegir foto|Choose photo/ })).toBeTruthy();
  });
});
