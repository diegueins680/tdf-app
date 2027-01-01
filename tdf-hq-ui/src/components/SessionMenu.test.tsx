/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';
import type { FanProfileDTO } from '../api/types';

const session = { partyId: 76, username: 'domo', displayName: 'Domo Pululahua', roles: ['customer'] as string[], modules: [] };
const getProfileMock = jest.fn<() => Promise<FanProfileDTO>>();
const noop = () => undefined;

jest.unstable_mockModule('../session/SessionContext', () => ({
  useSession: () => ({ session, logout: noop }),
}));
jest.unstable_mockModule('../api/fans', () => ({
  Fans: { getProfile: () => getProfileMock() },
}));
jest.unstable_mockModule('../mobile/telemetry', () => ({
  useMobileTelemetry: () => noop,
}));
const sellerAccess = { value: false };
jest.unstable_mockModule('../hooks/useMerchSellerAccess', () => ({
  useMerchSellerAccess: () => sellerAccess.value,
}));
jest.unstable_mockModule('./AccountDialog', () => ({
  default: () => null,
}));
jest.unstable_mockModule('react-i18next', () => ({
  useTranslation: () => ({ t: (key: string) => key }),
}));

const { default: SessionMenu } = await import('./SessionMenu');

const profile = (overrides: Partial<FanProfileDTO> = {}): FanProfileDTO => ({
  fpArtistId: 76,
  fpDisplayName: 'Domo Pululahua',
  fpAvatarUrl: null,
  ...overrides,
} as FanProfileDTO);

const renderMenu = () => {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } });
  return render(
    <QueryClientProvider client={client}>
      <MemoryRouter><SessionMenu /></MemoryRouter>
    </QueryClientProvider>,
  );
};

describe('SessionMenu avatar', () => {
  beforeEach(() => {
    getProfileMock.mockReset();
    session.roles = ['customer'];
  });

  it('shows the profile picture, without sending a referrer to the image host', async () => {
    getProfileMock.mockResolvedValue(profile({ fpAvatarUrl: 'https://lh3.googleusercontent.com/a/x=s96-c' }));
    renderMenu();
    const image = await screen.findByRole('img', { name: 'Domo Pululahua' });
    expect(image.getAttribute('src')).toBe('https://lh3.googleusercontent.com/a/x=s96-c');
    expect(image.getAttribute('referrerpolicy')).toBe('no-referrer');
  });

  it('keeps the initial when the profile has no picture', async () => {
    getProfileMock.mockResolvedValue(profile({ fpAvatarUrl: '  ' }));
    const { container } = renderMenu();
    await waitFor(() => expect(getProfileMock).toHaveBeenCalled());
    expect(screen.queryByRole('img')).toBeNull();
    expect(container.textContent).toContain('D');
  });

  it("ignores a cached profile that belongs to someone else", async () => {
    getProfileMock.mockResolvedValue(profile({ fpArtistId: 9, fpAvatarUrl: 'https://lh3.googleusercontent.com/a/other' }));
    renderMenu();
    await waitFor(() => expect(getProfileMock).toHaveBeenCalled());
    expect(screen.queryByRole('img')).toBeNull();
  });

  it('does not ask the fan profile API for accounts without a Fan or Customer role', async () => {
    session.roles = ['engineer'];
    const { container } = renderMenu();
    await new Promise((resolve) => setTimeout(resolve, 20));
    expect(getProfileMock).not.toHaveBeenCalled();
    expect(container.textContent).toContain('D');
  });
});

describe('SessionMenu store entry', () => {
  beforeEach(() => {
    getProfileMock.mockReset().mockResolvedValue(profile());
    session.roles = ['customer'];
  });
  afterEach(() => { sellerAccess.value = false; });

  it('offers "Mi tienda" to an account with a store or a redeemed merchant invitation', async () => {
    sellerAccess.value = true;
    renderMenu();
    fireEvent.click(screen.getByRole('button', { name: 'sessionMenu.open' }));
    expect(await screen.findByRole('menuitem', { name: 'Mi tienda' })).toBeTruthy();
  });

  it('does not offer it to other accounts', async () => {
    renderMenu();
    fireEvent.click(screen.getByRole('button', { name: 'sessionMenu.open' }));
    await screen.findByRole('menuitem', { name: 'sessionMenu.account' });
    expect(screen.queryByRole('menuitem', { name: 'Mi tienda' })).toBeNull();
  });
});
