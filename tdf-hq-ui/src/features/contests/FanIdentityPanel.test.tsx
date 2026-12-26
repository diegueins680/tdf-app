import { jest } from '@jest/globals';
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';

const post = jest.fn<(path: string, body: Record<string, unknown>) => Promise<unknown>>();
jest.unstable_mockModule('../../api/client', () => ({ get: jest.fn(), post, put: jest.fn(), patch: jest.fn(), del: jest.fn(), postForm: jest.fn() }));
jest.unstable_mockModule('../../config/appConfig', () => ({ FAN_VERIFICATION_WHATSAPP: undefined }));
jest.unstable_mockModule('../../config/apiBase', () => ({ resolveApiBase: () => 'https://api.test' }));
const { default: FanIdentityPanel, whatsappCodeUrl } = await import('./FanIdentityPanel');
afterEach(() => { cleanup(); post.mockReset(); jest.useRealTimers(); });
const none = { google: false, whatsapp: false, code: null, expiresAt: null, problem: null };

it('asks for both steps and starts a code on request', async () => {
  post.mockResolvedValue({});
  const refresh = jest.fn(() => Promise.resolve());
  render(<FanIdentityPanel edition="batalla-de-bandas-2027" identity={none} refresh={refresh} whatsappNumber="593990000099" />);
  expect(screen.getByRole('heading', { name: 'Prepárate para apoyar' })).toBeTruthy();
  expect(screen.getByText(/Continuar con Google/)).toBeTruthy();
  fireEvent.click(screen.getByRole('button', { name: 'Verificar mi número' }));
  await waitFor(() => expect(post).toHaveBeenCalledWith('/contests/batalla-de-bandas-2027/identity-start', {}));
  expect(refresh).toHaveBeenCalled();
});

it('shows the exact message to send and checks for it while the code is live', () => {
  jest.useFakeTimers();
  const refresh = jest.fn(() => Promise.resolve());
  render(<FanIdentityPanel edition="e" identity={{ ...none, google: true, code: 'ABCD2345', expiresAt: '2027-01-01T00:00:00Z' }} refresh={refresh} whatsappNumber="593990000099" />);
  expect(screen.getByRole('link', { name: 'Abrir WhatsApp' }).getAttribute('href')).toBe('https://wa.me/593990000099?text=Mi%20c%C3%B3digo%20TDF-ABCD2345');
  act(() => { jest.advanceTimersByTime(10000); });
  expect(refresh).toHaveBeenCalledTimes(2);
  expect(whatsappCodeUrl('1', 'X')).toContain('TDF-X');
});

it('offers no code until a verification number is configured', () => {
  render(<FanIdentityPanel edition="e" identity={none} refresh={jest.fn(() => Promise.resolve())} />);
  expect(screen.getByText(/abrirá antes de la competencia/)).toBeTruthy();
  expect(screen.queryByRole('button', { name: 'Verificar mi número' })).toBeNull();
});

it('explains a number already used and confirms a complete identity', () => {
  render(<FanIdentityPanel edition="e" identity={{ ...none, google: true, problem: 'phone-in-use' }} refresh={jest.fn(() => Promise.resolve())} />);
  expect(screen.getByRole('alert').textContent).toMatch(/ya verificó otra cuenta/);
  cleanup();
  render(<FanIdentityPanel edition="e" identity={{ ...none, google: true, whatsapp: true }} refresh={jest.fn(() => Promise.resolve())} />);
  expect(screen.getByRole('heading', { name: 'Tu apoyo cuenta' })).toBeTruthy();
  expect(screen.queryByRole('button')).toBeNull();
});
