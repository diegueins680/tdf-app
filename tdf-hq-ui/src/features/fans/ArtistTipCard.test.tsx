import '@testing-library/jest-dom';
import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';

const options = jest.fn<(...args: unknown[]) => Promise<unknown>>();
const getPayPhone = jest.fn<(...args: unknown[]) => Promise<unknown>>();
const startArtistTip = jest.fn<(...args: unknown[]) => Promise<unknown>>();
jest.unstable_mockModule('../../api/artistTips', () => ({ ArtistTips: { options, getPayPhone } }));
const actual = await import('./artistTip');
jest.unstable_mockModule('./artistTip', () => ({
  ...actual,
  startArtistTip,
  storedTipLookupToken: (tipId: string) => (tipId === tipIdWithToken ? 'b'.repeat(64) : null),
}));
const { default: ArtistTipCard } = await import('./ArtistTipCard');

const tipIdWithToken = '7c1f2b4e-3a5d-4e6f-8a9b-0c1d2e3f4a5b';
const available = {
  artistId: 7,
  payphone: {
    available: true, currency: 'USD', minAmountMinor: 100, maxAmountMinor: 50000, platformFeeBps: 1000,
    processingFeeBps: 575, processingFeeFixedMinor: 0, processingFeePayer: 'provider',
  },
  stripe: { available: false },
};
let client: QueryClient;
const renderCard = (path = '/a/7') => {
  client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  return render(
    <MemoryRouter initialEntries={[path]}>
      <QueryClientProvider client={client}>
        <ArtistTipCard artistId={7} artistName="Diego Saa" />
      </QueryClientProvider>
    </MemoryRouter>,
  );
};

beforeEach(() => {
  options.mockReset();
  getPayPhone.mockReset();
  startArtistTip.mockReset();
});
afterEach(() => { cleanup(); client.clear(); });

it('shows nothing while the artist cannot take a PayPhone tip', async () => {
  options.mockResolvedValue({ ...available, payphone: { ...available.payphone, available: false } });
  const { container } = renderCard();
  await waitFor(() => expect(options).toHaveBeenCalled());
  expect(container).toBeEmptyDOMElement();
});

it('shows nothing when the tip options cannot be read', async () => {
  options.mockRejectedValue(new Error('not found'));
  const { container } = renderCard();
  await waitFor(() => expect(options).toHaveBeenCalled());
  expect(container).toBeEmptyDOMElement();
});

it('previews the split and starts the PayPhone payment with the fan email', async () => {
  options.mockResolvedValue(available);
  startArtistTip.mockResolvedValue({ redirected: true, notEnabled: false, notAvailable: false, inProgress: false, recoveryUnavailable: false });
  renderCard();
  fireEvent.click(await screen.findByRole('button', { name: 'Dar propina' }));
  fireEvent.click(screen.getByRole('button', { name: '$10.00' }));
  expect(screen.getByText('Diego Saa recibe $8.42 · TDF $1.00 · PayPhone $0.58')).toBeInTheDocument();
  const pay = screen.getByRole('button', { name: 'Pagar $10.00 con PayPhone' });
  expect(pay).toBeDisabled();
  fireEvent.change(screen.getByLabelText(/Tu correo/), { target: { value: 'Fan@Example.com ' } });
  fireEvent.change(screen.getByLabelText(/Mensaje para el artista/), { target: { value: 'Gracias\npor la música' } });
  fireEvent.click(pay);
  await waitFor(() => expect(startArtistTip).toHaveBeenCalledWith(7, {
    amountCents: 1000, currency: 'usd', tipperEmail: 'fan@example.com', message: 'Gracias por la música',
  }));
});

it('refuses an amount outside the limits', async () => {
  options.mockResolvedValue(available);
  renderCard();
  fireEvent.click(await screen.findByRole('button', { name: 'Dar propina' }));
  fireEvent.change(screen.getByLabelText('Monto (USD)'), { target: { value: '0.50' } });
  expect(screen.getByText('Entre $1.00 y $500.00')).toBeInTheDocument();
  expect(screen.getByRole('button', { name: 'Pagar con PayPhone' })).toBeDisabled();
});

it('thanks the fan when the returned tip is paid', async () => {
  options.mockResolvedValue(available);
  getPayPhone.mockResolvedValue({ status: 'paid', amountMinor: 1000, artistAmountMinor: 842 });
  renderCard(`/a/7?propina=${tipIdWithToken}`);
  expect(await screen.findByText(/Tu propina de \$10.00 llegó\. Diego Saa recibe \$8.42\./)).toBeInTheDocument();
  expect(getPayPhone).toHaveBeenCalledWith(7, tipIdWithToken, 'b'.repeat(64));
});

it('keeps an expired tip unconfirmed and reflects later settlement', async () => {
  options.mockResolvedValue(available);
  getPayPhone.mockResolvedValueOnce({ status: 'expired' }).mockResolvedValue({
    status: 'paid', amountMinor: 1000, artistAmountMinor: 842,
  });
  renderCard(`/a/7?propina=${tipIdWithToken}`);
  expect(await screen.findByText(/Aún esperamos la confirmación/)).toBeInTheDocument();
  expect(await screen.findByText(/Tu propina de .* llegó/, {}, { timeout: 7500 })).toBeInTheDocument();
}, 10000);
