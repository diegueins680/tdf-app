import { jest } from '@jest/globals';
import { fireEvent, render, screen } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';
import type {
  ServiceStorefrontOrderCreate,
  ServiceStorefrontOrderDTO,
  ServiceStorefrontPackageDTO,
} from '../api/serviceStorefront';

const packageDto: ServiceStorefrontPackageDTO = {
  sspId: 'package-1',
  sspServiceKind: 'Mastering',
  sspTier: 'Pro',
  sspName: 'Mastering Profesional',
  sspDescription: 'Paquete autorizado',
  sspPriceUsdCents: 7000,
  sspCurrency: 'USD',
  sspMinSongCount: 1,
  sspMaxSongCount: 3,
  sspTurnaroundDays: 5,
  sspRevisionCount: 2,
  sspDeliverables: [],
  sspFeatures: [],
  sspActive: true,
  sspSortOrder: 1,
};

const createdOrder: ServiceStorefrontOrderDTO = {
  ssoId: 'order-id',
  ssoOrderNumber: 'TDF-REAL1234',
  ssoBuyerName: 'Test Buyer',
  ssoBuyerEmail: 'buyer@example.com',
  ssoPackageId: packageDto.sspId,
  ssoServiceKind: packageDto.sspServiceKind,
  ssoTier: packageDto.sspTier,
  ssoPriceUsdCents: packageDto.sspPriceUsdCents,
  ssoCurrency: 'USD',
  ssoStatus: 'awaiting_payment',
  ssoLookupToken: 'private-lookup-token',
  ssoSongCount: 1,
  ssoCreatedAt: '2030-01-01T00:00:00Z',
  ssoUpdatedAt: '2030-01-01T00:00:00Z',
};

const listPackagesMock = jest.fn<() => Promise<ServiceStorefrontPackageDTO[]>>();
const createOrderMock = jest.fn<(idempotencyKey: string, payload: ServiceStorefrontOrderCreate) => Promise<ServiceStorefrontOrderDTO>>();
const selectManualPaymentMock = jest.fn<() => Promise<ServiceStorefrontOrderDTO>>();
const createDatafastCheckoutMock = jest.fn<() => Promise<never>>();
const loadAvailableCheckoutMethodsMock = jest.fn();

const EmptyIcon = () => null;
jest.unstable_mockModule('@mui/icons-material', () => ({
  MusicNote: EmptyIcon,
  CheckCircle: EmptyIcon,
  ExpandMore: EmptyIcon,
  ArrowBack: EmptyIcon,
  ArrowForward: EmptyIcon,
  Headphones: EmptyIcon,
  Mic: EmptyIcon,
  Album: EmptyIcon,
  Timer: EmptyIcon,
  Refresh: EmptyIcon,
  Security: EmptyIcon,
  Speed: EmptyIcon,
}));

jest.unstable_mockModule('../api/serviceStorefront', () => ({
  ServiceStorefront: {
    listPackages: listPackagesMock,
    createOrder: createOrderMock,
    selectManualPayment: selectManualPaymentMock,
    createDatafastCheckout: createDatafastCheckoutMock,
    createPaypalOrder: jest.fn(),
    capturePaypalOrder: jest.fn(),
  },
}));

let sessionMock: { displayName?: string; username?: string } | null = null;
jest.unstable_mockModule('../session/SessionContext', () => ({
  useSession: () => ({ session: sessionMock, loading: false }),
  getStoredSessionToken: () => null,
  getActiveSession: () => sessionMock,
}));
jest.unstable_mockModule('../api/paymentCapabilities', () => ({
  loadAvailableCheckoutMethods: loadAvailableCheckoutMethodsMock,
}));

jest.unstable_mockModule('../components/reviews/ExperienceReviews', () => ({
  default: () => null,
}));

const { default: MixingMasteringPage } = await import('./MixingMasteringPage');

const renderPage = () => {
  const queryClient = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  return render(
    <MemoryRouter>
      <QueryClientProvider client={queryClient}>
        <MixingMasteringPage />
      </QueryClientProvider>
    </MemoryRouter>,
  );
};

const reachPaymentStep = async () => {
  renderPage();
  fireEvent.click(await screen.findByRole('button', { name: 'Seleccionar' }, { timeout: 15_000 }));
  fireEvent.change(screen.getByRole('textbox', { name: /Tu nombre/ }), { target: { value: 'Test Buyer' } });
  fireEvent.change(screen.getByRole('textbox', { name: /Email/ }), { target: { value: 'buyer@example.com' } });
  fireEvent.click(screen.getByRole('button', { name: 'Continuar al pago' }));
};

describe('MixingMasteringPage commercial truthfulness', () => {
  beforeEach(() => {
    listPackagesMock.mockReset().mockResolvedValue([packageDto]);
    createOrderMock.mockReset();
    selectManualPaymentMock.mockReset();
    createDatafastCheckoutMock.mockReset();
    loadAvailableCheckoutMethodsMock.mockReset().mockResolvedValue({
      datafast: true,
      paypal: false,
      bankTransfer: true,
    });
    window.sessionStorage.clear();
    sessionMock = null;
  });

  it('preserves the package cents from selection through the amount offered for payment', async () => {
    listPackagesMock.mockResolvedValueOnce([{ ...packageDto, sspPriceUsdCents: 4075 }]);
    renderPage();
    expect(await screen.findByText('$40.75')).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: 'Seleccionar' }));
    expect(screen.getByText(/Servicio seleccionado/).textContent).toContain('$40.75 USD');
    fireEvent.change(screen.getByRole('textbox', { name: /Tu nombre/ }), { target: { value: 'Test Buyer' } });
    fireEvent.change(screen.getByRole('textbox', { name: /Email/ }), { target: { value: 'buyer@example.com' } });
    fireEvent.click(screen.getByRole('button', { name: 'Continuar al pago' }));
    expect(screen.getAllByText('$40.75 USD')).toHaveLength(2);
    expect(loadAvailableCheckoutMethodsMock).toHaveBeenCalledWith(expect.objectContaining({
      currency: 'USD', amountMinor: 4075, productFlow: 'professional_service',
    }));
  });

  it('starts the contact step from what a signed-in account already knows', async () => {
    sessionMock = { displayName: 'Elena Paredes', username: 'elena@example.com' };
    renderPage();
    fireEvent.click(await screen.findByRole('button', { name: 'Seleccionar' }, { timeout: 15_000 }));
    expect(screen.getByRole<HTMLInputElement>('textbox', { name: /Tu nombre/ }).value).toBe('Elena Paredes');
    expect(screen.getByRole<HTMLInputElement>('textbox', { name: /Email/ }).value).toBe('elena@example.com');
  });

  it('does not fabricate an order or show success after the API fails', async () => {
    createOrderMock.mockRejectedValueOnce(new Error('API unavailable; no order was created'));
    await reachPaymentStep();
    fireEvent.click(await screen.findByRole('button', { name: /Datafast/ }));
    // Datafast asks for the buyer's document and address before any order exists.
    fireEvent.change(await screen.findByLabelText(/Número de documento/), { target: { value: '1710034065' } });
    fireEvent.change(screen.getByLabelText(/Dirección/), { target: { value: 'Av. Amazonas N34' } });
    fireEvent.click(screen.getByRole('button', { name: 'Continuar' }));

    expect(await screen.findByText('API unavailable; no order was created')).toBeTruthy();
    expect(screen.queryByText('Pedido creado')).toBeNull();
    expect(document.body.textContent).not.toContain('(Demo)');
    expect(document.body.textContent).not.toMatch(/TDF-[A-Z0-9]{6,}/);
  });

  it('keeps bank transfer pending and links to the service tracker', async () => {
    createOrderMock.mockResolvedValueOnce(createdOrder);
    selectManualPaymentMock.mockResolvedValueOnce({
      ...createdOrder,
      ssoStatus: 'awaiting_manual_confirmation',
      ssoLookupToken: null,
      ssoPaymentProvider: 'bank_transfer',
    });
    await reachPaymentStep();
    fireEvent.click(await screen.findByRole('button', { name: /Transferencia bancaria/ }));

    expect(await screen.findByText('Pedido creado')).toBeTruthy();
    expect(screen.getByText(/todavía no es un pago/)).toBeTruthy();
    const trackingLink = screen.getByRole('link', { name: 'Ver estado del pedido' });
    expect(trackingLink.getAttribute('href')).toContain('/mezcla-mastering/pedido/TDF-REAL1234#access=private-lookup-token');
    expect(trackingLink.getAttribute('href')).not.toContain('/marketplace/orden/');
  });

  it('fails closed when the canonical capability check finds no route', async () => {
    loadAvailableCheckoutMethodsMock.mockResolvedValueOnce({
      datafast: false,
      paypal: false,
      bankTransfer: false,
    });
    await reachPaymentStep();

    expect(await screen.findByText(/No hay un método de pago verificado/)).toBeTruthy();
    expect(screen.queryByRole('button', { name: /Datafast/ })).toBeNull();
    expect(screen.queryByRole('button', { name: /PayPal/ })).toBeNull();
    expect(screen.queryByRole('button', { name: /Transferencia bancaria/ })).toBeNull();
  });
});
