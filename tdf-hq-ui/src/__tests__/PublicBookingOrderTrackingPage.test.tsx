/** @jest-environment jsdom */
import i18n from '../i18n';
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { Link, MemoryRouter, Route, Routes } from 'react-router-dom';
import { jest } from '@jest/globals';

const selectTransfer = jest.fn<(...args: unknown[]) => Promise<unknown>>();
const submitEvidence = jest.fn<(...args: unknown[]) => Promise<unknown>>();
const getPublicCheckoutMock = jest.fn<() => Promise<unknown>>();
const confirmPublicDatafastStatusMock = jest.fn<() => Promise<unknown>>();

jest.unstable_mockModule('../api/bookings', () => ({
  loadPublicBookingLookupToken: (bookingId: number) =>
    window.sessionStorage.getItem(`tdf-service-booking-order-lookup:${bookingId}`),
  Bookings: {
    getPublicCheckout: getPublicCheckoutMock,
    selectPublicManualPayment: selectTransfer,
    submitPublicManualEvidence: submitEvidence,
    confirmPublicDatafastStatus: confirmPublicDatafastStatusMock,
  },
}));

const { default: PublicBookingOrderTrackingPage } = await import('../pages/PublicBookingOrderTrackingPage');

const checkoutFixture = (paymentStatus: string) => ({
  booking: {
    bookingId: 456,
    title: 'Studio booking',
    startsAt: '2030-01-01T17:00:00Z',
    endsAt: '2030-01-01T19:00:00Z',
    status: paymentStatus === 'paid' ? 'Confirmed' : 'Tentative',
    resources: [],
  },
  checkoutId: 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa',
  lookupToken: null,
  paymentStatus,
  fulfillmentStatus: paymentStatus === 'paid' ? 'confirmed' : 'on_hold',
  holdExpiresAt: '2030-01-01T16:15:00Z',
  quote: {
    policyVersion: 'studio-v1',
    currency: 'USD',
    durationMinutes: 120,
    subtotalMinor: 20000,
    taxMinor: 3000,
    totalMinor: 23000,
    depositMinor: 11500,
    balanceMinor: 11500,
    depositBps: 5000,
    termsVersion: 'studio-terms-v1',
  },
  paymentMethods: [],
});

const flush = async () => {
  await act(async () => {
    await new Promise((resolve) => setTimeout(resolve, 0));
  });
};

describe('PublicBookingOrderTrackingPage', () => {
  let container: HTMLDivElement;
  let root: Root;

  beforeAll(() => {
    (globalThis as unknown as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT = true;
  });

  beforeEach(async () => {
    await i18n.changeLanguage('es');
    window.sessionStorage.clear();
    window.sessionStorage.setItem('tdf-service-booking-order-lookup:456', 'lookup-secret');
    getPublicCheckoutMock.mockReset();
    confirmPublicDatafastStatusMock.mockReset();
    container = document.createElement('div');
    document.body.appendChild(container);
    root = createRoot(container);
  });

  afterEach(async () => {
    await act(async () => root.unmount());
    container.remove();
  });

  it('selects bank transfer and submits a reference on the recovered order', async () => {
    const order = { ...checkoutFixture('awaiting_payment'), paymentMethods: ['bank_transfer'] };
    const manual = (status: string) => ({ ...order, manualPayment: { status, paymentMethod: 'bank_transfer' } });
    getPublicCheckoutMock.mockResolvedValue(order);
    selectTransfer.mockResolvedValue(manual('awaiting_evidence'));
    submitEvidence.mockResolvedValue(manual('submitted'));
    await act(async () => {
      root.render(<MemoryRouter initialEntries={['/reservas/orden/456']}><Routes>
        <Route path="/reservas/orden/:bookingId" element={<PublicBookingOrderTrackingPage />} />
      </Routes></MemoryRouter>);
    });
    await flush();
    const button = (label: string) => [...container.querySelectorAll('button')].find(b => b.textContent === label)!;
    await act(async () => button('Elegir transferencia bancaria').click());
    expect(selectTransfer).toHaveBeenCalledWith(456, 'lookup-secret');
    const input = container.querySelector('input')!;
    expect(button('Enviar referencia para revisión').disabled).toBe(true);
    await act(async () => {
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(input, ' REF-123 ');
      input.dispatchEvent(new Event('input', { bubbles: true }));
    });
    await act(async () => button('Enviar referencia para revisión').click());
    expect(submitEvidence).toHaveBeenCalledWith(456, 'REF-123', 'lookup-secret');
    expect(container.textContent).toContain('espera revisión independiente');
    expect(container.textContent).not.toContain('Enviar referencia para revisión');
    expect(container.textContent).not.toContain('Depósito verificado');
  });

  it('requires a fresh order read after an ambiguous bank selection', async () => {
    getPublicCheckoutMock.mockResolvedValue({ ...checkoutFixture('awaiting_payment'), paymentMethods: ['bank_transfer'] });
    selectTransfer.mockRejectedValueOnce(new Error('response lost'));
    await act(async () => {
      root.render(<MemoryRouter initialEntries={['/reservas/orden/456']}><Routes>
        <Route path="/reservas/orden/:bookingId" element={<PublicBookingOrderTrackingPage />} />
      </Routes></MemoryRouter>);
    });
    await flush();
    const button = (label: string) => [...container.querySelectorAll('button')].find(b => b.textContent === label);
    await act(async () => button('Elegir transferencia bancaria')!.click());
    expect(button('Elegir transferencia bancaria')).toBeUndefined();
    getPublicCheckoutMock.mockResolvedValueOnce({
      ...checkoutFixture('awaiting_payment'), paymentMethods: ['bank_transfer'],
      manualPayment: { paymentMethod: 'bank_transfer', status: 'awaiting_evidence' },
    });
    await act(async () => button('Verificar de nuevo')!.click());
    expect(button('Elegir transferencia bancaria')).toBeUndefined();
    expect(button('Enviar referencia para revisión')).toBeDefined();
  });

  it('treats a Datafast browser return as pending until the server verifies it', async () => {
    confirmPublicDatafastStatusMock.mockResolvedValue(checkoutFixture('processing'));
    await act(async () => {
      root.render(
        <MemoryRouter initialEntries={['/reservas/orden/456?resourcePath=%2Fv1%2Fcheckouts%2Fabc%2Fpayment']}>
          <Routes>
            <Route path="/reservas/orden/:bookingId" element={<PublicBookingOrderTrackingPage />} />
          </Routes>
        </MemoryRouter>,
      );
    });
    await flush();

    expect(confirmPublicDatafastStatusMock).toHaveBeenCalledWith(
      456,
      '/v1/checkouts/abc/payment',
      'lookup-secret',
    );
    expect(container.textContent).toContain('Pago en verificación');
    expect(container.textContent).toContain('Aún no lo damos por pagado');
    expect(container.textContent).not.toContain('Depósito verificado');
  });

  it('changes the language of payment evidence without repeating provider confirmation', async () => {
    confirmPublicDatafastStatusMock.mockResolvedValue(checkoutFixture('processing'));
    await act(async () => {
      root.render(
        <MemoryRouter initialEntries={['/reservas/orden/456?resourcePath=synthetic']}>
          <Routes><Route path="/reservas/orden/:bookingId" element={<PublicBookingOrderTrackingPage />} /></Routes>
        </MemoryRouter>,
      );
    });
    await flush();
    expect(container.textContent).toContain('Pago en verificación');
    await act(async () => { await i18n.changeLanguage('en'); });
    expect(container.textContent).toContain('Payment under review');
    expect(container.textContent).toContain('Service: on hold');
    expect(confirmPublicDatafastStatusMock).toHaveBeenCalledTimes(1);
  });

  it.each([
    ['refunded', 'Deposit refunded'],
    ['partially_refunded', 'Deposit partially refunded'],
    ['chargeback', 'Payment disputed'],
    ['expired', 'Booking hold ended'],
    ['paid', 'Deposit verified'],
  ])('shows the %s deposit separately from service cancellation', async (status, title) => {
    await i18n.changeLanguage('en');
    getPublicCheckoutMock.mockResolvedValue({ ...checkoutFixture(status), fulfillmentStatus: 'cancelled' });
    await act(async () => {
      root.render(
        <MemoryRouter initialEntries={['/reservas/orden/456']}>
          <Routes><Route path="/reservas/orden/:bookingId" element={<PublicBookingOrderTrackingPage />} /></Routes>
        </MemoryRouter>,
      );
    });
    await flush();
    expect(container.textContent).toContain(title);
    expect(container.textContent).toContain('Service: cancelled');
    expect(container.textContent).not.toContain('Held until:');
  });

  it('clears the previous order when another tracking link lacks browser access', async () => {
    await i18n.changeLanguage('en');
    getPublicCheckoutMock.mockResolvedValue(checkoutFixture('paid'));
    await act(async () => {
      root.render(
        <MemoryRouter initialEntries={['/reservas/orden/456']}>
          <Link to="/reservas/orden/789">Other order</Link>
          <Routes><Route path="/reservas/orden/:bookingId" element={<PublicBookingOrderTrackingPage />} /></Routes>
        </MemoryRouter>,
      );
    });
    await flush();
    expect(container.textContent).toContain('Deposit verified');
    await act(async () => { container.querySelector<HTMLAnchorElement>('a[href="/reservas/orden/789"]')!.click(); });
    expect(container.textContent).toContain('This browser doesn’t have the secure link');
    expect(container.textContent).not.toContain('Deposit verified');
    expect(getPublicCheckoutMock).toHaveBeenCalledTimes(1);
  });

  it('shows verified wording only for a server-paid checkout', async () => {
    getPublicCheckoutMock.mockResolvedValue(checkoutFixture('paid'));
    await act(async () => {
      root.render(
        <MemoryRouter initialEntries={['/reservas/orden/456']}>
          <Routes>
            <Route path="/reservas/orden/:bookingId" element={<PublicBookingOrderTrackingPage />} />
          </Routes>
        </MemoryRouter>,
      );
    });
    await flush();

    expect(getPublicCheckoutMock).toHaveBeenCalledWith(456, 'lookup-secret');
    expect(container.textContent).toContain('Depósito verificado');
    expect(container.textContent).not.toContain('Pago: paid');
  });

  it('shows manual evidence review without claiming payment success', async () => {
    getPublicCheckoutMock.mockResolvedValue({
      ...checkoutFixture('awaiting_payment'),
      manualPayment: {
        paymentMethod: 'bank_transfer',
        status: 'under_review',
        submittedAt: '2030-01-01T15:05:00Z',
      },
    });
    await act(async () => {
      root.render(
        <MemoryRouter initialEntries={['/reservas/orden/456']}>
          <Routes>
            <Route path="/reservas/orden/:bookingId" element={<PublicBookingOrderTrackingPage />} />
          </Routes>
        </MemoryRouter>,
      );
    });
    await flush();

    expect(container.textContent).toContain('está bajo revisión financiera');
    expect(container.textContent).not.toContain('awaiting_payment');
    expect(container.textContent).not.toContain('Depósito verificado');
  });
});
