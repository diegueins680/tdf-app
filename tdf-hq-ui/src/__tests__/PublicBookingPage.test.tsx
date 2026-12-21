import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { createRoot, type Root } from 'react-dom/client';
import { act } from 'react';
import type { ComponentProps } from 'react';
import { DateTime } from 'luxon';
import { MemoryRouter, Route, Routes } from 'react-router-dom';
import type { ServiceCatalogDTO } from '../api/types';
import { formatCurrencyForUser } from '../utils/formatters';

// The page formats amounts and dates for the visitor's locale (Spanish here).
const usd = (amount: number) => formatCurrencyForUser(amount, 'USD');
const escapeRegExp = (value: string) => value.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');

jest.setTimeout(15_000);

interface CreatePublicPayload {
  pbServiceOfferingId: string;
  pbResourceIds?: string[] | null;
}

interface CreatePublicCheckoutPayload {
  pbcServiceOfferingId: string;
  pbcDurationMinutes: number;
  pbcTermsAccepted: boolean;
  pbcResourceIds?: string[] | null;
}

interface PublicRoomItem {
  roomId: string;
  rName: string;
  rBookable: boolean;
}

type PublicServiceCatalogItem = ServiceCatalogDTO;

const BAND_RECORDING_ID = '11111111-1111-4111-8111-111111111111';
const DJ_PRACTICE_ID = '22222222-2222-4222-8222-222222222222';

const defaultPublicServices: PublicServiceCatalogItem[] = [
  {
    scId: BAND_RECORDING_ID,
    scCode: 'band-recording',
    scName: 'Grabación de banda',
    scNameEs: 'Grabación de banda',
    scNameEn: 'Band recording',
    scCategoryId: '33333333-3333-4333-8333-333333333333',
    scKind: 'recording',
    scPricingModelId: '44444444-4444-4444-8444-444444444444',
    scPricingModel: 'hourly',
    scRateCents: 10000,
    scCurrency: 'USD',
    scCurrencyId: '55555555-5555-4555-8555-555555555555',
    scBillingUnit: 'hour',
    scTaxRateCode: 'ec-iva-standard',
    scDefaultDurationMinutes: 120,
    scRequiresEngineer: true,
    scDefaultResources: [
      {
        sdrResourceId: '1',
        sdrResourceName: 'Live Room',
        sdrSelectionModeId: '66666666-6666-4666-8666-666666666666',
        sdrSelectionMode: 'all',
        sdrSortOrder: 10,
      },
      {
        sdrResourceId: '2',
        sdrResourceName: 'Control Room',
        sdrSelectionModeId: '66666666-6666-4666-8666-666666666666',
        sdrSelectionMode: 'all',
        sdrSortOrder: 20,
      },
    ],
    scSortOrder: 10,
    scActive: true,
  },
  {
    scId: DJ_PRACTICE_ID,
    scCode: 'dj-booth-practice',
    scName: 'Práctica en DJ Booth',
    scNameEs: 'Práctica en DJ Booth',
    scNameEn: 'DJ Booth practice',
    scCategoryId: '77777777-7777-4777-8777-777777777777',
    scKind: 'dj-practice',
    scPricingModelId: '44444444-4444-4444-8444-444444444444',
    scPricingModel: 'hourly',
    scRateCents: 5000,
    scCurrency: 'USD',
    scCurrencyId: '55555555-5555-4555-8555-555555555555',
    scBillingUnit: 'hour',
    scTaxRateCode: 'ec-iva-standard',
    scDefaultDurationMinutes: 60,
    scRequiresEngineer: false,
    scDefaultResources: [
      {
        sdrResourceId: '3',
        sdrResourceName: 'DJ Booth',
        sdrSelectionModeId: '88888888-8888-4888-8888-888888888888',
        sdrSelectionMode: 'first-available',
        sdrSortOrder: 10,
      },
    ],
    scSortOrder: 20,
    scActive: true,
  },
];

const createPublicMock = jest.fn<
  (payload: CreatePublicPayload, idempotencyKey: string) => Promise<{ bookingId: number }>
>(
  () => Promise.resolve({ bookingId: 123 }),
);
const createPublicCheckoutMock = jest.fn<
  (payload: CreatePublicCheckoutPayload, idempotencyKey: string) => Promise<{
    booking: {
      bookingId: number;
      title: string;
      startsAt: string;
      endsAt: string;
      status: string;
      serviceOfferingId: string;
      serviceType: string;
      resources: [];
    };
    checkoutId: string;
    lookupToken: string;
    paymentStatus: string;
    fulfillmentStatus: string;
    holdExpiresAt: string;
    quote: {
      policyVersion: string;
      currency: string;
      durationMinutes: number;
      subtotalMinor: number;
      taxMinor: number;
      totalMinor: number;
      depositMinor: number;
      balanceMinor: number;
      depositBps: number;
      termsVersion: string;
    };
    paymentMethods: ('datafast' | 'paypal' | 'bank_transfer')[];
    manualPayment?: {
      paymentMethod: 'bank_transfer';
      status: 'awaiting_evidence' | 'submitted' | 'under_review' | 'approved' | 'rejected';
      submittedAt?: string | null;
    } | null;
  }>
>(() => Promise.resolve(bookingFixture()));
function bookingFixture(): Awaited<ReturnType<typeof createPublicCheckoutMock>> {
  return {
    booking: {
      bookingId: 456,
      title: 'Grabacion de banda',
      startsAt: '2030-01-01T17:00:00Z',
      endsAt: '2030-01-01T19:00:00Z',
      status: 'Tentative',
      serviceOfferingId: BAND_RECORDING_ID,
      serviceType: 'Grabacion de banda',
      resources: [],
    },
    checkoutId: 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa',
    lookupToken: 'lookup-secret',
    paymentStatus: 'awaiting_payment',
    fulfillmentStatus: 'on_hold',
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
  };
}
type CheckoutFixture = Awaited<ReturnType<typeof createPublicCheckoutMock>>;
const createDatafast = jest.fn();
const createPaypal = jest.fn();
const getOrder = jest.fn<() => Promise<CheckoutFixture>>();
const selectManualMock = jest.fn<() => Promise<CheckoutFixture>>();
const submitManualMock = jest.fn<(id: number, reference: string, token: string) => Promise<CheckoutFixture>>();
const storePublicBookingLookupTokenMock = jest.fn();
const logoutMock = jest.fn();
const listPublicServicesMock = jest.fn<() => Promise<PublicServiceCatalogItem[]>>(
  () => Promise.resolve([]),
);
const listPublicEngineersMock = jest.fn<() => Promise<{ peId: number; peName: string }[]>>(() => Promise.resolve([]));
const defaultPublicRooms: PublicRoomItem[] = [
  { roomId: 'room-live', rName: 'Live Room', rBookable: true },
  { roomId: 'room-control', rName: 'Control Room', rBookable: true },
  { roomId: 'room-vocal', rName: 'Vocal Booth', rBookable: true },
];
const listPublicRoomsMock = jest.fn<() => Promise<PublicRoomItem[]>>(
  () => Promise.resolve(defaultPublicRooms),
);

jest.unstable_mockModule('../api/bookings', () => ({
  getOrCreatePublicBookingIdempotency: async (
    _scope: string,
    payload: unknown,
    current?: { fingerprint: string; key: string } | null,
  ) => current ?? ({ fingerprint: JSON.stringify(payload), key: 'service-booking-test-idempotency' }),
  loadPublicBookingLookupToken: () => 'lookup-secret',
  storePublicBookingLookupToken: storePublicBookingLookupTokenMock,
  Bookings: {
    createPublic: createPublicMock,
    createPublicCheckout: createPublicCheckoutMock,
    getPublicCheckout: getOrder,
    createPublicDatafastCheckout: createDatafast,
    createPublicPaypalOrder: createPaypal,
    capturePublicPaypalOrder: jest.fn(),
    selectPublicManualPayment: selectManualMock,
    submitPublicManualEvidence: submitManualMock,
  },
}));

jest.unstable_mockModule('../api/services', () => ({
  Services: {
    listPublic: () => listPublicServicesMock(),
  },
}));

jest.unstable_mockModule('../api/rooms', () => ({
  Rooms: {
    listPublic: () => listPublicRoomsMock(),
  },
}));

jest.unstable_mockModule('../api/engineers', () => ({
  Engineers: {
    listPublic: () => listPublicEngineersMock(),
  },
}));

let bookingSession: { username: string; displayName: string; roles: string[]; partyId: number } | null = null;

jest.unstable_mockModule('../session/SessionContext', () => ({
  useSession: () => ({ session: bookingSession, logout: logoutMock }),
  getStoredSessionToken: () => null,
}));

const { default: PublicBookingPage, resolveFirstAvailableShortcut } = await import('../pages/PublicBookingPage');

const { default: TrackingPage } = await import('../pages/PublicBookingOrderTrackingPage');

const flushPromises = () => new Promise<void>((resolve) => setTimeout(resolve, 0));

const renderPage = async (
  container: HTMLElement,
  options: { route?: string; props?: ComponentProps<typeof PublicBookingPage> } = {},
) => {
  const qc = new QueryClient({
    defaultOptions: { queries: { retry: false, gcTime: 0 } },
  });
  let root: Root | null = createRoot(container);
  await act(async () => {
    root?.render(
      <MemoryRouter
        initialEntries={[options.route ?? '/reservar']}
      >
        <QueryClientProvider client={qc}>
          <PublicBookingPage {...options.props} />
        </QueryClientProvider>
      </MemoryRouter>,
    );
    await flushPromises();
  });
  return {
    qc,
    rerender: async () => {
      await act(async () => {
        root?.render(<MemoryRouter initialEntries={[options.route ?? '/reservar']}>
          <QueryClientProvider client={qc}><PublicBookingPage {...options.props} /></QueryClientProvider>
        </MemoryRouter>);
        await flushPromises();
      });
    },
    cleanup: async () => {
      if (!root) return;
      await act(async () => {
        root?.unmount();
        await flushPromises();
      });
      root = null;
    },
  };
};

const getInputByLabel = (container: HTMLElement, labelText: string) => {
  const labels = Array.from(container.querySelectorAll('label'));
  const label = labels.find((el) => {
    const text = (el.textContent ?? '').replace('*', '').trim();
    return text === labelText;
  });
  if (!label) throw new Error(`Label not found: ${labelText}`);
  const forId = label.getAttribute('for');
  if (forId) {
    const input = document.getElementById(forId);
    if (input && input instanceof HTMLInputElement) return input;
  }
  const fallback = label.parentElement?.querySelector<HTMLInputElement>('input,textarea');
  if (!fallback) throw new Error(`Input not found for label: ${labelText}`);
  return fallback;
};

const setInputValue = (input: HTMLInputElement, value: string) => {
  const descriptor = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value');
  if (descriptor?.set) {
    descriptor.set.call(input, value);
  } else {
    input.value = value;
  }
  input.dispatchEvent(new Event('input', { bubbles: true }));
  input.dispatchEvent(new Event('change', { bubbles: true }));
};

const clickButtonByText = (container: HTMLElement, label: string) => {
  const button = Array.from(container.querySelectorAll('button')).find(
    (candidate) => candidate.textContent?.trim() === label,
  );
  if (!button) throw new Error(`Button not found: ${label}`);
  button.click();
};

const submitBookingForm = (container: HTMLElement) => {
  const form = container.querySelector('form');
  if (!form) throw new Error('Form not found');
  form.dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
};

const clickCheckboxNearText = (container: HTMLElement, text: string) => {
  const textEl = Array.from(container.querySelectorAll<HTMLElement>('*')).find((el) => {
    if (el.children.length > 0) return false;
    return (el.textContent ?? '').trim() === text;
  });
  if (!textEl) throw new Error(`Text not found: ${text}`);
  let current: HTMLElement | null = textEl;
  while (current && current !== container) {
    const checkboxes = current.querySelectorAll<HTMLInputElement>('input[type="checkbox"]');
    if (checkboxes.length === 1) {
      const checkbox = checkboxes.item(0);
      if (!checkbox) throw new Error(`Checkbox not found near: ${text}`);
      checkbox.click();
      return checkbox;
    }
    current = current.parentElement;
  }
  throw new Error(`Checkbox not found near: ${text}`);
};

describe('PublicBookingPage', () => {
  beforeAll(() => {
    (globalThis as unknown as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT = true;
  });

  beforeEach(() => {
    createPublicMock.mockClear();
    createPublicCheckoutMock.mockClear();
    selectManualMock.mockReset(); submitManualMock.mockReset();
    storePublicBookingLookupTokenMock.mockClear();
    listPublicServicesMock.mockReset();
    listPublicServicesMock.mockResolvedValue(defaultPublicServices);
    listPublicEngineersMock.mockReset();
    listPublicEngineersMock.mockResolvedValue([]);
    listPublicRoomsMock.mockReset();
    listPublicRoomsMock.mockResolvedValue(defaultPublicRooms);
    window.localStorage.clear();
    window.sessionStorage.clear();
    globalThis.fetch = jest.fn(() =>
      Promise.resolve({
        ok: true,
        json: () => Promise.resolve({ available: true }),
      }),
    ) as unknown as typeof fetch;
  });

  it.each([
    ['datafast', 'Tarjeta · Datafast', createDatafast],
    ['paypal', 'Pagar con PayPal', createPaypal],
  ] as const)('recovers %s from tracking and dispatches on the original booking', async (method, label, executor) => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const runtime = window as Window & { __ENV__?: Record<string, string> };
    const previous = runtime.__ENV__;
    runtime.__ENV__ = { ...previous, VITE_PAYPAL_CLIENT_ID: 'test-client-id' };
    const order = bookingFixture();
    order.paymentMethods = [method];
    getOrder.mockResolvedValue(order);
    executor.mockImplementationOnce(() => Promise.reject(new Error('unavailable')));
    const root = createRoot(container);
    const qc = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } });
    try {
      await act(async () => {
        root.render(<MemoryRouter initialEntries={['/reservas/orden/456']}>
          <QueryClientProvider client={qc}><Routes>
            <Route path="/reservas/orden/:bookingId" element={<TrackingPage />} />
          </Routes></QueryClientProvider>
        </MemoryRouter>);
        await flushPromises();
      });
      const link = container.querySelector<HTMLAnchorElement>('a[href$="?pago=1"]');
      expect(link).not.toBeNull();
      await act(async () => { link!.click(); await flushPromises(); });
      const button = Array.from(container.querySelectorAll('button')).find(b => b.getAttribute('aria-label') === label);
      expect(button).toBeDefined();
      await act(async () => button!.click());
      if (method === 'datafast') {
        // Datafast first asks for the buyer's document and address (dialog portal).
        const typeInto = (label: RegExp, value: string) => {
          const labelElement = Array.from(document.body.querySelectorAll('label'))
            .find((candidate) => label.test(candidate.textContent ?? ''));
          const input = labelElement ? document.getElementById(labelElement.htmlFor) as HTMLInputElement | null : null;
          expect(input).not.toBeNull();
          const setter = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!;
          setter.call(input, value);
          input!.dispatchEvent(new Event('input', { bubbles: true }));
        };
        await act(async () => {
          typeInto(/Número de documento|ID number/, '1710034065');
          typeInto(/^Dirección|^Address/, 'Av. Amazonas N34');
          await flushPromises();
        });
        const continueButton = Array.from(document.body.querySelectorAll('button'))
          .find((candidate) => /^(Continuar|Continue)$/.test(candidate.textContent ?? ''));
        expect(continueButton).toBeDefined();
        await act(async () => { continueButton!.click(); await flushPromises(); });
        expect(executor).toHaveBeenCalledWith(order.booking.bookingId, order.lookupToken,
          { documentType: 'cedula', document: '1710034065', street: 'Av. Amazonas N34', country: 'EC' });
      } else {
        expect(executor).toHaveBeenCalledWith(order.booking.bookingId, order.lookupToken);
      }
      expect(getOrder).toHaveBeenCalledWith(order.booking.bookingId, order.lookupToken);
      expect(createPublicCheckoutMock).not.toHaveBeenCalled();
      expect(createPublicMock).not.toHaveBeenCalled();
    } finally {
      await act(async () => root.unmount());
      qc.clear();
      runtime.__ENV__ = previous;
      container.remove();
    }
  });

  it('keeps the physical studio in Quito when the general display preference is UTC', async () => {
    const runtime = window as Window & { __ENV__?: Record<string, string> };
    const previous = runtime.__ENV__;
    runtime.__ENV__ = { ...previous, VITE_DEFAULT_TIMEZONE: 'UTC' };
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      expect(container.textContent).toContain('08:00–22:00, Quito (GMT-5)');
    } finally {
      await cleanup();
      container.remove();
      runtime.__ENV__ = previous;
    }
  });

  it.each(['error', 'empty'])('retries an %s catalog without losing contact edits or creating a booking', async (failure) => {
    let finishCatalog!: (services: PublicServiceCatalogItem[]) => void;
    let failCatalog!: (error: Error) => void;
    listPublicServicesMock.mockReturnValueOnce(new Promise((resolve, reject) => {
      finishCatalog = resolve;
      failCatalog = reject;
    }));
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container, { route: '/reservar?service=dj-booth-practice' });
    try {
      await act(async () => {
        setInputValue(getInputByLabel(container, 'Nombre completo'), 'Visitante de prueba');
        setInputValue(getInputByLabel(container, 'Correo'), 'visitante@example.test');
        if (failure === 'error') failCatalog(new Error('Synthetic catalog outage'));
        else finishCatalog([]);
        await flushPromises();
        await flushPromises();
      });
      expect(getInputByLabel(container, 'Nombre completo').disabled).toBe(true);
      expect(container.textContent).toContain('No pudimos cargar el catálogo');

      listPublicServicesMock.mockReturnValueOnce(new Promise((resolve) => { finishCatalog = resolve; }));
      await act(async () => {
        clickButtonByText(container, 'Reintentar catálogo');
        await flushPromises();
      });
      const pendingRetry = container.querySelector<HTMLButtonElement>('button[aria-busy="true"]');
      expect(pendingRetry?.disabled).toBe(true);
      expect(getInputByLabel(container, 'Nombre completo').disabled).toBe(true);
      expect(createPublicMock).not.toHaveBeenCalled();
      expect(createPublicCheckoutMock).not.toHaveBeenCalled();

      await act(async () => {
        finishCatalog([]);
        await flushPromises();
        await flushPromises();
      });
      expect(getInputByLabel(container, 'Nombre completo').disabled).toBe(true);
      listPublicServicesMock.mockResolvedValueOnce(defaultPublicServices);
      await act(async () => {
        clickButtonByText(container, 'Reintentar catálogo');
        await flushPromises();
        await flushPromises();
      });
      expect(listPublicServicesMock).toHaveBeenCalledTimes(3);
      expect(getInputByLabel(container, 'Nombre completo').disabled).toBe(false);
      expect(getInputByLabel(container, 'Nombre completo').value).toBe('Visitante de prueba');
      expect(getInputByLabel(container, 'Correo').value).toBe('visitante@example.test');
      expect(container.querySelector<HTMLInputElement>('input[value="' + DJ_PRACTICE_ID + '"]')).not.toBeNull();
      expect(container.textContent).not.toContain('No pudimos cargar el catálogo');
      expect(createPublicMock).not.toHaveBeenCalled();
      expect(createPublicCheckoutMock).not.toHaveBeenCalled();
    } finally {
      await cleanup();
      container.remove();
    }
  });

  it('stacks the service reviews below the booking card in a column so phones never squeeze the card', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container, { route: '/reservar?service=dj-booth-practice' });
    await act(async () => {
      await flushPromises();
    });

    const layout = container.querySelector<HTMLElement>('[data-testid="public-booking-layout"]');
    const card = container.querySelector<HTMLElement>('[data-testid="public-booking-card"]');
    const reviews = container.querySelector<HTMLElement>('[data-testid="public-booking-reviews"]');
    expect(layout).not.toBeNull();
    expect(card?.parentElement).toBe(layout);
    expect(reviews?.parentElement).toBe(layout);
    expect(card!.compareDocumentPosition(reviews!) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
    expect(window.getComputedStyle(layout!).flexDirection).toBe('column');
    expect(window.getComputedStyle(card!).minWidth).toBe('0');
    expect(window.getComputedStyle(reviews!).width).toBe('100%');

    await cleanup();
    document.body.removeChild(container);
  });

  it('names the page with one h1, lets browsers autofill contact data and prices like the rest of the site', async () => {
    const previousLang = document.documentElement.lang;
    document.documentElement.lang = 'es';
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      const headings = container.querySelectorAll('h1');
      expect(headings).toHaveLength(1);
      expect(headings[0]?.textContent).toContain('Reserva un servicio con TDF');
      expect(document.title).toBe('Reservar una sesión · TDF Records');
      const autofill = (name: string) => container.querySelector<HTMLInputElement>(`input[name="${name}"]`);
      expect(autofill('name')?.autocomplete).toBe('name');
      expect(autofill('email')?.autocomplete).toBe('email');
      expect(autofill('email')?.inputMode).toBe('email');
      expect(autofill('tel')?.autocomplete).toBe('tel');
      expect(autofill('tel')?.inputMode).toBe('tel');
      // "100,00 US$", as tickets and courses read; never "USD 100" or "1.0h".
      expect(container.textContent).toMatch(/Estimado: \d+,\d{2}\sUS\$/);
      expect(container.textContent).not.toMatch(/USD \d|\d\.\dh\)/);
    } finally {
      document.documentElement.lang = previousLang;
      await cleanup();
      document.body.removeChild(container);
    }
  });

  it('hides the rooms field from the public form', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    expect(container.textContent).not.toContain('Salas asignadas');

    await cleanup();
    document.body.removeChild(container);
  });

  it('lets visitors pick any published service from the contact step', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    expect(container.textContent).toContain('Elige el servicio');
    const serviceSelect = container.querySelector<HTMLElement>('[role="combobox"]');
    expect(serviceSelect).not.toBeNull();
    expect(serviceSelect?.textContent).toContain('Grabación de banda');

    await act(async () => {
      serviceSelect?.dispatchEvent(new MouseEvent('mousedown', { bubbles: true, button: 0 }));
      await flushPromises();
    });
    const optionLabels = Array.from(document.body.querySelectorAll<HTMLElement>('[role="option"]')).map(
      (option) => option.textContent ?? '',
    );
    expect(optionLabels.some((label) => label.includes('Grabación de banda'))).toBe(true);
    expect(optionLabels.some((label) => label.includes('Práctica en DJ Booth'))).toBe(true);

    const djOption = Array.from(document.body.querySelectorAll<HTMLElement>('[role="option"]')).find((option) =>
      option.textContent?.includes('Práctica en DJ Booth'),
    );
    await act(async () => {
      djOption?.click();
      await flushPromises();
    });
    expect(container.textContent).toContain('Estimado para Práctica en DJ Booth');

    await cleanup();
    document.body.removeChild(container);
  });

  it('clears the old service quote while its replacement is pending and ignores a late old response', async () => {
    const quote = (totalMinor: number) => ({ currency: 'USD', totalMinor, depositMinor: totalMinor / 2,
      durationMinutes: 60, termsVersion: 'test-v1' });
    const pending: { service: string; resolve: (value: unknown) => void }[] = [];
    globalThis.fetch = jest.fn((input: unknown) => new Promise((resolve) => {
      const service = new URL(String(input), 'http://localhost').searchParams.get('serviceOfferingId') ?? '';
      pending.push({ service, resolve });
    })) as unknown as typeof fetch;
    const respond = async (request: typeof pending[number], totalMinor: number) => {
      await act(async () => {
        request.resolve({ ok: true, json: async () => ({ available: true, quote: quote(totalMinor) }) });
        await flushPromises();
      });
    };
    const selectService = async (name: string) => {
      await act(async () => {
        container.querySelector<HTMLElement>('[role="combobox"]')?.dispatchEvent(new MouseEvent('mousedown', { bubbles: true, button: 0 }));
        await flushPromises();
      });
      const option = Array.from(document.body.querySelectorAll<HTMLElement>('[role="option"]')).find((row) => row.textContent?.includes(name));
      if (!option) throw new Error('Service option not found');
      await act(async () => { option.click(); await flushPromises(); });
    };
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      const original = pending.find((request) => request.service === BAND_RECORDING_ID);
      if (!original) throw new Error('Initial availability request missing');
      await respond(original, 23000);
      expect(container.textContent).toContain(`${usd(230)} total`);
      await selectService('Práctica en DJ Booth');
      expect(container.textContent).not.toContain(`${usd(230)} total`);
      const delayedDj = pending.find((request) => request.service === DJ_PRACTICE_ID);
      if (!delayedDj) throw new Error('DJ availability request missing');
      await selectService('Grabación de banda');
      const newest = pending[pending.length - 1];
      if (!newest || newest === original) throw new Error('Replacement availability request missing');
      await respond(newest, 33000);
      expect(container.textContent).toContain(`${usd(330)} total`);
      await respond(delayedDj, 5000);
      expect(container.textContent).toContain(`${usd(330)} total`);
      expect(container.textContent).not.toContain(`${usd(50)} total`);
      expect(createPublicCheckoutMock).not.toHaveBeenCalled();
    } finally { await cleanup(); document.body.removeChild(container); }
  });

  it('preserves booking acquisition context through optional login and signup', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const route = '/reservar?service=dj-booth-practice&utm_source=campaign#horario';
    const { cleanup } = await renderPage(container, { route });

    const loginLink = Array.from(container.querySelectorAll<HTMLAnchorElement>('a')).find(
      (link) => link.textContent?.trim() === 'Iniciar sesión',
    );
    const signupLink = Array.from(container.querySelectorAll<HTMLAnchorElement>('a')).find(
      (link) => link.textContent?.trim() === 'Crear cuenta',
    );
    const expectedRedirect = encodeURIComponent(route);

    expect(loginLink?.getAttribute('href')).toBe(`/login?redirect=${expectedRedirect}`);
    expect(signupLink?.getAttribute('href')).toBe(`/login?redirect=${expectedRedirect}&signup=1`);
    expect(container.textContent).toContain('No necesitas cuenta.');
    expect(container.textContent).not.toContain('crearemos tu acceso automáticamente');

    await cleanup();
    document.body.removeChild(container);
  });

  it('keeps the chosen Quito date when repeatedly selecting quick suggestions', async () => {
    const userZone = Intl.DateTimeFormat().resolvedOptions().timeZone ?? 'UTC';
    const opening = DateTime.fromISO('2030-01-15T08:00', { zone: 'America/Guayaquil' }).setZone(userZone);
    const selectedStart = opening.toFormat("yyyy-MM-dd'T'HH:mm");
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container, { route: '/reservar?service=dj-booth-practice' });
    try {
      await act(async () => {
        setInputValue(getInputByLabel(container, 'Nombre completo'), 'Persona Sintética');
        setInputValue(getInputByLabel(container, 'Correo'), 'synthetic@example.invalid');
        clickButtonByText(container, 'Continuar');
        await flushPromises();
      });
      const date = getInputByLabel(container, 'Fecha y hora');
      await act(async () => {
        setInputValue(date, selectedStart);
        await flushPromises();
      });
      const disclosure = container.querySelector<HTMLDetailsElement>('details')!;
      expect(disclosure.open).toBe(false);
      disclosure.querySelector('summary')!.click();
      expect(disclosure.open).toBe(true);
      for (let click = 0; click < 2; click += 1) {
        await act(async () => {
          const suggestion = Array.from(container.querySelectorAll<HTMLElement>('[role="button"]'))
            .find((button) => button.textContent?.trim() === opening.toFormat('HH:mm'));
          expect(suggestion).toBeDefined();
          suggestion!.click();
          await flushPromises();
        });
        expect(date.value).toBe(selectedStart);
      }
    } finally {
      await cleanup();
      container.remove();
    }
  });

  it('computes quick schedule shortcuts using studio-timezone opening hours', () => {
    const now = DateTime.fromISO('2030-01-01T06:30:00.000Z');

    const todayShortcut = resolveFirstAvailableShortcut({
      dayOffset: 0,
      now,
      studioTimeZone: 'America/Guayaquil',
      userTimeZone: 'Europe/Madrid',
    });
    const tomorrowShortcut = resolveFirstAvailableShortcut({
      dayOffset: 1,
      now,
      studioTimeZone: 'America/Guayaquil',
      userTimeZone: 'Europe/Madrid',
    });

    expect(todayShortcut.toFormat("yyyy-MM-dd'T'HH:mm")).toBe('2030-01-01T14:00');
    expect(tomorrowShortcut.toFormat("yyyy-MM-dd'T'HH:mm")).toBe('2030-01-02T14:00');
  });

  it('submits the canonical offering ID and lets the backend assign persisted default resources', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    const { Bookings } = await import('../api/bookings');
    expect(Bookings.createPublic).toBe(createPublicMock);

    await act(async () => {
      setInputValue(getInputByLabel(container, 'Nombre completo'), 'Test User');
      setInputValue(getInputByLabel(container, 'Correo'), 'test@example.com');
      clickButtonByText(container, 'Continuar');
      await flushPromises();
    });

    await act(async () => {
      const userZone = Intl.DateTimeFormat().resolvedOptions().timeZone ?? 'UTC';
      const desiredStudio = DateTime.fromObject(
        { year: 2030, month: 1, day: 1, hour: 12, minute: 0 },
        { zone: 'America/Guayaquil' },
      );
      const desiredUser = desiredStudio.setZone(userZone);
      const dateInput = getInputByLabel(container, 'Fecha y hora');
      setInputValue(dateInput, desiredUser.toFormat("yyyy-MM-dd'T'HH:mm"));
      await flushPromises();
    });

    await act(async () => {
      const checkbox = clickCheckboxNearText(container, 'Asignar ingeniero después');
      expect(checkbox?.checked).toBe(true);
      await flushPromises();
    });


    await act(async () => {
      const submitButton = container.querySelector<HTMLButtonElement>('button[type="submit"]');
      if (!submitButton) throw new Error('Submit button not found');
      submitButton.click();
      await flushPromises();
    });

    expect(createPublicMock).toHaveBeenCalledTimes(1);
    const payload = createPublicMock.mock.calls[0]?.[0];
    const idempotencyKey = createPublicMock.mock.calls[0]?.[1];
    expect(payload).toMatchObject({
      pbServiceOfferingId: BAND_RECORDING_ID,
      pbStartsAt: '2030-01-01T17:00:00.000Z',
      pbResourceIds: null,
    });
    expect(idempotencyKey).toMatch(/^service-booking-/);
    expect(container.textContent).toContain('Reserva enviada');
    expect(container.textContent).toContain('Solicitud registrada');
    expect(container.textContent).toContain('Guarda el ID de reserva.');
    expect(container.textContent).not.toContain('Revisa tu correo para la confirmación.');
    expect(container.textContent).not.toContain('Ver mi reserva');
    expect(container.querySelector('a[href*="/estudio/calendario"]')).toBeNull();

    await cleanup();
    document.body.removeChild(container);
  });

  it('cannot turn a pending price check into an unconsented tentative booking', async () => {
    const pending: ((value: unknown) => void)[] = [];
    globalThis.fetch = jest.fn(() => new Promise((resolve) => { pending.push(resolve); })) as unknown as typeof fetch;
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      await act(async () => {
        setInputValue(getInputByLabel(container, 'Nombre completo'), 'Compradora sintética');
        setInputValue(getInputByLabel(container, 'Correo'), 'buyer@example.invalid');
        submitBookingForm(container);
        await flushPromises();
      });
      expect(container.textContent).toContain('Resumen rápido');
      expect(container.querySelector<HTMLButtonElement>('button[type="submit"]')?.disabled).toBe(true);
      await act(async () => { submitBookingForm(container); await flushPromises(); });
      expect(container.textContent).toContain('Espera a que terminemos de consultar');
      expect(createPublicMock).not.toHaveBeenCalled();
      expect(createPublicCheckoutMock).not.toHaveBeenCalled();
    } finally {
      await cleanup();
      container.remove();
    }
  });

  it('creates an idempotent deposit checkout only from an authoritative server quote', async () => {
    globalThis.fetch = jest.fn(() =>
      Promise.resolve({
        ok: true,
        json: () => Promise.resolve({
          available: true,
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
        }),
      }),
    ) as unknown as typeof fetch;

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    await act(async () => {
      setInputValue(getInputByLabel(container, 'Nombre completo'), 'Checkout Test');
      setInputValue(getInputByLabel(container, 'Correo'), 'checkout@example.com');
      clickButtonByText(container, 'Continuar');
      await flushPromises();
    });

    await act(async () => {
      const userZone = Intl.DateTimeFormat().resolvedOptions().timeZone ?? 'UTC';
      const desiredStudio = DateTime.fromObject(
        { year: 2030, month: 1, day: 1, hour: 12, minute: 0 },
        { zone: 'America/Guayaquil' },
      );
      setInputValue(
        getInputByLabel(container, 'Fecha y hora'),
        desiredStudio.setZone(userZone).toFormat("yyyy-MM-dd'T'HH:mm"),
      );
      setInputValue(getInputByLabel(container, 'Duración (min)'), '120');
      clickCheckboxNearText(container, 'Asignar ingeniero después');
      await flushPromises();
    });


    expect(container.textContent).toContain(`Total: ${usd(230)}`);
    expect(container.textContent).toContain(`Depósito: ${usd(115)}`);
    expect(container.textContent).toContain(`Saldo después del depósito: ${usd(115)}`);
    expect(container.textContent?.match(new RegExp(escapeRegExp(usd(230)), 'g'))).toHaveLength(1);
    const termsCheckbox = container.querySelector<HTMLInputElement>(
      'input[aria-label="Aceptar precio y política de reserva"]',
    );
    if (!termsCheckbox) throw new Error('Terms checkbox not found');
    await act(async () => { submitBookingForm(container); await flushPromises(); });
    expect(createPublicCheckoutMock).not.toHaveBeenCalled();
    expect(createPublicMock).not.toHaveBeenCalled();
    expect(container.textContent).toContain('Acepta la política y el precio');

    await act(async () => {
      termsCheckbox.click();
      await flushPromises();
      submitBookingForm(container);
      await flushPromises();
    });

    expect(createPublicMock).not.toHaveBeenCalled();
    expect(createPublicCheckoutMock).toHaveBeenCalledTimes(1);
    const [payload, idempotencyKey] = createPublicCheckoutMock.mock.calls[0] ?? [];
    expect(payload).toMatchObject({
      pbcServiceOfferingId: BAND_RECORDING_ID,
      pbcDurationMinutes: 120,
      pbcTermsAccepted: true,
      pbcResourceIds: null,
    });
    expect(idempotencyKey).toMatch(/^service-booking-/);
    expect(storePublicBookingLookupTokenMock).toHaveBeenCalledWith(456, 'lookup-secret');
    expect(container.textContent).toContain('Orden creada · depósito pendiente');
    expect(container.textContent).toContain('todavía no está pagado ni confirmado');
    expect(container.textContent).not.toContain('Pago confirmado');
    expect(container.textContent).toContain('Seguir esta orden');
    expect(container.querySelector('a[href="/reservas/orden/456"]')).not.toBeNull();

    await cleanup();
    document.body.removeChild(container);
  });

  it('can preselect DJ Booth from the public service query parameter', async () => {
    listPublicRoomsMock.mockResolvedValueOnce([
      ...defaultPublicRooms,
      { roomId: 'room-dj', rName: 'DJ Booth', rBookable: true },
    ]);

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container, { route: '/reservar?servicio=dj-booth' });

    await act(async () => {
      setInputValue(getInputByLabel(container, 'Nombre completo'), 'DJ Query');
      setInputValue(getInputByLabel(container, 'Correo'), 'query@example.com');
      clickButtonByText(container, 'Continuar');
      await flushPromises();
    });

    expect(container.textContent).toContain('Práctica en DJ Booth');

    await cleanup();
    document.body.removeChild(container);
  });

  it('lets the backend resolve persisted default resources when legacy room UUIDs are ambiguous', async () => {
    listPublicRoomsMock.mockResolvedValueOnce([
      { roomId: 'room-live-a', rName: 'Live Room', rBookable: true },
      { roomId: 'room-live-b', rName: 'Live Room', rBookable: true },
      { roomId: 'room-control', rName: 'Control Room', rBookable: true },
    ]);

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    await act(async () => {
      setInputValue(getInputByLabel(container, 'Nombre completo'), 'Test User');
      setInputValue(getInputByLabel(container, 'Correo'), 'test@example.com');
      clickButtonByText(container, 'Continuar');
      await flushPromises();
    });

    await act(async () => {
      const userZone = Intl.DateTimeFormat().resolvedOptions().timeZone ?? 'UTC';
      const desiredStudio = DateTime.fromObject(
        { year: 2030, month: 1, day: 1, hour: 12, minute: 0 },
        { zone: 'America/Guayaquil' },
      );
      const desiredUser = desiredStudio.setZone(userZone);
      const dateInput = getInputByLabel(container, 'Fecha y hora');
      setInputValue(dateInput, desiredUser.toFormat("yyyy-MM-dd'T'HH:mm"));
      await flushPromises();
    });

    await act(async () => {
      const checkbox = clickCheckboxNearText(container, 'Asignar ingeniero después');
      expect(checkbox?.checked).toBe(true);
      await flushPromises();
    });


    await act(async () => {
      const submitButton = container.querySelector<HTMLButtonElement>('button[type="submit"]');
      if (!submitButton) throw new Error('Submit button not found');
      submitButton.click();
      await flushPromises();
    });

    expect(createPublicMock).toHaveBeenCalledTimes(1);
    const payload = createPublicMock.mock.calls[0]?.[0];
    const idempotencyKey = createPublicMock.mock.calls[0]?.[1];
    expect(payload).toMatchObject({
      pbServiceOfferingId: BAND_RECORDING_ID,
      pbResourceIds: null,
    });
    expect(idempotencyKey).toMatch(/^service-booking-/);

    await cleanup();
    document.body.removeChild(container);
  });

  it('prevents moving to schedule step with invalid email', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    await act(async () => {
      setInputValue(getInputByLabel(container, 'Nombre completo'), 'Test User');
      setInputValue(getInputByLabel(container, 'Correo'), 'correo-invalido');
      clickButtonByText(container, 'Continuar');
      await flushPromises();
    });

    expect(container.textContent).toContain('Ingresa un correo válido para identificar tu reserva.');
    const dateLabel = Array.from(container.querySelectorAll('label')).find(
      (label) => (label.textContent ?? '').replace('*', '').trim() === 'Fecha y hora',
    );
    expect(dateLabel).toBeUndefined();
    expect(createPublicMock).not.toHaveBeenCalled();

    await cleanup();
    document.body.removeChild(container);
  });

  it('does not overwrite in-progress contact edits after services load', async () => {
    let resolveServices: ((value: PublicServiceCatalogItem[]) => void) | null = null;
    listPublicServicesMock.mockReturnValueOnce(
      new Promise<PublicServiceCatalogItem[]>((resolve) => {
        resolveServices = resolve;
      }),
    );
    window.sessionStorage.setItem(
      'tdf-public-booking-profile',
      JSON.stringify({
        fullName: 'Nombre Guardado',
        email: 'guardado@tdf.com',
        phone: '+593000000000',
        serviceType: 'Grabación de banda',
      }),
    );

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    const fullNameInput = getInputByLabel(container, 'Nombre completo');
    expect(fullNameInput.value).toBe('Nombre Guardado');
    expect(window.localStorage.getItem('tdf-public-booking-profile')).toBeNull();
    expect(window.sessionStorage.getItem('tdf-public-booking-profile')).not.toBeNull();

    await act(async () => {
      setInputValue(fullNameInput, 'Nombre Editado');
      await flushPromises();
    });
    expect(fullNameInput.value).toBe('Nombre Editado');

    await act(async () => {
      if (!resolveServices) throw new Error('Service resolver was not initialized');
      resolveServices([
        {
          scId: BAND_RECORDING_ID,
          scCode: 'band-recording',
          scName: 'Grabación de banda',
          scNameEs: 'Grabación de banda',
          scNameEn: 'Band recording',
          scCategoryId: '33333333-3333-4333-8333-333333333333',
          scKind: 'recording',
          scPricingModelId: '44444444-4444-4444-8444-444444444444',
          scPricingModel: 'hourly',
          scRateCents: 10000,
          scCurrency: 'USD',
          scCurrencyId: '55555555-5555-4555-8555-555555555555',
          scBillingUnit: 'hour',
          scTaxRateCode: 'ec-iva-standard',
          scDefaultDurationMinutes: 120,
          scRequiresEngineer: true,
          scDefaultResources: [],
          scSortOrder: 10,
          scActive: true,
        },
      ]);
      await flushPromises();
    });

    expect(getInputByLabel(container, 'Nombre completo').value).toBe('Nombre Editado');

    await cleanup();
    document.body.removeChild(container);
  });

  it('shows the summary with the schedule and sends only on the second step submit', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    await act(async () => {
      setInputValue(getInputByLabel(container, 'Nombre completo'), 'Test User');
      setInputValue(getInputByLabel(container, 'Correo'), 'test@example.com');
      submitBookingForm(container);
      await flushPromises();
    });
    expect(getInputByLabel(container, 'Fecha y hora')).toBeInstanceOf(HTMLInputElement);
    expect(createPublicMock).not.toHaveBeenCalled();
    expect(container.textContent).toContain('Selecciona ingeniero');

    const userZone = Intl.DateTimeFormat().resolvedOptions().timeZone ?? 'UTC';
    const start = DateTime.fromISO('2030-01-01T12:00', { zone: 'America/Guayaquil' }).setZone(userZone);
    await act(async () => {
      const dateInput = getInputByLabel(container, 'Fecha y hora');
      setInputValue(dateInput, start.toFormat("yyyy-MM-dd'T'HH:mm"));
      setInputValue(getInputByLabel(container, 'Duración (min)'), '90');
      clickCheckboxNearText(container, 'Asignar ingeniero después');
      await flushPromises();
    });
    expect(container.textContent).toContain('Resumen rápido');
    expect(container.textContent).toContain('Ingeniero: por asignar');
    expect(container.textContent).not.toContain('Selecciona ingeniero');
    const formatRange = (minutes: number) => start.setLocale('es').until(start.plus({ minutes })).toLocaleString(DateTime.DATETIME_MED_WITH_WEEKDAY);
    expect(container.textContent).toContain(`Horario en tu zona: ${formatRange(90)}`);
    await act(async () => {
      setInputValue(getInputByLabel(container, 'Duración (min)'), '60');
      await flushPromises();
    });
    expect(container.textContent).toContain(`Horario en tu zona: ${formatRange(60)}`);
    expect(container.textContent).not.toContain(formatRange(90));
    const lateStart = start.setZone('America/Guayaquil').set({ hour: 21 }).setZone(userZone);
    await act(async () => {
      setInputValue(getInputByLabel(container, 'Fecha y hora'), lateStart.toFormat("yyyy-MM-dd'T'HH:mm"));
      await flushPromises();
    });
    const durations = Array.from(container.querySelectorAll<HTMLButtonElement>('button[aria-pressed]'));
    expect(durations.filter((button) => button.disabled).map((button) => button.textContent)).toEqual(['90 min', '120 min']);
    expect(durations.find((button) => button.textContent === '60 min')?.getAttribute('aria-pressed')).toBe('true');
    expect(createPublicMock).not.toHaveBeenCalled();

    await act(async () => {
      submitBookingForm(container);
      await flushPromises();
    });
    expect(createPublicMock).toHaveBeenCalledTimes(1);

    await cleanup();
    document.body.removeChild(container);
  });

  it.each([
    ['es', 'Tuvimos un problema. Inténtalo de nuevo en unos minutos.', 'The booking service is unavailable.'],
    ['en', 'The booking service is unavailable.', 'Tuvimos un problema'],
  ] as const)('explains a failed booking in the page language (%s)', async (language, shown, absent) => {
    const { default: appI18n } = await import('../i18n');
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      await act(async () => {
        setInputValue(getInputByLabel(container, 'Nombre completo'), 'Test User');
        setInputValue(getInputByLabel(container, 'Correo'), 'test@example.com');
        submitBookingForm(container);
        await flushPromises();
      });
      const start = DateTime.fromISO('2030-01-01T12:00', { zone: 'America/Guayaquil' })
        .setZone(Intl.DateTimeFormat().resolvedOptions().timeZone ?? 'UTC');
      await act(async () => {
        setInputValue(getInputByLabel(container, 'Fecha y hora'), start.toFormat("yyyy-MM-dd'T'HH:mm"));
        clickCheckboxNearText(container, 'Asignar ingeniero después');
        await flushPromises();
      });
      await act(async () => { await appI18n.changeLanguage(language); });
      createPublicMock.mockRejectedValueOnce(Object.assign(new Error('The booking service is unavailable.'), { status: 503 }));
      await act(async () => {
        submitBookingForm(container);
        await flushPromises();
      });
      expect(createPublicMock).toHaveBeenCalledTimes(1);
      expect(container.textContent).toContain(shown);
      expect(container.textContent).not.toContain(absent);
    } finally {
      await cleanup();
      document.body.removeChild(container);
      await appI18n.changeLanguage('es');
    }
  });

  it('does not auto-bind an ambiguous engineer id when duplicate names exist', async () => {
    const consoleErrorSpy = jest.spyOn(console, 'error').mockImplementation(() => undefined);
    listPublicEngineersMock.mockResolvedValueOnce([
      { peId: 7, peName: 'Ana' },
      { peId: 9, peName: 'Ana' },
    ]);

    try {
      const container = document.createElement('div');
      document.body.appendChild(container);
      const { cleanup } = await renderPage(container);

      await act(async () => {
        setInputValue(getInputByLabel(container, 'Nombre completo'), 'Test User');
        setInputValue(getInputByLabel(container, 'Correo'), 'test@example.com');
        clickButtonByText(container, 'Continuar');
        await flushPromises();
      });

      await act(async () => {
        const userZone = Intl.DateTimeFormat().resolvedOptions().timeZone ?? 'UTC';
        const desiredStudio = DateTime.fromObject(
          { year: 2030, month: 1, day: 1, hour: 12, minute: 0 },
          { zone: 'America/Guayaquil' },
        );
        const desiredUser = desiredStudio.setZone(userZone);
        setInputValue(getInputByLabel(container, 'Fecha y hora'), desiredUser.toFormat("yyyy-MM-dd'T'HH:mm"));
        setInputValue(getInputByLabel(container, 'Ingeniero asignado'), 'Ana');
        await flushPromises();
      });


      await act(async () => {
        const submitButton = container.querySelector<HTMLButtonElement>('button[type="submit"]');
        if (!submitButton) throw new Error('Submit button not found');
        submitButton.click();
        await flushPromises();
      });

      expect(createPublicMock).toHaveBeenCalledTimes(1);
      expect(createPublicMock).toHaveBeenCalledWith(
        expect.objectContaining({
          pbEngineerPartyId: null,
          pbEngineerName: 'Ana',
        }),
        expect.stringMatching(/^service-booking-/),
      );
      expect(
        consoleErrorSpy.mock.calls.some(([message]) =>
          String(message).includes('Encountered two children with the same key'),
        ),
      ).toBe(false);

      await cleanup();
      document.body.removeChild(container);
    } finally {
      consoleErrorSpy.mockRestore();
    }
  });

  it('associates transfer-reference errors with the field, preserves rejected evidence and prevents edits while sending', async () => {
    const fixture = await createPublicCheckoutMock.getMockImplementation()!({
      pbcServiceOfferingId: BAND_RECORDING_ID, pbcDurationMinutes: 120, pbcTermsAccepted: true,
    }, 'synthetic-fixture-key');
    const checkout: CheckoutFixture = { ...fixture, paymentMethods: ['bank_transfer'] };
    createPublicCheckoutMock.mockResolvedValueOnce(checkout);
    selectManualMock.mockResolvedValue({ ...checkout, manualPayment: { paymentMethod: 'bank_transfer', status: 'awaiting_evidence' } });
    globalThis.fetch = jest.fn(async () => ({ ok: true, json: async () => ({ available: true, quote: checkout.quote }) })) as unknown as typeof fetch;
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      await act(async () => {
        setInputValue(getInputByLabel(container, 'Nombre completo'), 'Contacto sintético');
        setInputValue(getInputByLabel(container, 'Correo'), 'contact@example.test');
        clickButtonByText(container, 'Continuar'); await flushPromises();
      });
      await act(async () => {
        const zone = Intl.DateTimeFormat().resolvedOptions().timeZone ?? 'UTC';
        setInputValue(getInputByLabel(container, 'Fecha y hora'), DateTime.fromISO('2030-01-01T12:00', { zone: 'America/Guayaquil' }).setZone(zone).toFormat("yyyy-MM-dd'T'HH:mm"));
        setInputValue(getInputByLabel(container, 'Duración (min)'), '120');
        clickCheckboxNearText(container, 'Asignar ingeniero después'); await flushPromises();
      });
      await act(async () => {
        container.querySelector<HTMLInputElement>('input[aria-label="Aceptar precio y política de reserva"]')!.click();
        await flushPromises(); submitBookingForm(container); await flushPromises();
      });
      await act(async () => { clickButtonByText(container, 'Registrar transferencia'); await flushPromises(); });
      const input = getInputByLabel(document.body, 'Referencia o comprobante bancario');
      await act(async () => { setInputValue(input, 'aa'); });
      expect(input.getAttribute('aria-invalid')).toBe('true');
      expect(document.getElementById(input.getAttribute('aria-describedby')!)?.textContent).toContain('3 a 120');
      const submit = () => Array.from(document.body.querySelectorAll<HTMLButtonElement>('button')).find(button => button.textContent?.trim() === 'Enviar para revisión')!;
      expect(submit().disabled).toBe(true); expect(submitManualMock).not.toHaveBeenCalled();
      await act(async () => { setInputValue(input, 'R'.repeat(121)); });
      expect(input.getAttribute('aria-invalid')).toBe('true'); expect(submit().disabled).toBe(true);
      submitManualMock.mockRejectedValueOnce(new Error('Synthetic rejection'));
      await act(async () => { setInputValue(input, '  REF-SYNTHETIC-77  '); submit().click(); await flushPromises(); });
      expect(submitManualMock).toHaveBeenCalledWith(456, 'REF-SYNTHETIC-77', 'lookup-secret');
      expect(input.value).toBe('  REF-SYNTHETIC-77  ');
      expect(document.body.textContent).toContain('No pudimos enviar la referencia. No se confirmó ningún pago.');
      let finish!: (result: CheckoutFixture) => void;
      submitManualMock.mockImplementationOnce(() => new Promise(resolve => { finish = resolve; }));
      await act(async () => { submit().click(); await flushPromises(); });
      expect(input.disabled).toBe(true); expect(submit().disabled).toBe(true);
      await act(async () => { finish({ ...checkout, manualPayment: { paymentMethod: 'bank_transfer', status: 'submitted' } }); await flushPromises(); });
      expect(submitManualMock).toHaveBeenCalledTimes(2);
      expect(submitManualMock.mock.calls[1]).toEqual(submitManualMock.mock.calls[0]);
      expect(container.textContent).toContain('Permanece pendiente');
    } finally { await cleanup(); container.remove(); }
  });

});

it('skips the optional account card for a visitor who is already signed in', async () => {
  bookingSession = { username: 'ana@example.com', displayName: 'Ana', roles: ['customer'], partyId: 9 };
  const container = document.createElement('div');
  document.body.appendChild(container);
  const { cleanup } = await renderPage(container);
  try {
    expect(container.textContent).not.toContain('¿Ya tienes cuenta?');
    expect(Array.from(container.querySelectorAll('a')).some((link) => link.textContent?.trim() === 'Iniciar sesión')).toBe(false);
  } finally { bookingSession = null; await cleanup(); document.body.removeChild(container); }
});


it('summarizes complete account contact, preserves explicit edits and manages focus without creating a booking', async () => {
  createPublicMock.mockClear(); createPublicCheckoutMock.mockClear();
  bookingSession = { username: 'contact@example.test', displayName: 'Contacto sintético', roles: ['customer'], partyId: 9 };
  window.sessionStorage.clear();
  const container = document.createElement('div'); document.body.appendChild(container);
  const { cleanup } = await renderPage(container);
  try {
    const fields = container.querySelector<HTMLElement>('#booking-contact-fields')!;
    expect(fields.hidden).toBe(true);
    expect(container.querySelector('[aria-label="Datos de contacto"]')?.textContent).toContain('contact@example.test');
    await act(async () => clickButtonByText(container, 'Editar datos'));
    expect(fields.hidden).toBe(false);
    expect(document.activeElement).toBe(getInputByLabel(container, 'Nombre completo'));
    await act(async () => { setInputValue(getInputByLabel(container, 'Correo'), 'edited@example.test'); });
    expect(fields.hidden).toBe(false);
    await act(async () => clickButtonByText(container, 'Usar estos datos de contacto'));
    expect(fields.hidden).toBe(true);
    const edit = container.querySelector<HTMLButtonElement>('[aria-controls="booking-contact-fields"]')!;
    expect(edit.getAttribute('aria-expanded')).toBe('false');
    expect(document.activeElement).toBe(edit);
    expect(container.querySelector('[aria-label="Datos de contacto"]')?.textContent).toContain('edited@example.test');
    await act(async () => clickButtonByText(container, 'Continuar'));
    expect(getInputByLabel(container, 'Fecha y hora')).not.toBeNull();
    expect(createPublicMock).not.toHaveBeenCalled(); expect(createPublicCheckoutMock).not.toHaveBeenCalled();
  } finally { bookingSession = null; await cleanup(); container.remove(); }
});

it('keeps incomplete contacts and manual edits open when a signed-in account arrives later', async () => {
  createPublicMock.mockClear(); createPublicCheckoutMock.mockClear();
  bookingSession = null; window.sessionStorage.clear();
  const container = document.createElement('div'); document.body.appendChild(container);
  const { cleanup, rerender } = await renderPage(container);
  try {
    await act(async () => {
      setInputValue(getInputByLabel(container, 'Nombre completo'), 'Nombre editado');
      setInputValue(getInputByLabel(container, 'Correo'), 'invalid');
      clickButtonByText(container, 'Continuar');
    });
    expect(container.querySelector<HTMLElement>('#booking-contact-fields')?.hidden).toBe(false);
    expect(container.textContent).toContain('Ingresa un correo válido');
    bookingSession = { username: 'account@example.test', displayName: 'Nombre cuenta', roles: ['customer'], partyId: 9 };
    await rerender();
    expect(getInputByLabel(container, 'Nombre completo').value).toBe('Nombre editado');
    expect(getInputByLabel(container, 'Correo').value).toBe('invalid');
    await act(async () => setInputValue(getInputByLabel(container, 'Correo'), 'corrected@example.test'));
    expect(container.querySelector<HTMLElement>('#booking-contact-fields')?.hidden).toBe(false);
    expect(createPublicMock).not.toHaveBeenCalled(); expect(createPublicCheckoutMock).not.toHaveBeenCalled();
  } finally { bookingSession = null; await cleanup(); container.remove(); }
});
