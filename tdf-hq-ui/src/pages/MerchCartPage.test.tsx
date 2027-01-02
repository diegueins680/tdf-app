import { jest } from '@jest/globals';
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter, Route, Routes } from 'react-router-dom';
import type { MerchCheckoutRequest, MerchDiscountPreview, MerchOrder } from '../api/merch';

const checkout = jest.fn<(id: string, token: string, key: string, payload: MerchCheckoutRequest) => Promise<MerchOrder>>();
const remove = jest.fn<() => Promise<unknown>>();
const preview = jest.fn<(id: string, token: string, code: string) => Promise<MerchDiscountPreview>>();
const capture = jest.fn();
const remember = jest.fn();
const forget = jest.fn();
let enabled = true, available = true, hasZone = true, rate = 500;
let session: { displayName: string; username: string } | null = null;
const capabilities = () => ({ features: { publicCatalog: true, checkout: enabled } });
const storefront = () => ({ id: 'store-a', displayName: 'Synthetic store', shippingZones: hasZone ? [{ id: 'zone-a', name: 'Synthetic delivery', rateMinor: rate }] : [] });
const cart = () => ({ id: 'cart-a', storeId: 'store-a', productSubtotalMinor: 2500, currency: 'USD', items: [{ variantId: 'variant-a', productName: 'Synthetic product', variantName: 'Size M', sku: 'SYNTHETIC', quantity: 1, subtotalMinor: 2500, available }] });
jest.unstable_mockModule('../api/merch', () => ({
  Merch: { capabilities: async () => capabilities(), storefront: async () => storefront(), cart: async () => cart(), checkout, deleteCartItem: remove, previewDiscount: preview },
  createMerchIdempotencyKey: () => 'synthetic-checkout-key',
  readStoredMerchCart: () => ({ id: 'cart-a', token: 'synthetic-private-token' }), storeMerchOrder: remember, forgetStoredMerchCart: forget,
}));
let locations: { countries: unknown[]; regions: unknown[] } | null = null;
jest.unstable_mockModule('../api/taxonomy', () => ({ Taxonomy: { filterOptions: async () => { if (!locations) throw new Error('synthetic outage'); return locations; } } }));
jest.unstable_mockModule('../api/merchReputation', () => ({ MerchReputation: { store: async () => null } }));
jest.unstable_mockModule('../components/merch/MerchReputationSummary', () => ({ MerchReputationSummary: () => null }));
jest.unstable_mockModule('../analytics/posthog', () => ({ getAnalyticsClient: () => ({ capture }) }));
jest.unstable_mockModule('../session/SessionContext', () => ({ useSession: () => ({ session }), getStoredSessionToken: () => null, getActiveSession: () => null }));
jest.unstable_mockModule('react-i18next', () => ({ useTranslation: () => ({ i18n: { resolvedLanguage: 'es' } }) }));
const { default: Cart } = await import('./MerchCartPage');
let client: QueryClient;
const field = (name: string) => screen.getByRole<HTMLInputElement>('textbox', { name, exact: true });
const edit = (name: string, value: string) => fireEvent.change(field(name), { target: { value } });
const submit = () => fireEvent.submit(screen.getByRole('form', { name: 'Datos de entrega' }));
const button = () => screen.getByRole<HTMLButtonElement>('button', { name: 'Revisar y continuar al pago' });
const fillValid = () => { edit('Nombre completo', '  Ada Sintética  '); edit('Email', 'ada@example.test'); edit('Ciudad', 'Quito'); edit('Dirección', 'Dirección sintética 123'); };
async function mount() {
  client = new QueryClient({ defaultOptions: { queries: { retry: false }, mutations: { retry: false } } });
  const tree = () => <QueryClientProvider client={client}><MemoryRouter initialEntries={['/tienda/synthetic/carrito']}><Routes><Route path="/tienda/:storeSlug/carrito" element={<Cart />} /><Route path="/tienda/orden/:orderId" element={<div>Orden sintética creada</div>} /></Routes></MemoryRouter></QueryClientProvider>;
  const view = render(tree()); await screen.findByRole('form', { name: 'Datos de entrega' });
  await waitFor(() => expect(button().disabled).toBe(!enabled || !available || !hasZone));
  return () => view.rerender(tree());
}
beforeEach(() => { enabled = true; available = true; hasZone = true; rate = 500; session = null; locations = null; checkout.mockReset(); preview.mockReset(); remove.mockReset(); capture.mockReset(); remember.mockReset(); forget.mockReset(); window.sessionStorage.clear(); });
afterEach(() => { cleanup(); client.clear(); });

it('shows errors after blur/submit, moves focus only on submit and never sends invalid contact', async () => {
  await mount(); expect(field('Nombre completo').getAttribute('aria-invalid')).toBe('false');
  act(() => field('Email').focus()); fireEvent.blur(field('Nombre completo'));
  expect(field('Nombre completo').getAttribute('aria-invalid')).toBe('true'); expect(document.activeElement).toBe(field('Email'));
  submit(); expect(document.activeElement).toBe(field('Nombre completo')); expect(checkout).not.toHaveBeenCalled(); expect(capture).not.toHaveBeenCalled();
  edit('Nombre completo', 'Ada'); edit('Email', 'invalid'); submit(); expect(document.activeElement).toBe(field('Email'));
  expect(field('Email').getAttribute('aria-invalid')).toBe('true');
  const helper = field('Email').getAttribute('aria-describedby'); expect(document.getElementById(helper!)?.textContent).toContain('Ingresa un correo válido.');
  expect(field('Email').value).toBe('invalid'); expect(checkout).not.toHaveBeenCalled();
});

it.each([
  ['Nombre completo', 'a'.repeat(201)], ['Email', 'a'.repeat(310) + '@example.test'],
  ['Ciudad', 'c'.repeat(121)], ['Dirección', 'd'.repeat(301)],
  ['Teléfono (opcional)', '1'.repeat(501)], ['Provincia', 'p'.repeat(501)],
  ['Referencia (opcional)', 'r'.repeat(501)], ['Nota de entrega (opcional)', 'una línea\notra línea'],
  ['Nombre completo', 'A\u0085B'], ['Nota de entrega (opcional)', 'n'.repeat(501)],
])('retains invalid %s input and blocks programmatic checkout', async (name, value) => {
  await mount(); fillValid(); edit(name, value); submit();
  expect(field(name).value).toBe(value); expect(field(name).getAttribute('aria-invalid')).toBe('true');
  expect(document.activeElement).toBe(field(name)); expect(checkout).not.toHaveBeenCalled(); expect(capture).not.toHaveBeenCalled();
});

it('prefills editable account contact without restoring a deliberately cleared value', async () => {
  session = { displayName: 'Cuenta sintética', username: 'account@example.test' };
  const rerender = await mount(); expect(field('Nombre completo').value).toBe('Cuenta sintética'); expect(field('Email').value).toBe('account@example.test');
  edit('Email', ''); session = { ...session, username: 'changed@example.test' }; rerender();
  expect(field('Email').value).toBe(''); submit(); expect(document.activeElement).toBe(field('Email')); expect(checkout).not.toHaveBeenCalled();
});

it.each(['capability', 'stock', 'zone'])('blocks a direct submit when %s makes checkout unavailable', async condition => {
  enabled = condition !== 'capability'; available = condition !== 'stock'; hasZone = condition !== 'zone';
  await mount(); fillValid(); expect(button().disabled).toBe(true); submit(); expect(checkout).not.toHaveBeenCalled(); expect(capture).not.toHaveBeenCalled();
});

it('blocks checkout during a pending cart removal even through direct submission', async () => {
  remove.mockImplementationOnce(() => new Promise(() => {})); await mount(); fillValid();
  fireEvent.click(screen.getByRole('button', { name: 'Quitar Synthetic product' }));
  await waitFor(() => expect(button().disabled).toBe(true)); submit(); expect(checkout).not.toHaveBeenCalled();
});

it('keeps drafts, locks pending inputs and retries the same payload/key after rejection', async () => {
  let reject!: (reason: Error) => void;
  checkout.mockImplementationOnce(() => new Promise((_resolve, fail) => { reject = fail; }));
  await mount(); fillValid(); edit('Teléfono (opcional)', ' 0991234567 '); edit('Provincia', ' Pichincha '); edit('Nota de entrega (opcional)', ' Nota sintética ');
  fireEvent.click(button()); await waitFor(() => expect(field('Nombre completo').disabled).toBe(true));
  expect(screen.getByRole<HTMLInputElement>('checkbox').disabled).toBe(true);
  expect(screen.getAllByRole('combobox').map(combo => combo.getAttribute('aria-disabled'))).toEqual(['true', 'true']);
  expect(screen.getByRole<HTMLButtonElement>('button', { name: 'Quitar Synthetic product' }).disabled).toBe(true);
  submit(); expect(checkout).toHaveBeenCalledTimes(1);
  await act(async () => reject(new Error('Rechazo sintético')));
  await screen.findByText('Rechazo sintético'); expect(field('Nombre completo').value).toBe('  Ada Sintética  ');
  checkout.mockResolvedValueOnce({ id: 'synthetic-order', paymentStatus: 'pending' } as MerchOrder);
  fireEvent.click(button()); await screen.findByText('Orden sintética creada'); expect(checkout).toHaveBeenCalledTimes(2);
  expect(checkout.mock.calls[1]).toEqual(checkout.mock.calls[0]);
  expect(checkout.mock.calls[0]).toEqual(['cart-a', 'synthetic-private-token', 'synthetic-checkout-key', {
    recipient: { name: 'Ada Sintética', email: 'ada@example.test', phone: '0991234567', countryCode: 'EC', subdivision: 'Pichincha', city: 'Quito', addressLine1: 'Dirección sintética 123', addressLine2: null, postalCode: null, deliveryNote: 'Nota sintética' },
    shippingZoneId: 'zone-a', createAccount: false, locale: 'es',
  }]);
  expect(remember).toHaveBeenCalledWith(expect.objectContaining({ id: 'synthetic-order', paymentStatus: 'pending' }), 'synthetic-private-token');
  // The cart became this order, so the next purchase starts a new cart.
  expect(forget).toHaveBeenCalledWith('synthetic');
  expect(screen.queryByText('Total calculado por el servidor')).toBeNull();
});

it('allows the API text boundaries including Unicode characters without truncation', async () => {
  await mount(); fillValid(); edit('Nombre completo', '🎵'.repeat(200)); edit('Ciudad', 'c'.repeat(120)); edit('Dirección', 'd'.repeat(300)); edit('Nota de entrega (opcional)', 'n'.repeat(500));
  checkout.mockRejectedValueOnce(new Error('Rechazo sintético')); submit(); await waitFor(() => expect(checkout).toHaveBeenCalledTimes(1));
  expect(checkout.mock.calls[0]?.[3].recipient.name).toBe('🎵'.repeat(200));
});

it('blocks checkout during background reads until availability is refreshed', async () => {
  await mount(); fillValid();
  await act(async () => client.cancelQueries({ queryKey: ['merch-cart', 'cart-a'] }));
  client.setQueryDefaults(['merch-cart', 'cart-a'], { queryFn: () => new Promise(() => {}) });
  await act(async () => { void client.fetchQuery({ queryKey: ['merch-cart', 'cart-a'], queryFn: () => new Promise(() => {}) }).catch(() => {}); });
  await screen.findByText('Actualizando tu carrito…'); expect(button().disabled).toBe(true); submit(); expect(checkout).not.toHaveBeenCalled();
});

const applyCode = (code: string) => { edit('Código de descuento (opcional)', code); fireEvent.click(screen.getByRole('button', { name: 'Aplicar' })); };

it('waits for the discount preview before checkout and then sends the applied code', async () => {
  let resolve!: (value: MerchDiscountPreview) => void;
  preview.mockImplementationOnce(() => new Promise(done => { resolve = done; }));
  await mount(); fillValid(); applyCode('amigos10');
  await waitFor(() => expect(button().disabled).toBe(true)); submit(); expect(checkout).not.toHaveBeenCalled();
  await act(async () => resolve({ code: 'AMIGOS10', productSubtotalMinor: 2500, discountMinor: 250, discountedSubtotalMinor: 2250 }));
  await screen.findByText(/Código AMIGOS10 aplicado/); expect(button().disabled).toBe(false);
  checkout.mockResolvedValueOnce({ id: 'synthetic-order', paymentStatus: 'pending' } as MerchOrder);
  submit(); await waitFor(() => expect(checkout).toHaveBeenCalledTimes(1));
  expect(preview).toHaveBeenCalledWith('cart-a', 'synthetic-private-token', 'AMIGOS10');
  expect(checkout.mock.calls[0]?.[3].discountCode).toBe('AMIGOS10');
});

it.each([[0, true], [500, false]])('with delivery at %i, a code that covers every product blocks checkout: %s', async (deliveryRate, blocked) => {
  rate = deliveryRate;
  preview.mockResolvedValueOnce({ code: 'REGALO', productSubtotalMinor: 2500, discountMinor: 2500, discountedSubtotalMinor: 0 });
  await mount(); fillValid(); applyCode('regalo');
  if (blocked) {
    await screen.findByText(/El código REGALO cubre toda esta compra con la entrega elegida/);
    expect(screen.queryByText(/Código REGALO aplicado/)).toBeNull();
  } else await screen.findByText(/Código REGALO aplicado/);
  expect(button().disabled).toBe(blocked); submit();
  if (blocked) expect(checkout).not.toHaveBeenCalled(); else await waitFor(() => expect(checkout).toHaveBeenCalledTimes(1));
});

it('offers the delivery country and fills the province list from it, sending the chosen province by name', async () => {
  locations = {
    countries: [{ id: 'country-ec', code: 'EC', nameEs: 'Ecuador', nameEn: 'Ecuador' }, { id: 'country-co', code: 'CO', nameEs: 'Colombia', nameEn: 'Colombia' }],
    regions: [
      { id: 'region-p', countryId: 'country-ec', code: 'EC-P', nameEs: 'Pichincha', nameEn: 'Pichincha' },
      { id: 'region-a', countryId: 'country-ec', code: 'EC-A', nameEs: 'Azuay', nameEn: 'Azuay' },
      { id: 'region-ant', countryId: 'country-co', code: 'CO-ANT', nameEs: 'Antioquia', nameEn: 'Antioquia' },
    ],
  };
  checkout.mockResolvedValue({ id: 'order-a', paymentStatus: 'awaiting_payment' } as unknown as MerchOrder);
  await mount(); fillValid();
  const province = await screen.findByRole('combobox', { name: 'Provincia' });
  expect(screen.getByRole('combobox', { name: /País/ }).textContent).toBe('Ecuador');
  expect(screen.queryByRole('textbox', { name: 'Provincia' })).toBeNull();
  fireEvent.mouseDown(province);
  const offered = screen.getAllByRole('option').map(option => option.textContent);
  expect(offered).toEqual(['Sin seleccionar', 'Azuay', 'Pichincha']);
  fireEvent.click(screen.getByRole('option', { name: 'Pichincha' }));
  submit();
  await waitFor(() => expect(checkout).toHaveBeenCalledTimes(1));
  expect(checkout.mock.calls[0]![3].recipient).toMatchObject({ countryCode: 'EC', subdivision: 'Pichincha', city: 'Quito' });
});

it('keeps the province as free text when the location list cannot be loaded', async () => {
  await mount();
  expect(screen.getByRole('combobox', { name: /País/ }).textContent).toBe('Ecuador');
  expect(field('Provincia')).toBeTruthy();
});
