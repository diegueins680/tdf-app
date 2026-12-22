import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';

const TOKEN = 'a'.repeat(64);
type Grant = Record<string, unknown>;
let stores: Record<string, unknown>[] = [];
let profiles: Record<string, unknown>[] = [];
let grant: Grant = { status: 'none' };
const redeem = jest.fn<(token: string) => Promise<Grant>>();
const applyForStore = jest.fn<(payload: Record<string, unknown>, key: string) => Promise<unknown>>();
const uploadProductImage = jest.fn<(...args: unknown[]) => Promise<unknown>>();
let products: Record<string, unknown>[] = [];
const empty = async () => [];
jest.unstable_mockModule('../api/merch', () => ({
  createMerchIdempotencyKey: (scope: string) => `synthetic-${scope}`,
  Merch: {
    capabilities: async () => ({ features: { sellerApplications: true } }),
    sellerStores: async () => stores,
    merchantInvitation: async () => grant,
    redeemMerchantInvitation: redeem,
    applyForStore, uploadProductImage,
    sellerProducts: async () => products, sellerOrders: empty, sellerIssues: empty, members: empty,
  },
}));
jest.unstable_mockModule('../api/directory', () => ({ Directory: { managedProfiles: async () => profiles } }));
jest.unstable_mockModule('../components/party-selector/PartySelector', () => ({ PartySelector: () => null }));
jest.unstable_mockModule('react-i18next', () => ({ useTranslation: () => ({ i18n: { resolvedLanguage: 'es' } }) }));
const { default: MerchSellerPage } = await import('./MerchSellerPage');

let client: QueryClient;
const mount = () => {
  client = new QueryClient({ defaultOptions: { queries: { retry: false }, mutations: { retry: false } } });
  render(<QueryClientProvider client={client}><MerchSellerPage /></QueryClientProvider>);
};
const redeemed = { status: 'redeemed', inviteeLabel: 'Marca sintética', pilotCommissionBps: 0, pilotDays: 90 };
const brandProfile = { id: 'profile-1', kind: 'brand', slug: 'marca-sintetica', name: 'Marca sintética', status: 'published', moderationStatus: 'allowed' };

beforeEach(() => {
  stores = []; profiles = []; products = []; grant = { status: 'none' };
  redeem.mockReset(); applyForStore.mockReset().mockResolvedValue({}); uploadProductImage.mockReset().mockResolvedValue({});
  window.localStorage.clear();
  window.history.replaceState(null, '', '/mi-tienda');
});
afterEach(() => { cleanup(); client.clear(); });

it('redeems the link once, removes the token from the address and opens the guide at the brand profile', async () => {
  window.history.replaceState(null, '', `/mi-tienda?invitacion=${TOKEN}&utm=x`);
  redeem.mockResolvedValue(redeemed);
  mount();
  await screen.findByText(/Tu invitación está activa/);
  expect(redeem).toHaveBeenCalledTimes(1);
  expect(redeem).toHaveBeenCalledWith(TOKEN);
  expect(window.location.search).toBe('?utm=x');
  expect(screen.getByText(/0% durante los primeros 90 días/)).toBeTruthy();
  expect(screen.getByRole('heading', { name: 'Arma tu tienda' })).toBeTruthy();
  const current = screen.getByRole('button', { name: /1\. Crea el perfil de tu marca/ });
  expect(current.getAttribute('aria-current')).toBe('step');
  expect(screen.getByRole('link', { name: 'Crear perfil' }).getAttribute('href')).toBe('/directorio/administrar');
});

it('explains a link that no longer works and still removes it from the address', async () => {
  window.history.replaceState(null, '', `/mi-tienda?invitacion=${TOKEN}`);
  redeem.mockRejectedValue(new Error('gone'));
  mount();
  await screen.findByText(/no es válido, venció o ya fue usado/);
  expect(window.location.search).toBe('');
  expect(screen.queryByRole('heading', { name: 'Arma tu tienda' })).toBeNull();
});

it('lets an invited brand open its store without a pilot justification', async () => {
  grant = redeemed; profiles = [brandProfile];
  mount();
  const select = await screen.findByLabelText(/El perfil de tu marca/);
  expect(screen.queryByLabelText(/participar en el piloto/)).toBeNull();
  fireEvent.mouseDown(select);
  fireEvent.click(await screen.findByRole('option', { name: /Marca sintética/ }));
  fireEvent.click(screen.getByRole('button', { name: 'Abrir mi tienda' }));
  await waitFor(() => expect(applyForStore).toHaveBeenCalledTimes(1));
  expect(applyForStore.mock.calls[0]![0]).toEqual(expect.objectContaining({ profileId: 'profile-1', slug: 'marca-sintetica', displayName: 'Marca sintética' }));
  expect(String(applyForStore.mock.calls[0]![0]['applicationNote']).length).toBeGreaterThanOrEqual(10);
});

it('keeps the ordinary reviewed application for an account without an invitation', async () => {
  profiles = [{ ...brandProfile, kind: 'band' }];
  mount();
  await screen.findByLabelText(/participar en el piloto/);
  expect(screen.queryByRole('heading', { name: 'Arma tu tienda' })).toBeNull();
  expect(redeem).not.toHaveBeenCalled();
});

it('shows the guide progress for an open store and uploads further photos after the cover', async () => {
  stores = [{ id: 'store-1', slug: 'marca', displayName: 'Marca sintética', applicationStatus: 'approved', operationalStatus: 'active', permissions: { catalog: true, settings: true, stock: false }, setup: { hasActivePolicy: true, activeShippingZones: 1, products: 1, productsWithImages: 1, productsSubmitted: 0, productsPublished: 0 } }];
  products = [{ id: 'product-1', name: 'Camiseta', status: 'draft', variants: [], images: [{ id: 'image-1', url: '/merch/media/one', altText: 'Frente', sortOrder: 0 }, { id: 'image-2', url: '/merch/media/two', altText: 'Espalda', sortOrder: 3 }] }];
  mount();
  await screen.findByText('5 de 7 pasos listos');
  expect(screen.getByRole('button', { name: /6\. Agrega tus datos de facturación y pago/ }).getAttribute('aria-current')).toBe('step');
  expect((await screen.findAllByRole('img')).map((image) => image.getAttribute('alt'))).toEqual(['Frente', 'Espalda']);
  const file = new File(['x'], 'lado.png', { type: 'image/png' });
  fireEvent.change(document.querySelector('input[type="file"]')!, { target: { files: [file] } });
  fireEvent.change(screen.getByLabelText(/Descripción de la imagen/), { target: { value: 'Lado' } });
  fireEvent.click(screen.getByRole('button', { name: 'Subir de forma segura' }));
  await waitFor(() => expect(uploadProductImage).toHaveBeenCalledWith('store-1', 'product-1', file, 'Lado', 4));
});

it('hides the guide on request and brings it back with its progress', async () => {
  grant = redeemed;
  mount();
  fireEvent.click(await screen.findByRole('button', { name: 'Ocultar guía' }));
  expect(screen.queryByRole('heading', { name: 'Arma tu tienda' })).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: /Ver la guía para armar tu tienda · 0 de 7 pasos listos/ }));
  expect(screen.getByRole('heading', { name: 'Arma tu tienda' })).toBeTruthy();
});
