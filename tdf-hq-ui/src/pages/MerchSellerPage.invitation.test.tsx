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
const updateProductStatus = jest.fn<(...args: unknown[]) => Promise<unknown>>();
let members: Record<string, unknown>[] = [];
const refusal = (status: number, message: string) => Object.assign(new Error(message), { status });
let products: Record<string, unknown>[] = [];
const empty = async () => [];
jest.unstable_mockModule('../api/merch', () => ({
  createMerchIdempotencyKey: (scope: string) => `synthetic-${scope}`,
  Merch: {
    capabilities: async () => ({ features: { sellerApplications: true } }),
    sellerStores: async () => stores,
    merchantInvitation: async () => grant,
    redeemMerchantInvitation: redeem,
    applyForStore, uploadProductImage, updateProductStatus,
    sellerProducts: async () => products, sellerOrders: empty, sellerIssues: empty, members: async () => members,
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
  stores = []; profiles = []; products = []; members = []; grant = { status: 'none' };
  updateProductStatus.mockReset();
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
  // The link carries the profile type, so the form opens on "Marca" and not on "Persona".
  expect(screen.getByRole('link', { name: 'Crear perfil' }).getAttribute('href')).toBe('/mis-clasificados?tipo=brand');
  expect(screen.getByText(/crea tu perfil con el tipo «Marca» y publícalo/)).toBeTruthy();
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

const openStore = { id: 'store-1', slug: 'marca', displayName: 'Marca sintética', applicationStatus: 'approved', operationalStatus: 'active', permissions: { catalog: true, settings: true, stock: false }, setup: { hasActivePolicy: true, activeShippingZones: 1, products: 1, productsWithImages: 0, productsSubmitted: 0, productsPublished: 0 } };
const draftWithoutPhoto = { id: 'product-1', name: 'Camiseta', status: 'draft', variants: [{ id: 'v1', active: true }], images: [] };

it('says what is missing when a product without a photo is sent to review', async () => {
  stores = [openStore]; products = [draftWithoutPhoto];
  updateProductStatus.mockRejectedValue(refusal(409, 'Product needs an active variant, a validated image, and an active store policy before review'));
  mount();
  fireEvent.click(await screen.findByRole('button', { name: 'Enviar a revisión' }));
  const alert = await screen.findByText('Todavía no se puede enviar a revisión. Primero: sube al menos una foto del producto.');
  expect(alert).toBeTruthy();
  expect(updateProductStatus).toHaveBeenCalledWith('store-1', 'product-1', 'pending_review');
  expect(screen.queryByText(/validated image/)).toBeNull();
});

it('explains why the upload button is off and refuses a photo over 10 MB before sending it', async () => {
  stores = [openStore]; products = [draftWithoutPhoto];
  mount();
  const description = await screen.findByLabelText(/Descripción de la imagen/);
  expect((description as HTMLInputElement).required).toBe(true);
  expect(screen.getByText(/Obligatoria: cuenta qué se ve en la foto/)).toBeTruthy();
  expect(screen.getByText('JPEG o PNG, de hasta 10 MB cada una.')).toBeTruthy();
  const upload = screen.getByRole('button', { name: 'Subir de forma segura' });
  const small = new File(['x'], 'frente.png', { type: 'image/png' });
  fireEvent.change(document.querySelector('input[type="file"]')!, { target: { files: [small] } });
  expect(screen.getByText(/Escribe la descripción de la imagen para activar/)).toBeTruthy();
  expect(upload.disabled).toBe(true);
  const heavy = new File(['x'], 'pesada.jpg', { type: 'image/jpeg' });
  Object.defineProperty(heavy, 'size', { value: 12 * 1024 * 1024 });
  fireEvent.change(document.querySelector('input[type="file"]')!, { target: { files: [heavy] } });
  fireEvent.change(description, { target: { value: 'Frente' } });
  expect(screen.getByText(/Esta foto pesa más de 10 MB/)).toBeTruthy();
  expect(upload.disabled).toBe(true);
  expect(uploadProductImage).not.toHaveBeenCalled();
});

it('names the 10 MB limit when the server refuses a photo', async () => {
  stores = [openStore]; products = [draftWithoutPhoto];
  uploadProductImage.mockRejectedValue(refusal(400, 'Image dimensions are too large'));
  mount();
  fireEvent.change(await screen.findByLabelText(/Descripción de la imagen/), { target: { value: 'Frente' } });
  fireEvent.change(document.querySelector('input[type="file"]')!, { target: { files: [new File(['x'], 'frente.png', { type: 'image/png' })] } });
  fireEvent.click(screen.getByRole('button', { name: 'Subir de forma segura' }));
  expect(await screen.findByText('No pudimos subir la foto. Debe ser JPEG o PNG y pesar como máximo 10 MB.')).toBeTruthy();
});

it('answers a refused store request in Spanish, pointing at the profile type', async () => {
  grant = redeemed; profiles = [{ ...brandProfile, kind: 'band' }];
  applyForStore.mockRejectedValue(refusal(409, 'The profile or store slug is already in use, or the profile is not eligible'));
  mount();
  fireEvent.mouseDown(await screen.findByLabelText(/El perfil de tu marca/));
  fireEvent.click(await screen.findByRole('option', { name: /Marca sintética/ }));
  fireEvent.click(screen.getByRole('button', { name: 'Abrir mi tienda' }));
  expect(await screen.findByText(/revisa que el perfil sea de tipo «Marca» y esté publicado/)).toBeTruthy();
  expect(screen.queryByText(/not eligible/)).toBeNull();
});

it('shows the team with words instead of stored codes', async () => {
  stores = [openStore];
  members = [{ id: 'm1', partyId: 7, displayName: 'Marca sintética', username: 'marca', role: 'owner', status: 'accepted', permissions: {} }];
  mount();
  fireEvent.click(await screen.findByRole('tab', { name: 'Equipo' }));
  expect(await screen.findByText('@marca · Dueña o dueño de la tienda · Activo')).toBeTruthy();
  expect(screen.getByLabelText('Productos y fotos')).toBeTruthy();
  expect(screen.getByLabelText('Ver ventas y pagos')).toBeTruthy();
  expect(screen.queryByLabelText('catalog')).toBeNull();
  expect(screen.queryByText(/owner|accepted/)).toBeNull();
});
