/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';

type Row = Record<string, unknown>;
let profiles: Row[] = [];
const sellerAccess = { value: false };
const setProfileStatus = jest.fn<(id: string, status: string) => Promise<Row>>();
const setAgeAssurance = jest.fn<(adult: boolean) => Promise<Row>>();
const refusal = (status: number, message: string) => Object.assign(new Error(message), { status });
const taxonomies = { professions: [], instruments: [], genres: [], serviceOfferings: [], languages: [], classifiedCategories: [], compensationTypes: [], currencies: [{ id: 'usd', code: 'USD', name: 'Dólar', minorUnits: 2 }], cities: [{ id: 'quito', name: 'Quito', countryId: 'ec' }] };

jest.unstable_mockModule('../api/directory', () => ({
  Directory: {
    managedProfiles: async () => profiles,
    managedClassifieds: async () => [],
    taxonomies: async () => taxonomies,
    setProfileStatus, setAgeAssurance,
  },
}));
jest.unstable_mockModule('../hooks/useMerchSellerAccess', () => ({ useMerchSellerAccess: () => sellerAccess.value }));
jest.unstable_mockModule('../session/SessionContext', () => ({ useSession: () => ({ session: { partyId: 7 } }) }));
jest.unstable_mockModule('react-i18next', () => ({ useTranslation: () => ({ t: (key: string) => key }) }));
const nothing = { default: () => null };
jest.unstable_mockModule('../features/marketplace/MyAgreementsPanel', () => nothing);
jest.unstable_mockModule('../features/marketplace/PayoutAccountsPanel', () => nothing);
jest.unstable_mockModule('../features/marketplace/MyOffersPanel', () => nothing);
jest.unstable_mockModule('../features/marketplace/OfferCard', () => nothing);
jest.unstable_mockModule('../features/marketplace/OfferForm', () => nothing);
jest.unstable_mockModule('../features/marketplace/OffersBoard', () => nothing);
const { default: DirectoryManagePage } = await import('./DirectoryManagePage');

const brandDraft = (overrides: Row = {}): Row => ({
  id: 'profile-1', kind: 'brand', name: 'Marca sintética', slug: 'marca-sintetica', status: 'draft', moderationStatus: 'allowed',
  bio: 'Ropa a mano', experienceSummary: null, creditsSummary: null, equipmentSummary: null, portfolio: [], links: [], rates: null,
  availabilityStatus: 'ask', onsite: true, remote: false, availableToTravel: false, travelRadiusKm: null,
  professionIds: [], professionDetails: [], instrumentIds: [], instrumentDetails: [], genreIds: [], serviceOfferingIds: [], languages: [],
  serviceAreas: [{ countryId: 'ec', cityId: 'quito', primaryLocation: true }], visibility: 'public', version: 1,
  capabilities: { edit: true, publish: true }, ...overrides,
});

let client: QueryClient;
const mount = (entry = '/mis-clasificados') => {
  client = new QueryClient({ defaultOptions: { queries: { retry: false }, mutations: { retry: false } } });
  render(<QueryClientProvider client={client}><MemoryRouter initialEntries={[entry]}><DirectoryManagePage /></MemoryRouter></QueryClientProvider>);
};

beforeEach(() => {
  profiles = []; sellerAccess.value = false;
  setProfileStatus.mockReset(); setAgeAssurance.mockReset().mockResolvedValue({});
});
afterEach(() => { cleanup(); client.clear(); });

describe('publishing a profile', () => {
  it('says inside the card what is missing when the directory refuses to publish', async () => {
    profiles = [brandDraft()];
    setProfileStatus.mockRejectedValue(refusal(409, 'profile does not meet the declared publication completeness, location, or moderation preconditions'));
    mount();
    fireEvent.click(await screen.findByRole('button', { name: 'Publicar' }));
    const card = screen.getByTestId('managed-profile');
    const alert = await within(card).findByRole('alert');
    expect(alert.textContent).toContain('escribe una biografía de al menos 40 caracteres (ahora tiene 11)');
    expect(alert.textContent).not.toMatch(/completeness|preconditions|choca con otro/);
  });

  it('asks for the adult declaration in the card, then publishes with one more tap', async () => {
    profiles = [brandDraft({ bio: 'x'.repeat(60) })];
    sellerAccess.value = true;
    setProfileStatus.mockRejectedValueOnce(refusal(403, 'age assurance or approved guardian consent is required')).mockResolvedValue({});
    mount();
    fireEvent.click(await screen.findByRole('button', { name: 'Publicar' }));
    const card = screen.getByTestId('managed-profile');
    expect((await within(card).findByRole('alert')).textContent).toContain('Para publicar, confirma primero que eres mayor de edad.');
    fireEvent.click(within(card).getByRole('button', { name: 'Soy mayor de edad: publicar' }));
    await waitFor(() => expect(setProfileStatus).toHaveBeenCalledTimes(2));
    expect(setAgeAssurance).toHaveBeenCalledWith(true);
    const done = await within(card).findByRole('status');
    expect(done.textContent).toContain('Perfil publicado. Ya puedes volver a tu tienda');
    expect(within(card).getByRole('link', { name: 'Volver a mi tienda' }).getAttribute('href')).toBe('/mi-tienda');
  });

  it('shows the profile type in words and lets the buttons wrap', async () => {
    profiles = [brandDraft()];
    mount();
    const card = await screen.findByTestId('managed-profile');
    expect(card.textContent).toContain('Marca · Dirección pública: /directorio/marca-sintetica');
    expect(card.textContent).not.toContain('brand ·');
    const actions = within(card).getByRole('button', { name: 'Publicar' }).parentElement!;
    expect(window.getComputedStyle(actions).flexWrap).toBe('wrap');
  });
});

describe('the way back to the store', () => {
  it('is offered to an account that sells or was invited, and to nobody else', async () => {
    profiles = [brandDraft()];
    mount();
    await screen.findByTestId('managed-profile');
    expect(screen.queryByRole('link', { name: 'Volver a mi tienda' })).toBeNull();
    cleanup();
    sellerAccess.value = true;
    mount();
    expect((await screen.findByRole('link', { name: 'Volver a mi tienda' })).getAttribute('href')).toBe('/mi-tienda');
  });
});

describe('the profile type from the store guide', () => {
  it('opens the create form with "Marca" chosen when the link asks for it', async () => {
    mount('/mis-clasificados?tipo=brand');
    const dialog = await screen.findByRole('dialog', { name: 'Crear perfil público' });
    expect(within(dialog).getByRole('combobox', { name: 'Tipo' }).textContent).toBe('Marca');
    expect(screen.getByRole('link', { name: 'Volver a mi tienda', hidden: true })).toBeTruthy();
  });

  it('keeps "Persona" as the ordinary default and does not open the form by itself', async () => {
    mount();
    fireEvent.click(await screen.findByRole('button', { name: 'Crear perfil' }));
    const dialog = await screen.findByRole('dialog', { name: 'Crear perfil público' });
    expect(within(dialog).getByRole('combobox', { name: 'Tipo' }).textContent).toBe('Persona');
  });

  it('does not reopen the form for an account that already has a brand profile', async () => {
    profiles = [brandDraft()];
    mount('/mis-clasificados?tipo=brand');
    await screen.findByTestId('managed-profile');
    await new Promise((resolve) => setTimeout(resolve, 30));
    expect(screen.queryByRole('dialog')).toBeNull();
  });

  it('does not offer a saved person profile the types it cannot become', async () => {
    profiles = [brandDraft({ kind: 'person', name: 'Persona sintética' })];
    mount();
    fireEvent.click(await screen.findByRole('button', { name: 'Editar' }));
    const dialog = await screen.findByRole('dialog', { name: 'Editar perfil público' });
    expect(dialog.textContent).toContain('no se puede convertir en marca');
    fireEvent.mouseDown(within(dialog).getByRole('combobox', { name: 'Tipo' }));
    expect((await screen.findByRole('option', { name: 'Marca' })).getAttribute('aria-disabled')).toBe('true');
    expect(screen.getByRole('option', { name: 'Artista' }).getAttribute('aria-disabled')).toBeNull();
  });
});
