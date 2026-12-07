import { fireEvent, within } from '@testing-library/react';
import { MemoryRouter, Route, Routes, useParams } from 'react-router-dom';
import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import type { ArtistProfileDTO, ArtistPromoDayReportDTO, ArtistPromoSlotDTO, PartyDTO } from '../api/types';

const listArtistProfilesMock = jest.fn<() => Promise<ArtistProfileDTO[]>>();
const upsertArtistProfileMock = jest.fn<(payload: unknown) => Promise<ArtistProfileDTO | null>>();
const listArtistPromoSlotsMock = jest.fn<(artistId: number, day: string) => Promise<ArtistPromoSlotDTO[]>>();
const createArtistPromoSlotMock = jest.fn<(artistId: number, payload: unknown) => Promise<ArtistPromoSlotDTO | null>>();
const updateArtistPromoSlotMock = jest.fn<(artistId: number, promotionId: number, payload: unknown) => Promise<ArtistPromoSlotDTO | null>>();
const deleteArtistPromoSlotMock = jest.fn<(artistId: number, promotionId: number) => Promise<void>>();
const getArtistPromoDayReportMock = jest.fn<(artistId: number, day: string) => Promise<ArtistPromoDayReportDTO>>();
const getArtistPromoPdfBlobMock = jest.fn<(artistId: number, day: string) => Promise<Blob>>();
const createArtistConnectOnboardingLinkMock = jest.fn<(artistId: number, payload: unknown) => Promise<{
  colAccountId: string;
  colOnboardingUrl: string;
  colAccountCreated: boolean;
}>>();
const getPartyMock = jest.fn<(partyId: number) => Promise<PartyDTO>>();
const updatePartyMock = jest.fn<(partyId: number, payload: unknown) => Promise<PartyDTO>>();
const listCatalogItemsMock = jest.fn<() => Promise<{
  items: Record<string, unknown>[];
  page: number;
  pageSize: number;
  total: number;
  revision: number;
  locale: string;
  catalog: Record<string, unknown>;
}>>();

jest.unstable_mockModule('../api/admin', () => ({
  Admin: {
    listArtistProfiles: () => listArtistProfilesMock(),
    upsertArtistProfile: async (payload: unknown, options?: { beforeWrite?: () => Promise<unknown> }) => {
      await options?.beforeWrite?.();
      return upsertArtistProfileMock(payload);
    },
    listArtistPromoSlots: (artistId: number, day: string) => listArtistPromoSlotsMock(artistId, day),
    createArtistPromoSlot: (artistId: number, payload: unknown) => createArtistPromoSlotMock(artistId, payload),
    updateArtistPromoSlot: (artistId: number, promotionId: number, payload: unknown) =>
      updateArtistPromoSlotMock(artistId, promotionId, payload),
    deleteArtistPromoSlot: (artistId: number, promotionId: number) => deleteArtistPromoSlotMock(artistId, promotionId),
    getArtistPromoDayReport: (artistId: number, day: string) => getArtistPromoDayReportMock(artistId, day),
    getArtistPromoPdfBlob: (artistId: number, day: string) => getArtistPromoPdfBlobMock(artistId, day),
    createArtistConnectOnboardingLink: (artistId: number, payload: unknown) =>
      createArtistConnectOnboardingLinkMock(artistId, payload),
  },
}));

jest.unstable_mockModule('../api/parties', () => ({
  Parties: {
    getOne: (partyId: number) => getPartyMock(partyId),
    update: (partyId: number, payload: unknown) => updatePartyMock(partyId, payload),
  },
}));

jest.unstable_mockModule('../api/catalogs', () => ({
  Catalogs: {
    listItems: () => listCatalogItemsMock(),
  },
}));

jest.unstable_mockModule('../components/GoogleDriveUploadWidget', () => ({
  default: () => null,
}));

jest.unstable_mockModule('../contexts/LocalePreferencesContext', () => ({
  useLocalePreferences: () => ({ locale: 'de-DE', timezone: 'Europe/Berlin' }),
}));

const { default: LabelArtistsPage } = await import('./LabelArtistsPage');

const flushPromises = () => new Promise<void>((resolve) => setTimeout(resolve, 0));

const waitForExpectation = async (assertion: () => void, attempts = 12) => {
  let lastError: unknown;
  for (let index = 0; index < attempts; index += 1) {
    try {
      assertion();
      return;
    } catch (error) {
      lastError = error;
      await act(async () => {
        await flushPromises();
      });
    }
  }
  throw lastError;
};

function ProfileRoute() {
  const { slugOrId } = useParams();
  return <h1>{slugOrId}</h1>;
}

const renderPage = async (container: HTMLElement) => {
  const qc = new QueryClient({
    defaultOptions: { queries: { retry: false, gcTime: 0 } },
  });
  let root: Root | null = createRoot(container);

  await act(async () => {
    root?.render(
      <QueryClientProvider client={qc}>
        <MemoryRouter initialEntries={['/label/artistas']}>
          <Routes>
            <Route path="/label/artistas" element={<LabelArtistsPage />} />
            <Route path="/a/:slugOrId" element={<ProfileRoute />} />
          </Routes>
        </MemoryRouter>
      </QueryClientProvider>,
    );
    await flushPromises();
    await flushPromises();
  });

  return {
    cleanup: async () => {
      if (!root) return;
      await act(async () => {
        root?.unmount();
        await flushPromises();
      });
      root = null;
      qc.clear();
      document.body.removeChild(container);
    },
  };
};

const buildArtist = (overrides: Partial<ArtistProfileDTO> = {}): ArtistProfileDTO => ({
  apArtistId: 101,
  apDisplayName: 'La Ruta',
  apSlug: 'la-ruta',
  apBio: null,
  apCity: 'Quito',
  apHeroImageUrl: null,
  apSpotifyArtistId: null,
  apSpotifyUrl: null,
  apYoutubeChannelId: null,
  apYoutubeUrl: null,
  apWebsiteUrl: null,
  apFeaturedVideoUrl: null,
  apGenres: 'Indie',
  apGenreIds: ['10000000-0000-4000-8000-000000000004'],
  apHighlights: null,
  apFollowerCount: 12,
  apHasUserAccount: true,
  ...overrides,
});

const buildParty = (overrides: Partial<PartyDTO> = {}): PartyDTO => ({
  partyId: 101,
  displayName: 'La Ruta',
  isOrg: false,
  legalName: null,
  roles: ['Artist'],
  taxId: null,
  primaryEmail: 'laruta@example.com',
  primaryPhone: null,
  whatsapp: null,
  instagram: null,
  emergencyContact: null,
  notes: 'Pendiente bio',
  hasUserAccount: true,
  ...overrides,
});

const buildPromoSlot = (overrides: Partial<ArtistPromoSlotDTO> = {}): ArtistPromoSlotDTO => ({
  apsPromotionId: 301,
  apsArtistId: 101,
  apsDay: '2026-04-23',
  apsStartTime: '09:00',
  apsMedium: 'Radio Quito',
  apsProgram: 'La mañana en vivo',
  apsInterviewerHost: 'Ana Rivera',
  apsBandMembers: 'La Ruta completo',
  apsStatus: 'confirmado',
  apsNotes: 'Llegar 15 minutos antes',
  apsCreatedAt: '2026-04-23T12:00:00Z',
  apsUpdatedAt: '2026-04-23T12:00:00Z',
  ...overrides,
});

const buildPromoReport = (overrides: Partial<ArtistPromoDayReportDTO> = {}): ArtistPromoDayReportDTO => ({
  apdArtistId: 101,
  apdArtistName: 'La Ruta',
  apdDay: '2026-04-23',
  apdTimezone: 'Hora de Ecuador (America/Guayaquil)',
  apdDayHeader: 'Jueves 23 de abril de 2026',
  apdEntries: [buildPromoSlot()],
  ...overrides,
});

const buttonText = (element: Element) => (element.textContent ?? '').replace(/\s+/g, ' ').trim();

const getButtonsByText = (root: ParentNode, labelText: string) =>
  Array.from(root.querySelectorAll<HTMLElement>('button')).filter(
    (button) => buttonText(button) === labelText,
  );

const hasTableHeader = (root: ParentNode, labelText: string) =>
  Array.from(root.querySelectorAll('th')).some((cell) => buttonText(cell) === labelText);

const changeTextArea = async (element: HTMLTextAreaElement, value: string) => {
  const valueSetter = Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value')?.set;
  if (!valueSetter) throw new Error('Textarea value setter not found');
  await act(async () => {
    valueSetter.call(element, value);
    element.dispatchEvent(new Event('input', { bubbles: true }));
    await flushPromises();
  });
};

describe('LabelArtistsPage', () => {
  beforeAll(() => {
    (globalThis as unknown as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT = true;
    if (!window.matchMedia) {
      Object.defineProperty(window, 'matchMedia', {
        writable: true,
        value: () => ({
          matches: false,
          media: '',
          onchange: null,
          addListener: () => undefined,
          removeListener: () => undefined,
          addEventListener: () => undefined,
          removeEventListener: () => undefined,
          dispatchEvent: () => false,
        }),
      });
    }
  });

  beforeEach(() => {
    listArtistProfilesMock.mockReset();
    upsertArtistProfileMock.mockReset();
    listArtistPromoSlotsMock.mockReset();
    createArtistPromoSlotMock.mockReset();
    updateArtistPromoSlotMock.mockReset();
    deleteArtistPromoSlotMock.mockReset();
    getArtistPromoDayReportMock.mockReset();
    getArtistPromoPdfBlobMock.mockReset();
    getPartyMock.mockReset();
    createArtistConnectOnboardingLinkMock.mockReset();
    updatePartyMock.mockReset();
    listCatalogItemsMock.mockReset();
    listArtistProfilesMock.mockResolvedValue([]);
    getPartyMock.mockResolvedValue(buildParty());
    upsertArtistProfileMock.mockResolvedValue(null);
    listArtistPromoSlotsMock.mockResolvedValue([]);
    createArtistPromoSlotMock.mockResolvedValue(null);
    updateArtistPromoSlotMock.mockResolvedValue(null);
    deleteArtistPromoSlotMock.mockResolvedValue(undefined);
    getArtistPromoDayReportMock.mockResolvedValue(buildPromoReport({ apdEntries: [] }));
    getArtistPromoPdfBlobMock.mockResolvedValue(new Blob(['pdf']));
    updatePartyMock.mockResolvedValue(buildParty());
    listCatalogItemsMock.mockResolvedValue({
      catalog: {},
      items: [{
        id: '10000000-0000-4000-8000-000000000004',
        catalogId: '20000000-0000-4000-8000-000000000001',
        catalogCode: 'genres',
        kind: 'genre',
        code: 'indie',
        name: 'Indie',
        nameEs: 'Indie',
        nameEn: 'Indie',
        searchAliases: [],
        sortOrder: 0,
        active: true,
        workflowState: 'published',
        usageCount: 0,
        version: 1,
      }],
      page: 1,
      pageSize: 500,
      total: 1,
      revision: 1,
      locale: 'de-DE',
    });
  });

  it('keeps the first artist setup free of list-only search, refresh, notes, and table chrome', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      await waitForExpectation(() => {
        expect(container.textContent).toContain('Label / Artistas');
        expect(getButtonsByText(container, 'Nuevo perfil')).toHaveLength(1);
        expect(container.textContent).toContain(
          'Todavía no hay perfiles de artista. Usa Nuevo perfil para enlazar el primer contacto del CRM; la búsqueda, notas rápidas, refresco y tabla aparecerán cuando exista al menos un perfil.',
        );
        expect(container.querySelector('input[aria-label="Buscar artistas"]')).toBeNull();
        expect(container.querySelector('button[aria-label="Refrescar artistas"]')).toBeNull();
        expect(container.textContent).not.toContain('Notas rápidas por artista');
        expect(container.textContent).not.toContain('Promoción diaria y reporte PDF');
        expect(hasTableHeader(container, 'Artista')).toBe(false);
        expect(hasTableHeader(container, 'Acciones')).toBe(false);
      });
    } finally {
      await cleanup();
    }
  });

  it('restores search, refresh, quick notes, and the comparison table once an artist exists', async () => {
    listArtistProfilesMock.mockResolvedValue([buildArtist()]);
    listArtistPromoSlotsMock.mockResolvedValue([buildPromoSlot()]);
    getArtistPromoDayReportMock.mockResolvedValue(buildPromoReport());

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      await waitForExpectation(() => {
        expect(container.textContent).toContain('La Ruta');
        expect(container.querySelector('input[aria-label="Buscar artistas"]')).not.toBeNull();
        expect(container.querySelector('button[aria-label="Refrescar artistas"]')).not.toBeNull();
        expect(getButtonsByText(container, 'Refrescar')).toHaveLength(1);
        expect(container.textContent).toContain('Notas rápidas por artista');
        expect(container.textContent).toContain('Promoción diaria y reporte PDF');
        expect(container.textContent).toContain('Europe/Berlin');
        expect(container.textContent).not.toContain('America/Guayaquil');
        expect(hasTableHeader(container, 'Artista')).toBe(true);
        expect(hasTableHeader(container, 'Acciones')).toBe(true);
        expect(container.textContent).not.toContain('Todavía no hay perfiles de artista.');
        expect(getPartyMock).toHaveBeenCalledWith(101);
        expect(
          container.querySelector<HTMLTextAreaElement>('textarea[aria-label="Nota o pendiente para La Ruta"]')?.value,
        ).toBe('Pendiente bio');
      });
    } finally {
      await cleanup();
    }
  });

  it.each([
    { surface: 'quick notes', slug: 'la-ruta', expected: 'la-ruta' },
    { surface: 'roster', slug: null, expected: '101' },
  ])('opens the artist profile from $surface ($expected)', async ({ surface, slug, expected }) => {
    listArtistProfilesMock.mockResolvedValue([buildArtist({ apSlug: slug, apHasUserAccount: false })]);
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      await waitForExpectation(() => {
        const rosterAndNoteLinks = within(container).getAllByRole('link', { name: 'La Ruta' }).slice(0, 2);
        expect(rosterAndNoteLinks.map((link) => link.getAttribute('href'))).toEqual([
          `/a/${expected}`, `/a/${expected}`,
        ]);
      });
      await act(async () => {
        const links = within(container).getAllByRole('link', { name: 'La Ruta' });
        const link = links.find((candidate) => Boolean(candidate.closest('tbody')) === (surface === 'roster'));
        if (!link) throw new Error(`Artist link missing from ${surface}`);
        fireEvent.click(link);
      });
      expect(within(container).getByRole('heading', { name: expected })).toBeTruthy();
    } finally {
      await cleanup();
    }
  });

  it('returns focus to the refresh button after reloading artists', async () => {
    let resolveRefresh: (artists: ArtistProfileDTO[]) => void = () => undefined;
    const refreshPromise = new Promise<ArtistProfileDTO[]>((resolve) => {
      resolveRefresh = resolve;
    });
    listArtistProfilesMock
      .mockResolvedValueOnce([buildArtist()])
      .mockImplementationOnce(() => refreshPromise);

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      let refreshButton: HTMLButtonElement | null = null;
      await waitForExpectation(() => {
        refreshButton = container.querySelector<HTMLButtonElement>('button[aria-label="Refrescar artistas"]');
        expect(refreshButton).not.toBeNull();
      });
      if (!refreshButton) throw new Error('Refresh button not found');

      await act(async () => {
        refreshButton?.focus();
        await flushPromises();
      });
      expect(document.activeElement).toBe(refreshButton);

      await act(async () => {
        refreshButton?.dispatchEvent(new MouseEvent('click', { bubbles: true }));
        await flushPromises();
      });
      expect(listArtistProfilesMock).toHaveBeenCalledTimes(2);

      await act(async () => {
        resolveRefresh([buildArtist({ apFollowerCount: 13 })]);
        await refreshPromise;
        await flushPromises();
        await flushPromises();
      });

      await waitForExpectation(() => {
        const focusedRefreshButton = container.querySelector<HTMLButtonElement>('button[aria-label="Refrescar artistas"]');
        expect(focusedRefreshButton).not.toBeNull();
        expect(document.activeElement).toBe(focusedRefreshButton);
      });
    } finally {
      await cleanup();
    }
  });

  it('blocks profile writes when the canonical genre catalog cannot be loaded', async () => {
    listArtistProfilesMock.mockResolvedValue([buildArtist()]);
    listCatalogItemsMock.mockRejectedValue(
      Object.assign(new Error('catalog unavailable'), { status: 403 }),
    );

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      let editButton: HTMLButtonElement | null = null;
      await waitForExpectation(() => {
        editButton = container.querySelector<HTMLButtonElement>('button[aria-label="Editar perfil de La Ruta"]');
        expect(editButton).not.toBeNull();
      });

      await act(async () => {
        editButton?.dispatchEvent(new MouseEvent('click', { bubbles: true }));
        await flushPromises();
      });

      await waitForExpectation(() => {
        expect(document.body.textContent).toContain(
          'No se pudo cargar el catálogo de géneros. Intenta nuevamente antes de guardar.',
        );
        const dialog = document.body.querySelector<HTMLElement>('[role="dialog"]');
        expect(dialog).not.toBeNull();
        const saveButton = dialog
          ? getButtonsByText(dialog, 'Guardar')[0] as HTMLButtonElement | undefined
          : undefined;
        expect(saveButton).toBeDefined();
        expect(saveButton?.disabled).toBe(true);
      });
      expect(upsertArtistProfileMock).not.toHaveBeenCalled();
    } finally {
      await cleanup();
    }
  });

  it('loads only the visible artist Party and can clear its CRM note', async () => {
    listArtistProfilesMock.mockResolvedValue([buildArtist()]);
    updatePartyMock.mockResolvedValue(buildParty({ notes: '' }));

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      let noteField: HTMLTextAreaElement | null = null;
      await waitForExpectation(() => {
        noteField = container.querySelector<HTMLTextAreaElement>(
          'textarea[aria-label="Nota o pendiente para La Ruta"]',
        );
        expect(noteField?.value).toBe('Pendiente bio');
      });
      if (!noteField) throw new Error('Artist note field not found');

      await changeTextArea(noteField, '   ');
      const saveButton = container.querySelector<HTMLButtonElement>(
        'button[aria-label="Guardar nota para La Ruta"]',
      );
      expect(saveButton).not.toBeNull();

      await act(async () => {
        saveButton?.dispatchEvent(new MouseEvent('click', { bubbles: true }));
        await flushPromises();
      });

      await waitForExpectation(() => {
        expect(updatePartyMock).toHaveBeenCalledWith(101, { uNotes: '' });
        expect(container.textContent).toContain('Nota guardada.');
        expect(noteField?.value).toBe('');
      });
    } finally {
      await cleanup();
    }
  });

  const openEditor = async (container: HTMLElement) => {
    let editButton: HTMLButtonElement | null = null;
    await waitForExpectation(() => {
      editButton = container.querySelector<HTMLButtonElement>('button[aria-label="Editar perfil de La Ruta"]');
      expect(editButton).not.toBeNull();
    });
    await act(async () => {
      editButton?.dispatchEvent(new MouseEvent('click', { bubbles: true }));
      await flushPromises();
    });
    let dialog: HTMLElement | null = null;
    await waitForExpectation(() => {
      dialog = document.body.querySelector<HTMLElement>('[role="dialog"]');
      expect(dialog).not.toBeNull();
      expect((getButtonsByText(dialog!, 'Guardar')[0] as HTMLButtonElement | undefined)?.disabled).toBe(false);
    });
    return dialog as unknown as HTMLElement;
  };

  const clickButton = async (root: ParentNode, labelText: string) => {
    const button = getButtonsByText(root, labelText)[0];
    if (!button) throw new Error(`Button not found: ${labelText}`);
    await act(async () => {
      button.dispatchEvent(new MouseEvent('click', { bubbles: true }));
      await flushPromises();
    });
  };

  const imageUrlField = (dialog: HTMLElement) => {
    const field = dialog.querySelector<HTMLInputElement>('input[aria-label="URL de la imagen del artista"]');
    if (!field) throw new Error('Artist image URL field not found');
    return field;
  };

  const changeInput = async (element: HTMLInputElement, value: string) => {
    const valueSetter = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')?.set;
    if (!valueSetter) throw new Error('Input value setter not found');
    await act(async () => {
      valueSetter.call(element, value);
      element.dispatchEvent(new Event('input', { bubbles: true }));
      await flushPromises();
    });
  };

  const settlePreview = async (dialog: HTMLElement, outcome: 'load' | 'error') => {
    const preview = dialog.querySelector<HTMLImageElement>('img[alt="Vista previa"]');
    if (!preview) throw new Error('Preview not found');
    await act(async () => {
      preview.dispatchEvent(new Event(outcome));
      await flushPromises();
    });
  };

  const savedHeroImage = () =>
    (upsertArtistProfileMock.mock.calls[0]?.[0] as { apuHeroImageUrl?: string | null } | undefined)?.apuHeroImageUrl;

  it('saves a hosted picture link and offers no embedded file picker', async () => {
    listArtistProfilesMock.mockResolvedValue([buildArtist({ apHeroImageUrl: 'https://cdn.example.com/old.jpg' })]);
    upsertArtistProfileMock.mockResolvedValue(buildArtist());

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      const dialog = await openEditor(container);
      expect(dialog.querySelector('input[type="file"]')).toBeNull();
      expect(dialog.textContent).not.toContain('data URL');
      expect(dialog.querySelector('[data-testid="artist-hero-image-status"]')?.textContent).toBe('Imagen guardada');
      expect(imageUrlField(dialog).value).toBe('https://cdn.example.com/old.jpg');

      await changeInput(imageUrlField(dialog), '  https://cdn.example.com/new.jpg  ');
      expect(dialog.querySelector('[data-testid="artist-hero-image-status"]')?.textContent)
        .toBe('Imagen nueva sin guardar');
      expect(dialog.querySelector<HTMLImageElement>('img[alt="Vista previa"]')?.getAttribute('src'))
        .toBe('https://cdn.example.com/new.jpg');

      // A new link cannot be saved while its preview is still loading.
      await clickButton(dialog, 'Guardar');
      await waitForExpectation(() => {
        expect(dialog.textContent).toContain('Espera a que la vista previa de la imagen termine de cargar antes de guardar.');
      });
      expect(upsertArtistProfileMock).not.toHaveBeenCalled();

      await settlePreview(dialog, 'load');
      await clickButton(dialog, 'Guardar');
      await waitForExpectation(() => expect(upsertArtistProfileMock).toHaveBeenCalledTimes(1));
      expect(savedHeroImage()).toBe('https://cdn.example.com/new.jpg');
    } finally {
      await cleanup();
    }
  });

  it('refuses to resend a legacy embedded picture and saves once it is removed', async () => {
    const embedded = `data:image/png;base64,${'A'.repeat(4096)}`;
    listArtistProfilesMock.mockResolvedValue([buildArtist({ apHeroImageUrl: embedded })]);
    upsertArtistProfileMock.mockResolvedValue(buildArtist());

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      const dialog = await openEditor(container);
      expect(dialog.querySelector('[data-testid="artist-hero-image-status"]')?.textContent)
        .toBe('Imagen embebida heredada');
      expect(imageUrlField(dialog).value).toBe('');
      const download = Array.from(dialog.querySelectorAll<HTMLAnchorElement>('a'))
        .find((link) => buttonText(link) === 'Descargar imagen actual');
      expect(download?.getAttribute('href')).toBe(embedded);
      expect(download?.getAttribute('download')).toBe('portada-la-ruta');

      await clickButton(dialog, 'Guardar');
      await waitForExpectation(() => {
        expect(dialog.textContent).toContain('Esta imagen está embebida en el perfil y ya no se puede guardar así.');
      });
      expect(upsertArtistProfileMock).not.toHaveBeenCalled();

      await clickButton(dialog, 'Quitar');
      expect(dialog.querySelector('[data-testid="artist-hero-image-status"]')?.textContent).toBe('Sin imagen');
      await clickButton(dialog, 'Guardar');
      await waitForExpectation(() => expect(upsertArtistProfileMock).toHaveBeenCalledTimes(1));
      expect(savedHeroImage()).toBeNull();
    } finally {
      await cleanup();
    }
  });

  it('rejects pasted embedded data and links that are not absolute http URLs', async () => {
    listArtistProfilesMock.mockResolvedValue([buildArtist()]);
    upsertArtistProfileMock.mockResolvedValue(buildArtist());

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      const dialog = await openEditor(container);
      await changeInput(imageUrlField(dialog), 'data:image/png;base64,AAAA');
      expect(imageUrlField(dialog).value).toBe('');
      expect(dialog.textContent).toContain('No se pueden pegar imágenes embebidas.');

      await changeInput(imageUrlField(dialog), 'cdn.example.com/foto.jpg');
      await clickButton(dialog, 'Guardar');
      await waitForExpectation(() => {
        expect(dialog.textContent).toContain('El enlace de la imagen debe ser una URL pública completa (https://…).');
      });
      expect(upsertArtistProfileMock).not.toHaveBeenCalled();
    } finally {
      await cleanup();
    }
  });

  it('blocks a new link that does not load as an image but not an unchanged stored one', async () => {
    const stored = 'https://open.spotify.com/artist/abc';
    listArtistProfilesMock.mockResolvedValue([buildArtist({ apHeroImageUrl: stored })]);
    upsertArtistProfileMock.mockResolvedValue(buildArtist());

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    const failPreview = (dialog: HTMLElement) => settlePreview(dialog, 'error');

    try {
      const dialog = await openEditor(container);
      await changeInput(imageUrlField(dialog), 'https://open.spotify.com/artist/other');
      await failPreview(dialog);
      expect(dialog.textContent).toContain('Este enlace no carga como imagen.');
      await clickButton(dialog, 'Guardar');
      await waitForExpectation(() => {
        expect(dialog.textContent).toContain('El enlace de la imagen no carga como imagen.');
      });
      expect(upsertArtistProfileMock).not.toHaveBeenCalled();

      // A transient failure is not final: retrying remounts the preview.
      await clickButton(dialog, 'Reintentar');
      expect(dialog.textContent).not.toContain('Este enlace no carga como imagen.');
      expect(dialog.querySelector('img[alt="Vista previa"]')).not.toBeNull();
      await failPreview(dialog);
      // Clearing and pasting the same link again also starts a new attempt.
      await changeInput(imageUrlField(dialog), '');
      await changeInput(imageUrlField(dialog), 'https://open.spotify.com/artist/other');
      expect(dialog.textContent).not.toContain('Este enlace no carga como imagen.');
      expect(dialog.querySelector('img[alt="Vista previa"]')).not.toBeNull();

      await changeInput(imageUrlField(dialog), stored);
      await failPreview(dialog);
      expect(dialog.textContent).toContain('Este enlace no carga como imagen.');
      await clickButton(dialog, 'Guardar');
      await waitForExpectation(() => expect(upsertArtistProfileMock).toHaveBeenCalledTimes(1));
      expect(savedHeroImage()).toBe(stored);
    } finally {
      await cleanup();
    }
  });

  it('starts Stripe payout onboarding for a listed artist by party id without leaving the page', async () => {
    listArtistProfilesMock.mockResolvedValue([buildArtist({ apArtistId: 101, apDisplayName: 'La Ruta' })]);
    createArtistConnectOnboardingLinkMock.mockResolvedValue({
      colAccountId: 'acct_test_1',
      colOnboardingUrl: 'https://connect.stripe.test/setup/e/acct_test_1/abc',
      colAccountCreated: true,
    });

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      let connectButton: HTMLButtonElement | null = null;
      await waitForExpectation(() => {
        connectButton = container.querySelector<HTMLButtonElement>('button[aria-label="Conectar pagos de La Ruta"]');
        expect(connectButton).not.toBeNull();
      });
      await act(async () => {
        connectButton?.dispatchEvent(new MouseEvent('click', { bubbles: true }));
        await flushPromises();
      });
      let dialog: HTMLElement | null = null;
      await waitForExpectation(() => {
        dialog = document.body.querySelector<HTMLElement>('[role="dialog"]');
        expect(dialog?.textContent).toContain('Conectar pagos de La Ruta');
      });
      if (!dialog) throw new Error('Connect onboarding dialog not found');
      expect(createArtistConnectOnboardingLinkMock).not.toHaveBeenCalled();

      const country = (dialog as HTMLElement).querySelector<HTMLInputElement>('input[aria-label="País de la cuenta"]');
      if (!country) throw new Error('Country input not found');
      await changeInput(country, 'US');
      await clickButton(dialog, 'Generar enlace');
      const pageUrl = `${window.location.origin}${window.location.pathname}`;
      await waitForExpectation(() => {
        expect(createArtistConnectOnboardingLinkMock).toHaveBeenCalledWith(101, {
          colRefreshUrl: pageUrl,
          colReturnUrl: pageUrl,
          colCountry: 'US',
        });
        expect(document.body.textContent).toContain('Se creó una cuenta de Stripe nueva (acct_test_1).');
      });

      await clickButton(document.body, 'Cerrar');
      await waitForExpectation(() => {
        expect(document.body.textContent).not.toContain('Se creó una cuenta de Stripe nueva');
      });
      expect(container.textContent).toContain('Label / Artistas');
    } finally {
      await cleanup();
    }
  });
});
