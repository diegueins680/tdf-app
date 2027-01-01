import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { MemoryRouter } from 'react-router-dom';
import { fireEvent, waitFor, within } from '@testing-library/react';

import type { RadioStreamDTO } from '../api/radio';

const search = jest.fn(async (): Promise<RadioStreamDTO[]> => []);
const listPublic = jest.fn(async (): Promise<{ slug: string }[]> => []);
const getPublic = jest.fn(async (slug: string) => ({
  slug, displayArtist: 'TDF', tracks: ['preview', 'first', 'second'].map((id) => ({
    trackId: id, recordingId: id, title: id, displayArtist: 'Artista',
    sources: [{ role: id === 'preview' ? 'preview_audio' : 'stream_audio', assetId: id }],
  })),
}));
const authorize = jest.fn(async (id: string) => ({ url: 'https://cdn.test/' + id }));
jest.unstable_mockModule('../api/musicReleases', () => ({ musicReleases: { listPublic, getPublic } }));
jest.unstable_mockModule('../player/assetAccess', () => ({ authorizePlayerAsset: authorize }));
const clearPresence = jest.fn(async () => undefined);
const radioFacets = jest.fn(async (): Promise<Record<string, { id: string; count: number }[]>> => ({}));
const listItems = jest.fn(async (_catalog: string): Promise<{ items: unknown[]; total: number }> => ({ items: [], total: 0 }));
jest.unstable_mockModule('../api/radio', () => ({ RadioAPI: { search, clearPresence, listAutoStopOptions: jest.fn(async () => []) } }));
jest.unstable_mockModule('../api/taxonomy', () => ({
  Taxonomy: { filterOptions: jest.fn(async () => ({ countries: [], regions: [], cities: [], genres: [] })), radioFacets },
  appendTaxonomyParams: (params: URLSearchParams) => params,
}));
jest.unstable_mockModule('../api/fans', () => ({ Fans: { getProfile: jest.fn(async () => ({})) } }));
jest.unstable_mockModule('../api/catalogs', () => ({ Catalogs: { listItems } }));
jest.unstable_mockModule('../services/tidalAgent', () => ({ generateTidalCode: jest.fn() }));
const { Slider } = await import('@mui/material');
jest.unstable_mockModule('@mui/material/Slider', () => ({ default: Slider }));
const { default: RadioWidget } = await import('./RadioWidget');
(globalThis as typeof globalThis & { IS_REACT_ACT_ENVIRONMENT: boolean }).IS_REACT_ACT_ENVIRONMENT = true;

const VAR = '--tdf-radio-bar-height';
const originalMatchMedia = window.matchMedia;

/** Emulates a viewport width for MUI's useMediaQuery (max-width queries only). */
const setViewportWidth = (width: number) => {
  window.matchMedia = (query: string) => {
    const max = /max-width:\s*([\d.]+)px/.exec(query);
    const min = /min-width:\s*([\d.]+)px/.exec(query);
    const matches = (max ? width <= Number(max[1]) : true) && (min ? width >= Number(min[1]) : true);
    return {
      matches,
      media: query,
      onchange: null,
      addListener: () => undefined,
      removeListener: () => undefined,
      addEventListener: () => undefined,
      removeEventListener: () => undefined,
      dispatchEvent: () => false,
    } as MediaQueryList;
  };
};

let pause: ReturnType<typeof jest.spyOn>;
let load: ReturnType<typeof jest.spyOn>;
let rect: ReturnType<typeof jest.spyOn>;

beforeEach(() => {
  window.localStorage.clear();
  pause = jest.spyOn(HTMLMediaElement.prototype, 'pause').mockImplementation(() => undefined);
  load = jest.spyOn(HTMLMediaElement.prototype, 'load').mockImplementation(() => undefined);
  rect = jest.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
    const height = this.getAttribute('data-testid') === 'radio-docked-bar' ? 58 : 0;
    return { x: 0, y: 0, top: 0, left: 0, right: 0, bottom: height, width: 0, height, toJSON: () => ({}) };
  });
});

afterEach(() => {
  window.matchMedia = originalMatchMedia;
  pause.mockRestore();
  load.mockRestore();
  rect.mockRestore();
  document.documentElement.style.removeProperty(VAR);
  document.body.style.paddingBottom = '';
});

const renderWidget = async (docked = true) => {
  const container = document.createElement('div');
  document.body.appendChild(container);
  const root: Root = createRoot(container);
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  await act(async () => {
    root.render(
      <QueryClientProvider client={client}>
        <MemoryRouter initialEntries={['/live-sessions/registro']}>
          <RadioWidget />
        </MemoryRouter>
      </QueryClientProvider>,
    );
  });
  const bar = await waitFor(() => {
    const node = container.querySelector<HTMLElement>(`[data-testid="${docked ? 'radio-docked-bar' : 'radio-floating-panel'}"]`);
    expect(node).not.toBeNull();
    return node!;
  });
  return {
    container,
    bar,
    unmount: async () => {
      await act(async () => root.unmount());
      container.remove();
      client.clear();
    },
  };
};

it('drops prev/next from the docked bar on phones while keeping play, mute, hide and expand', async () => {
  setViewportWidth(360);
  const { container, unmount } = await renderWidget();
  try {
    await waitFor(() => expect(container.querySelector('[aria-label="Saltar a la estación anterior"]')).toBeNull());
    expect(container.querySelector('[aria-label="Saltar a la siguiente estación"]')).toBeNull();
    for (const label of ['Reproducir radio', 'Silenciar radio', 'Minimizar radio', 'Expandir radio']) {
      expect(container.querySelector(`[aria-label="${label}"]`)).not.toBeNull();
    }
    // The status text takes the remaining width (flex: 1, minWidth: 0) instead of a fixed 220px box.
    const status = container.querySelector<HTMLElement>('[data-testid="radio-docked-status"]')!;
    expect(window.getComputedStyle(status).minWidth).toBe('0');
    expect(window.getComputedStyle(status).flexGrow).toBe('1');
  } finally {
    await unmount();
  }
});

it('keeps prev/next in the docked bar on wider screens', async () => {
  setViewportWidth(1024);
  const { container, unmount } = await renderWidget();
  try {
    expect(container.querySelector('[aria-label="Saltar a la estación anterior"]')).not.toBeNull();
    expect(container.querySelector('[aria-label="Saltar a la siguiente estación"]')).not.toBeNull();
  } finally {
    await unmount();
  }
});

it('publishes the docked bar height as a CSS variable and reserves it at the bottom of the page', async () => {
  setViewportWidth(360);
  document.body.style.paddingBottom = '';
  const { container, unmount } = await renderWidget();
  try {
    await waitFor(() => expect(document.documentElement.style.getPropertyValue(VAR)).toBe('58px'));
    expect(document.body.style.paddingBottom).toBe('calc(var(--tdf-global-player-height, 0px) + var(--tdf-radio-bar-height, 0px))');

    // Hiding the bar releases the reserved space.
    await act(async () => {
      fireEvent.click(container.querySelector('[aria-label="Minimizar radio"]')!);
    });
    await waitFor(() => expect(document.documentElement.style.getPropertyValue(VAR)).toBe(''));
    expect(document.body.style.paddingBottom).toBe('');
  } finally {
    await unmount();
  }
});

it('removes the CSS variable when the widget unmounts', async () => {
  setViewportWidth(360);
  const { unmount } = await renderWidget();
  await waitFor(() => expect(document.documentElement.style.getPropertyValue(VAR)).toBe('58px'));
  await unmount();
  expect(document.documentElement.style.getPropertyValue(VAR)).toBe('');
  expect(document.body.style.paddingBottom).toBe('');
});

// A touch begins with pointerdown. Header buttons must never enter the drag
// handler: preventing this event suppresses native activation on touch devices.
it('lets header controls receive pointer events and minimizes back to the dock', async () => {
  setViewportWidth(320);
  const { container, unmount } = await renderWidget();
  try {
    await act(async () => {
      fireEvent.click(container.querySelector('[aria-label="Expandir radio"]')!);
    });
    const minimize = container.querySelector('[aria-label="Minimizar radio a la barra"]')!;
    const icon = minimize.querySelector('svg') ?? minimize;
    let defaultAllowed = false;
    await act(async () => {
      defaultAllowed = fireEvent.pointerDown(icon, { pointerId: 1, pointerType: 'touch', clientX: 180, clientY: 40 });
    });
    expect(defaultAllowed).toBe(true);
    await act(async () => {
      fireEvent.pointerUp(icon, { pointerId: 1, pointerType: 'touch' });
      fireEvent.click(minimize);
    });
    expect(container.querySelector('[data-testid="radio-docked-bar"]')).not.toBeNull();
    expect(window.localStorage.getItem('radio-mini-visible')).toBe('1');
  } finally {
    await unmount();
  }
});

it('restores the radio after hiding the docked bar and remembers the choice', async () => {
  setViewportWidth(320);
  const { container, unmount } = await renderWidget();
  try {
    await act(async () => {
      fireEvent.click(container.querySelector('[aria-label="Minimizar radio"]')!);
    });
    expect(window.localStorage.getItem('radio-mini-dismissed')).toBe('1');
    expect(container.querySelector('[data-testid="radio-docked-bar"]')).toBeNull();
    await act(async () => {
      fireEvent.click(container.querySelector('button')!);
    });
    expect(container.querySelector('[data-testid="radio-docked-bar"]')).not.toBeNull();
    expect(window.localStorage.getItem('radio-mini-dismissed')).toBe('0');
  } finally {
    await unmount();
  }
});

it.each([320, 360, 1024])('minimizes a restored floating player at %ipx without intercepting the control pointer', async (width) => {
  setViewportWidth(width);
  window.localStorage.setItem('radio-mini-visible', '0');
  window.localStorage.setItem('radio-position', JSON.stringify({ x: 900, y: 1400 }));
  const { container, unmount } = await renderWidget(false);
  try {
    const minimize = container.querySelector<HTMLButtonElement>('[aria-label="Minimizar radio a la barra"]')!;
    expect(minimize).not.toBeNull();
    // Buttons in the drag handle must receive a native pointer/click sequence.
    expect(fireEvent.pointerDown(minimize, { pointerId: 1, clientX: 100, clientY: 100 })).toBe(true);
    await act(async () => {
      fireEvent.pointerUp(minimize, { pointerId: 1 });
      fireEvent.click(minimize);
    });
    expect(container.querySelector('[data-testid="radio-floating-panel"]')).toBeNull();
    expect(container.querySelector('[data-testid="radio-docked-bar"]')).not.toBeNull();
    expect(window.localStorage.getItem('radio-mini-visible')).toBe('1');
    await waitFor(() => expect(document.documentElement.style.getPropertyValue(VAR)).toBe('58px'));

    await act(async () => {
      fireEvent.click(container.querySelector('[aria-label="Expandir radio"]')!);
    });
    expect(container.querySelector('[data-testid="radio-floating-panel"]')).not.toBeNull();
    expect(container.querySelector('[data-testid="radio-docked-bar"]')).toBeNull();
    const content = container.querySelector<HTMLElement>('[data-testid="radio-panel-content"]')!;
    expect(window.getComputedStyle(content).overflowY).toBe('auto');
    await act(async () => { fireEvent.keyDown(content, { key: 'Escape' }); });
    expect(container.querySelector('[data-testid="radio-floating-panel"]')).toBeNull();
    expect(container.querySelector('[data-testid="radio-docked-bar"]')).not.toBeNull();
  } finally {
    await unmount();
  }
});

it('opens and focuses the prompt from a native button without hijacking other radio controls', async () => {
  setViewportWidth(360);
  window.localStorage.setItem('radio-mini-visible', '0');
  const { bar, unmount } = await renderWidget(false);
  try {
    const panel = within(bar);
    await act(async () => { fireEvent.click(panel.getByLabelText('Silenciar al cargar')); });
    expect(panel.getByLabelText('Mostrar panel completo de radio').getAttribute('aria-expanded')).toBe('false');

    const toggle = panel.getByRole('button', { name: 'Escribir prompt' });
    expect(toggle).toBeInstanceOf(HTMLButtonElement);
    expect(toggle.tabIndex).toBe(0);
    expect(toggle.getAttribute('aria-expanded')).toBe('false');
    await act(async () => {
      toggle.focus();
      toggle.click();
    });
    expect(toggle.getAttribute('aria-expanded')).toBe('true');
    const input = await panel.findByRole<HTMLInputElement>('textbox', { name: 'Nuevo prompt' });
    await waitFor(() => expect(document.activeElement).toBe(input));
    await act(async () => { fireEvent.change(input, { target: { value: 'Quenas' } }); });
    await act(async () => { toggle.click(); });
    expect(toggle.getAttribute('aria-expanded')).toBe('false');
    expect(document.activeElement).toBe(toggle);
    await act(async () => { toggle.click(); });
    await waitFor(() => expect(document.activeElement).toBe(input));
    expect(input.value).toBe('Quenas');
    expect(window.localStorage.getItem('radio-mute-on-load')).toBe('1');
  } finally {
    await unmount();
  }
});

it('keeps focus on the full panel toggle even when the prompt finishes opening', async () => {
  setViewportWidth(360);
  window.localStorage.setItem('radio-mini-visible', '0');
  const { bar, unmount } = await renderWidget(false);
  try {
    const panel = within(bar);
    const prompt = panel.getByRole('button', { name: 'Escribir prompt' });
    const toggle = panel.getByRole('button', { name: 'Mostrar panel completo de radio' });
    await act(async () => { prompt.click(); });
    await act(async () => { toggle.click(); });
    expect(toggle.getAttribute('aria-expanded')).toBe('true');
    expect(document.activeElement).toBe(toggle);
    const prompts = document.getElementById(prompt.getAttribute('aria-controls')!);
    await waitFor(() => expect(prompts?.classList.contains('MuiCollapse-entered')).toBe(true));
    expect(document.activeElement).toBe(toggle);

    await act(async () => { panel.getByRole('textbox', { name: 'Nuevo prompt' }).focus(); });
    await act(async () => { toggle.click(); });
    expect(document.activeElement).toBe(toggle);
    expect(toggle.getAttribute('aria-expanded')).toBe('false');
    expect(prompt.getAttribute('aria-expanded')).toBe('true');
  } finally {
    await unmount();
  }
});

it('loads the TDF studio clip when the catalog is empty', async () => {
  const { container, unmount } = await renderWidget();
  try {
    expect(container.querySelector('audio')?.getAttribute('src')).toBe('/audio/tdf-studio.m4a');
  } finally {
    await unmount();
  }
});

it('preserves a saved station, then advances through TDF audio and skips failed sources', async () => {
  const urls = ['https://one.example/live', 'https://two.example/live', 'https://media.tdfrecords.net/live'];
  search.mockResolvedValue(urls.map((rsStreamUrl, rsId) => ({ rsStreamUrl, rsId, rsActive: true })));
  window.localStorage.setItem('radio-active-id', 'db-0');
  const play = jest.spyOn(HTMLMediaElement.prototype, 'play').mockResolvedValue(undefined);
  const { container, unmount } = await renderWidget();
  try {
    const audio = container.querySelector('audio')!;
    await waitFor(() => expect(audio.src).toBe(urls[0]));
    await act(async () => { fireEvent.error(audio); });
    expect(audio.src).toBe(urls[2]);
    expect(play).not.toHaveBeenCalled();
    await act(async () => { fireEvent.click(container.querySelector('[aria-label="Reproducir radio"]')!); });
    await act(async () => { fireEvent.error(audio); });
    expect(audio.getAttribute('src')).toBe('/audio/tdf-studio.m4a');
    await act(async () => { fireEvent.ended(audio); });
    expect(audio.src).toBe(urls[1]);
    expect(container.querySelector('[aria-label="Pausar radio"]')).not.toBeNull();
  } finally {
    play.mockRestore();
    search.mockResolvedValue([]);
    await unmount();
  }
});

it('keeps the source ready when the browser requires another play gesture', async () => {
  const play = jest.spyOn(HTMLMediaElement.prototype, 'play')
    .mockRejectedValueOnce(new DOMException('Gesture required', 'NotAllowedError'))
    .mockResolvedValue(undefined);
  const { container, unmount } = await renderWidget();
  try {
    const audio = container.querySelector('audio')!;
    const source = audio.src;
    const clickPlay = () => fireEvent.click(container.querySelector('[aria-label="Reproducir radio"]')!);
    await act(async () => { clickPlay(); });
    expect(audio.src).toBe(source);
    expect(container.querySelector('[aria-label="Reproducir radio"]')).not.toBeNull();
    await act(async () => { clickPlay(); });
    expect(audio.src).toBe(source);
    expect(container.querySelector('[aria-label="Pausar radio"]')).not.toBeNull();
  } finally {
    play.mockRestore();
    await unmount();
  }
});

it('queues full TDF tracks, authorizes on Play and advances after a denied asset', async () => {
  listPublic.mockResolvedValue([{ slug: 'public-release' }]);
  authorize.mockRejectedValueOnce(new Error('Grant expired'));
  const play = jest.spyOn(HTMLMediaElement.prototype, 'play').mockResolvedValue(undefined);
  const { container, unmount } = await renderWidget();
  try {
    await waitFor(() => expect(container.textContent).toContain('first'));
    expect(authorize).not.toHaveBeenCalled();
    await act(async () => { fireEvent.click(container.querySelector('[aria-label="Reproducir radio"]')!); });
    const audio = container.querySelector('audio')!;
    await waitFor(() => expect(audio.src).toBe('https://cdn.test/second'));
    expect(authorize.mock.calls.map(([id]) => id)).toEqual(['first', 'second']);
    expect(play).toHaveBeenCalled();
    await act(async () => { fireEvent.ended(audio); });
    expect(audio.getAttribute('src')).toBe('/audio/tdf-studio.m4a');
  } finally {
    listPublic.mockResolvedValue([]);
    authorize.mockClear();
    play.mockRestore();
    await unmount();
  }
});

it('cannot start a late catalog grant after a different media source takes over', async () => {
  listPublic.mockResolvedValue([{ slug: 'public-release' }]);
  let finish!: (value: { url: string }) => void;
  authorize.mockImplementationOnce(() => new Promise(resolve => { finish = resolve; }));
  const play = jest.spyOn(HTMLMediaElement.prototype, 'play').mockResolvedValue(undefined);
  const { claimMedia, releaseMedia } = await import('../player/mediaPlayback');
  const other = {};
  const { container, unmount } = await renderWidget();
  try {
    await waitFor(() => expect(container.textContent).toContain('first'));
    await act(async () => { fireEvent.click(container.querySelector('[aria-label="Reproducir radio"]')!); });
    act(() => claimMedia(other, () => undefined));
    await act(async () => { finish({ url: 'https://cdn.test/late' }); });
    expect(play).not.toHaveBeenCalled();
    expect(container.querySelector('audio')?.getAttribute('src')).toBeNull();
  } finally {
    releaseMedia(other);
    listPublic.mockResolvedValue([]);
    play.mockRestore();
    await unmount();
  }
});

// A chip is a shortcut to stations: one that no listed station carries leads
// to an empty catalog, whatever the country and genre catalogs contain.
it('offers quick chips only for countries and genres that listed stations carry', async () => {
  const [AF, EC, US, ROCK, JAZZ] = [1, 2, 3, 4, 5].map((n) => `aaaaaaaa-0000-4000-8000-00000000000${n}`) as [string, string, string, string, string];
  const item = (id: string, name: string, sortOrder: number) => ({ id, name, sortOrder, active: true, workflowState: 'published' });
  listItems.mockImplementation(async (catalog) => {
    const items = catalog === 'countries'
      ? [item(AF, 'Afganistán', 1), item(EC, 'Ecuador', 2), item(US, 'Estados Unidos', 3)]
      : [item(ROCK, 'Rock', 1), item(JAZZ, 'Jazz', 2)];
    return { items, total: items.length };
  });
  // The facets also count a station in the United States that the list withholds.
  const counted = (...ids: string[]) => ids.map((id) => ({ id, count: 1 }));
  radioFacets.mockResolvedValue({ countries: counted(US, EC), genres: counted(JAZZ) });
  search.mockResolvedValue([{
    rsId: 1, rsName: 'Radio Quito', rsStreamUrl: 'https://radio.test/quito', rsActive: true,
    rsCountryId: EC, rsCountry: 'Ecuador', rsGenreId: JAZZ, rsGenre: 'Jazz',
  } as RadioStreamDTO]);
  setViewportWidth(1280);
  const { container, unmount } = await renderWidget();
  const chip = (label: string) => [...container.querySelectorAll<HTMLElement>('.MuiChip-root[aria-pressed]')]
    .find((node) => node.textContent === label);
  try {
    await act(async () => {
      fireEvent.click(container.querySelector('[aria-label="Expandir radio"]')!);
    });
    await waitFor(() => expect(chip('Ecuador')).toBeDefined());
    expect(chip('Jazz')).toBeDefined();
    expect(chip('Afganistán')).toBeUndefined();
    expect(chip('Estados Unidos')).toBeUndefined();
    expect(chip('Rock')).toBeUndefined();

    await act(async () => {
      fireEvent.click(chip('Ecuador')!);
    });
    await waitFor(() => expect(search).toHaveBeenCalledWith(expect.objectContaining({ countryIds: [EC] })));
    expect(chip('Ecuador')!.getAttribute('aria-pressed')).toBe('true');
    await act(async () => {
      fireEvent.click(chip('Ecuador')!);
    });
    expect(chip('Ecuador')!.getAttribute('aria-pressed')).toBe('false');

  } finally {
    await unmount();
    search.mockResolvedValue([]);
    radioFacets.mockResolvedValue({});
    listItems.mockResolvedValue({ items: [], total: 0 });
  }
});

// The facet counts include stations the list withholds, and the list is one
// page of the catalog. Neither a full page nor an active filter may let a chip
// through that no loaded station answers.
it('keeps quick chips to loaded stations on a full page and under the other active filter', async () => {
  const [EC, US, CO, ROCK, JAZZ] = [1, 2, 3, 4, 5].map((n) => `bbbbbbbb-0000-4000-8000-00000000000${n}`) as [string, string, string, string, string];
  const item = (id: string, name: string, sortOrder: number) => ({ id, name, sortOrder, active: true, workflowState: 'published' });
  listItems.mockImplementation(async (catalog) => {
    const items = catalog === 'countries'
      ? [item(EC, 'Ecuador', 1), item(US, 'Estados Unidos', 2), item(CO, 'Colombia', 3)]
      : [item(ROCK, 'Rock', 1), item(JAZZ, 'Jazz', 2)];
    return { items, total: items.length };
  });
  // Colombia is counted through a withheld station only; Ecuador also through a withheld jazz station.
  const counted = (...ids: string[]) => ids.map((id) => ({ id, count: 3 }));
  radioFacets.mockResolvedValue({ countries: counted(CO, EC, US), genres: counted(ROCK, JAZZ) });
  const tagged = (index: number) => (index === 0 ? { rsCountryId: EC, rsGenreId: ROCK } : index === 1 ? { rsCountryId: US, rsGenreId: JAZZ } : {});
  search.mockResolvedValue(Array.from({ length: 400 }, (_, index) => ({
    rsId: index + 1, rsName: `Radio ${index}`, rsStreamUrl: `https://radio.test/${index}`, rsActive: true, ...tagged(index),
  } as RadioStreamDTO)));
  setViewportWidth(1280);
  const { container, unmount } = await renderWidget();
  const chip = (label: string) => [...container.querySelectorAll<HTMLElement>('.MuiChip-root[aria-pressed]')]
    .find((node) => node.textContent === label);
  try {
    await act(async () => {
      fireEvent.click(container.querySelector('[aria-label="Expandir radio"]')!);
    });
    await waitFor(() => expect(chip('Ecuador')).toBeDefined());
    expect(chip('Estados Unidos')).toBeDefined();
    expect(chip('Colombia')).toBeUndefined();

    await act(async () => {
      fireEvent.click(chip('Jazz')!);
    });
    await waitFor(() => expect(chip('Ecuador')).toBeUndefined());
    expect(chip('Estados Unidos')).toBeDefined();
    expect(chip('Rock')).toBeDefined();
  } finally {
    await unmount();
    search.mockResolvedValue([]);
    radioFacets.mockResolvedValue({});
    listItems.mockResolvedValue({ items: [], total: 0 });
  }
});
