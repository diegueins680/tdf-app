import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { act } from 'react';
import type { ReactNode } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import type { CourseMetadata, CourseUpsert } from '../api/courses';

const getMetadataMock = jest.fn<(slug: string) => Promise<CourseMetadata>>();
const upsertMock = jest.fn<(payload: CourseUpsert) => Promise<CourseMetadata>>();

jest.unstable_mockModule('@mui/x-date-pickers/LocalizationProvider', () => ({
  LocalizationProvider: ({ children }: { children: ReactNode }) => <>{children}</>,
}));

jest.unstable_mockModule('@mui/x-date-pickers/AdapterLuxon', () => ({
  AdapterLuxon: class AdapterLuxon {},
}));

jest.unstable_mockModule('@mui/x-date-pickers/DatePicker', () => ({
  DatePicker: ({
    label,
    value,
  }: {
    label: string;
    value: { toISODate?: () => string | null } | null;
  }) => (
    <label>
      {label}
      <input aria-label={label} value={value?.toISODate?.() ?? ''} readOnly />
    </label>
  ),
}));

jest.unstable_mockModule('../api/courses', () => ({
  Courses: {
    getMetadata: (slug: string) => getMetadataMock(slug),
    upsert: (payload: CourseUpsert) => upsertMock(payload),
    listCohorts: () => Promise.resolve([{ ccSlug: 'produccion-musical-jun-2026', ccTitle: 'Curso de Producción Musical' }]),
  },
}));

const { default: CourseBuilderPage } = await import('./CourseBuilderPage');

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

const buildMetadata = (overrides: Partial<CourseMetadata> = {}): CourseMetadata => ({
  slug: 'produccion-musical-jun-2026',
  title: 'Curso de Producción Musical',
  subtitle: 'Presencial',
  format: 'Presencial',
  duration: 'Cuatro sábados',
  price: 150,
  currency: 'USD',
  capacity: 16,
  remaining: 16,
  locationLabel: 'TDF Records',
  locationMapUrl: '',
  whatsappCtaUrl: '',
  landingUrl: '',
  daws: ['Logic'],
  includes: ['Certificado'],
  sessions: [{ label: 'Sábado 1', date: '2030-05-02' }],
  syllabus: [{ title: 'Introducción', topics: ['Conceptos básicos'] }],
  sessionStartHour: 15,
  sessionDurationHours: 4,
  instructorName: 'Esteban Muñoz',
  instructorBio: 'Productor en TDF Records.',
  instructorAvatarUrl: '',
  ...overrides,
} as CourseMetadata);

const renderPage = async (container: HTMLElement) => {
  const qc = new QueryClient({
    defaultOptions: { queries: { retry: false, gcTime: 0 } },
  });
  let root: Root | null = createRoot(container);

  await act(async () => {
    root?.render(
      <QueryClientProvider client={qc}>
        <CourseBuilderPage />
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

const text = (element: Element | null | undefined) => (element?.textContent ?? '').replace(/\s+/g, ' ').trim();

const getButtonByText = (root: ParentNode, labelText: string) => {
  const button = Array.from(root.querySelectorAll<HTMLElement>('button, [role="button"]')).find(
    (element) => text(element) === labelText,
  );
  if (!(button instanceof HTMLElement)) throw new Error(`Button not found: ${labelText}`);
  return button;
};

const countButtonsByText = (root: ParentNode, labelText: string) =>
  Array.from(root.querySelectorAll<HTMLElement>('button, [role="button"]')).filter(
    (element) => text(element) === labelText,
  ).length;

const countLabelsByText = (root: ParentNode, labelText: string) =>
  Array.from(root.querySelectorAll('label')).filter((element) => text(element).replace('*', '').trim() === labelText).length;

const clickButton = async (button: HTMLElement) => {
  await act(async () => {
    button.dispatchEvent(new MouseEvent('click', { bubbles: true }));
    await flushPromises();
  });
};

// Publishing asks for confirmation first: nothing is sent until the operator accepts.
const publishCourse = async (container: HTMLElement) => {
  await clickButton(getButtonByText(container, 'Publicar curso'));
  await clickButton(getButtonByText(document.body, 'Sí, publicar'));
};

const getInputByLabelText = (root: ParentNode, labelText: string) => {
  const label = Array.from(root.querySelectorAll<HTMLLabelElement>('label')).find(
    (element) => text(element).replace('*', '').trim() === labelText,
  );
  if (!label) throw new Error(`Input label not found: ${labelText}`);

  const inputId = label.htmlFor;
  const input = inputId
    ? label.ownerDocument.getElementById(inputId)
    : label.querySelector('input,textarea');
  if (!(input instanceof HTMLInputElement || input instanceof HTMLTextAreaElement)) {
    throw new Error(`Input not found for label: ${labelText}`);
  }

  return input;
};

const changeInputValue = async (input: HTMLInputElement | HTMLTextAreaElement, value: string) => {
  const prototype =
    input instanceof HTMLTextAreaElement ? HTMLTextAreaElement.prototype : HTMLInputElement.prototype;
  const valueSetter = Object.getOwnPropertyDescriptor(prototype, 'value')?.set;
  if (!valueSetter) throw new Error('Input value setter not found');

  await act(async () => {
    valueSetter.call(input, value);
    input.dispatchEvent(new Event('input', { bubbles: true }));
    input.dispatchEvent(new Event('change', { bubbles: true }));
    await flushPromises();
  });
};

describe('CourseBuilderPage', () => {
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
    window.localStorage.clear();
    getMetadataMock.mockReset();
    upsertMock.mockReset();
    getMetadataMock.mockResolvedValue(buildMetadata());
    upsertMock.mockResolvedValue(buildMetadata());
  });

  it('defaults to 08:00 and honors the saved start hour when the course loads', async () => {
    let loadCourse!: (meta: CourseMetadata) => void;
    getMetadataMock.mockReturnValueOnce(new Promise<CourseMetadata>((resolve) => { loadCourse = resolve; }));
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      const startHour = getInputByLabelText(container, 'Hora de inicio (24h)');
      expect(startHour.value).toBe('8');
      await act(async () => {
        loadCourse(buildMetadata({ sessionStartHour: 15 }));
        await flushPromises();
      });
      await waitForExpectation(() => expect(startHour.value).toBe('15'));
    } finally {
      await cleanup();
    }
  });

  it('waits for a real local edit before creating a browser draft', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      await waitForExpectation(() => {
        expect(getMetadataMock).toHaveBeenCalledWith('produccion-musical-jun-2026');
        expect(window.localStorage.getItem('tdf-course-builder-draft')).toBeNull();
        expect(text(container)).not.toContain('Hay un borrador local guardado.');
      });

      const detailsSection = document.getElementById('detalles');
      if (!detailsSection) throw new Error('Details section not found');
      await changeInputValue(getInputByLabelText(detailsSection, 'Título'), 'Curso editado por admin');

      await waitForExpectation(() => {
        const rawDraft = window.localStorage.getItem('tdf-course-builder-draft');
        expect(rawDraft).not.toBeNull();
        expect(JSON.parse(rawDraft ?? '{}')).toMatchObject({
          title: 'Curso editado por admin',
        });
      });
    } finally {
      await cleanup();
    }
  });

  it('keeps the course-builder shortcuts aligned with their sections and avoids repeating the slug in the header', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    const scrolledSectionIds: string[] = [];
    const originalScrollIntoViewDescriptor = Object.getOwnPropertyDescriptor(
      HTMLElement.prototype,
      'scrollIntoView',
    );
    Object.defineProperty(HTMLElement.prototype, 'scrollIntoView', {
      configurable: true,
      value: function scrollIntoView(this: HTMLElement) {
        scrolledSectionIds.push(this.id);
      },
    });

    try {
      await waitForExpectation(() => {
        expect(text(container)).toContain('Crear curso');
        expect(text(container)).not.toContain('Slug:');
        expect(text(document.getElementById('detalles'))).not.toContain('Slug (auto)');
        expect(countLabelsByText(document.getElementById('detalles') ?? container, 'Enlace de la página del curso')).toBe(1);
        expect(text(document.getElementById('detalles'))).toContain('Slug sugerido:');
        expect(text(document.getElementById('detalles'))).toContain('Instructor principal');
        expect(text(document.getElementById('detalles'))).not.toContain('Cargar curso existente');
        expect(text(document.getElementById('sesiones'))).toContain('Sesiones');
        expect(text(document.getElementById('sesiones'))).toContain('Añadir sesión');
        expect(text(document.getElementById('temario'))).toContain('Temario');
        expect(text(document.getElementById('temario'))).toContain('Añadir sección');
        expect(text(document.getElementById('publicacion'))).toContain('Revisar y publicar');
        expect(text(document.getElementById('publicacion'))).toContain('Publicar curso');
        expect(countLabelsByText(container, 'Curso existente')).toBe(0);
        expect(getButtonByText(container, 'Cargar existente').getAttribute('aria-expanded')).toBe('false');
      });

      await clickButton(getButtonByText(container, 'Cargar existente'));

      await waitForExpectation(() => {
        expect(countLabelsByText(container, 'Curso existente')).toBe(1);
        expect(text(container)).toContain(
          'Usa esto solo para editar un curso ya publicado. Para crear uno nuevo, sigue con Detalles.',
        );
        expect(getButtonByText(container, 'Ocultar carga').getAttribute('aria-expanded')).toBe('true');
      });

      await clickButton(getButtonByText(container, 'Detalles'));
      await clickButton(getButtonByText(container, 'Sesiones'));
      await clickButton(getButtonByText(container, 'Temario'));
      await clickButton(getButtonByText(container, 'Publicación'));

      expect(scrolledSectionIds).toEqual(['detalles', 'sesiones', 'temario', 'publicacion']);
    } finally {
      if (originalScrollIntoViewDescriptor) {
        Object.defineProperty(
          HTMLElement.prototype,
          'scrollIntoView',
          originalScrollIntoViewDescriptor,
        );
      } else {
        delete (HTMLElement.prototype as { scrollIntoView?: Element['scrollIntoView'] }).scrollIntoView;
      }
      await cleanup();
    }
  });

  it('keeps the header free of draft-status chrome until publish succeeds', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      await waitForExpectation(() => {
        expect(text(container)).toContain('Crear curso');
        expect(text(container)).not.toContain('Estado: Borrador');
        expect(text(container)).not.toContain('Estado: Publicado');
      });

      await publishCourse(container);

      await waitForExpectation(() => {
        expect(upsertMock).toHaveBeenCalledTimes(1);
        expect(text(container)).toContain('Estado: Publicado');
        expect(text(container)).not.toContain('Estado: Borrador');
      });
    } finally {
      await cleanup();
    }
  });

  it('keeps duplicated session actions collapsed into one list-level duplicate control', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      await waitForExpectation(() => {
        expect(text(document.getElementById('sesiones'))).toContain('Sesiones');
        expect(countButtonsByText(document.getElementById('sesiones') ?? container, 'Duplicar')).toBe(0);
        expect(countButtonsByText(document.getElementById('sesiones') ?? container, 'Duplicar última sesión')).toBe(0);
        expect(countButtonsByText(document.getElementById('sesiones') ?? container, 'Borrar')).toBe(0);
        expect(countButtonsByText(document.getElementById('sesiones') ?? container, 'Añadir sesión')).toBe(1);
      });

      await clickButton(getButtonByText(document.getElementById('sesiones') ?? container, 'Añadir sesión'));

      await waitForExpectation(() => {
        const sessionsSection = document.getElementById('sesiones') ?? container;
        expect(countButtonsByText(sessionsSection, 'Duplicar')).toBe(0);
        expect(countButtonsByText(sessionsSection, 'Duplicar última sesión')).toBe(1);
        expect(countButtonsByText(sessionsSection, 'Borrar')).toBe(2);
      });
    } finally {
      await cleanup();
    }
  }, 15_000);

  it('keeps the technical publish payload hidden until an admin asks for it', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      await waitForExpectation(() => {
        expect(text(document.getElementById('publicacion'))).toContain('Revisar y publicar');
        expect(text(document.getElementById('publicacion'))).toContain('Resumen de publicación');
        expect(text(document.getElementById('publicacion'))).toContain('WhatsApp:');
        expect(text(document.getElementById('publicacion'))).not.toContain('CTA preview');
        expect(text(document.getElementById('publicacion'))).not.toContain('WhatsApp CTA:');
        expect(text(document.getElementById('publicacion'))).toContain(
          'Publica desde este resumen. Abre los datos técnicos solo si necesitas revisar exactamente lo que se enviará.',
        );
        expect(countLabelsByText(document.getElementById('publicacion') ?? container, 'Datos técnicos')).toBe(0);
        expect(getButtonByText(document.getElementById('publicacion') ?? container, 'Ver datos técnicos')).toBeTruthy();
      });

      await clickButton(getButtonByText(document.getElementById('publicacion') ?? container, 'Ver datos técnicos'));

      await waitForExpectation(() => {
        const publishSection = document.getElementById('publicacion') ?? container;
        expect(countLabelsByText(publishSection, 'Datos técnicos')).toBe(1);
        expect(getButtonByText(publishSection, 'Ocultar datos técnicos').getAttribute('aria-expanded')).toBe('true');
      });
    } finally {
      await cleanup();
    }
  });

  it('loads fractional server prices and writes decimal-comma edits as exact cents without draft-only fields', async () => {
    getMetadataMock.mockResolvedValue(buildMetadata({ price: 25.5 }));
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      const input = getInputByLabelText(container, 'Precio (USD)');
      expect(input.value).toBe('25.50');
      await changeInputValue(input, '40,99');
      expect(JSON.parse(window.localStorage.getItem('tdf-course-builder-draft') ?? '{}')).toMatchObject({ priceInput: '40,99', priceCents: 4099 });
      await publishCourse(container);
      await waitForExpectation(() => expect(upsertMock).toHaveBeenCalledTimes(1));
      expect(upsertMock.mock.calls[0]?.[0].priceCents).toBe(4099);
      expect(upsertMock.mock.calls[0]?.[0]).not.toHaveProperty('priceInput');
      expect(upsertMock.mock.calls[0]?.[0]).not.toHaveProperty('priceInputError');
      await waitForExpectation(() => expect(window.localStorage.getItem('tdf-course-builder-draft')).toBeNull());
      await act(async () => { await new Promise(resolve => setTimeout(resolve, 2100)); });
      expect(window.localStorage.getItem('tdf-course-builder-draft')).toBeNull();
      expect(text(container)).toContain('Estado: Publicado');
      await changeInputValue(input, '50,50');
      expect(text(container)).not.toContain('Estado: Publicado');
      expect(JSON.parse(window.localStorage.getItem('tdf-course-builder-draft') ?? '{}').priceCents).toBe(5050);
      expect(upsertMock).toHaveBeenCalledTimes(1);
    } finally { await cleanup(); }
  });

  it.each(['', '-1', '25.505', '1e2', '90071992547409.92', 'not-a-price'])('retains invalid draft text %s without turning it into a free course', async raw => {
    const container = document.createElement('div'); document.body.appendChild(container);
    let view = await renderPage(container);
    try {
      let input = getInputByLabelText(container, 'Precio (USD)');
      await changeInputValue(input, raw);
      expect(input.getAttribute('aria-invalid')).toBe('true');
      expect(document.getElementById(input.getAttribute('aria-describedby')!)?.textContent).toBeTruthy();
      expect(getButtonByText(container, 'Publicar curso').getAttribute('disabled')).not.toBeNull();
      const draft = JSON.parse(window.localStorage.getItem('tdf-course-builder-draft') ?? '{}') as Record<string, unknown>;
      expect(draft.priceInput).toBe(raw); expect(draft).not.toHaveProperty('priceCents');
      expect(upsertMock).not.toHaveBeenCalled();
      await view.cleanup(); document.body.appendChild(container); view = await renderPage(container);
      input = getInputByLabelText(container, 'Precio (USD)');
      expect(input.value).toBe(raw); expect(input.getAttribute('aria-invalid')).toBe('true');
      await changeInputValue(input, '0');
      await publishCourse(container);
      await waitForExpectation(() => expect(upsertMock).toHaveBeenCalledTimes(1));
      expect(upsertMock.mock.calls[0]?.[0].priceCents).toBe(0);
    } finally { await view.cleanup(); }
  });

  it.each([2550, Number.MAX_SAFE_INTEGER])('preserves exact legacy draft cents %s through hydration and publication', async cents => {
    window.localStorage.setItem('tdf-course-builder-draft', JSON.stringify({ title: 'Curso sintético', slug: 'curso-sintetico', priceCents: cents, currency: 'USD' }));
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      const input = getInputByLabelText(container, 'Precio (USD)');
      expect(input.value).toBe(cents === 2550 ? '25.50' : '90071992547409.91');
      expect(JSON.parse(window.localStorage.getItem('tdf-course-builder-draft') ?? '{}').priceCents).toBe(cents);
      expect(getMetadataMock).not.toHaveBeenCalled();
      await publishCourse(container);
      await waitForExpectation(() => expect(upsertMock).toHaveBeenCalledTimes(1));
      expect(upsertMock.mock.calls[0]?.[0].priceCents).toBe(cents);
    } finally { await cleanup(); }
  });

  it.each(['metadata', 'draft'] as const)('blocks an unsafe %s read until the operator explicitly corrects the price', async source => {
    if (source === 'metadata') getMetadataMock.mockResolvedValue(buildMetadata({ price: Number.MAX_SAFE_INTEGER / 100 }));
    else window.localStorage.setItem('tdf-course-builder-draft', JSON.stringify({ title: 'Curso sintético', slug: 'curso-sintetico', priceCents: Number.MAX_SAFE_INTEGER + 1, currency: 'USD' }));
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      const input = getInputByLabelText(container, 'Precio (USD)');
      expect(input.value).toBe(''); expect(input.getAttribute('aria-invalid')).toBe('true');
      expect(getButtonByText(container, 'Publicar curso').getAttribute('disabled')).not.toBeNull();
      expect(upsertMock).not.toHaveBeenCalled();
      await changeInputValue(input, '25,50');
      await publishCourse(container);
      await waitForExpectation(() => expect(upsertMock).toHaveBeenCalledTimes(1));
      expect(upsertMock.mock.calls[0]?.[0].priceCents).toBe(2550);
    } finally { await cleanup(); }
  });


  it('retains deliberately cleared optional fields and empty lists when restoring a draft', async () => {
    window.localStorage.setItem('tdf-course-builder-draft', JSON.stringify({ title: 'Curso sintético', slug: 'curso-sintetico', priceCents: 2550, currency: 'USD',
      subtitle: null, format: null, duration: null, sessionStartHour: null, sessionDurationHours: null,
      locationLabel: null, locationMapUrl: null, whatsappCtaUrl: null, landingUrl: null,
      instructorName: null, instructorBio: null, instructorAvatarUrl: null, daws: [], includes: [] }));
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      await publishCourse(container);
      await waitForExpectation(() => expect(upsertMock).toHaveBeenCalledTimes(1));
      expect(upsertMock.mock.calls[0]?.[0]).toMatchObject({ priceCents: 2550, subtitle: null, format: null, duration: null,
        sessionStartHour: null, sessionDurationHours: null, locationLabel: null, locationMapUrl: null, whatsappCtaUrl: null,
        instructorName: null, instructorBio: null, instructorAvatarUrl: null, daws: [], includes: [] });
    } finally { await cleanup(); }
  });

  it('keeps newer edits and their draft when a publication response arrives late', async () => {
    let finish!: (metadata: CourseMetadata) => void;
    upsertMock.mockImplementationOnce(() => new Promise(resolve => { finish = resolve; }));
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      const input = getInputByLabelText(container, 'Precio (USD)');
      await changeInputValue(input, '40,99');
      await publishCourse(container);
      await changeInputValue(input, '50,50');
      await act(async () => { finish(buildMetadata({ price: 40.99 })); await flushPromises(); });
      expect(input.value).toBe('50,50');
      expect(JSON.parse(window.localStorage.getItem('tdf-course-builder-draft') ?? '{}').priceCents).toBe(5050);
      expect(text(container)).not.toContain('Estado: Publicado');
      expect(upsertMock.mock.calls[0]?.[0].priceCents).toBe(4099);
    } finally { await cleanup(); }
  });


  it('does not clear a draft replaced by another editor while publishing', async () => {
    let finish!: (metadata: CourseMetadata) => void;
    upsertMock.mockImplementationOnce(() => new Promise(resolve => { finish = resolve; }));
    const container = document.createElement('div'); document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      await changeInputValue(getInputByLabelText(container, 'Precio (USD)'), '40,99');
      await publishCourse(container);
      const replacement = JSON.stringify({ title: 'Otro borrador', slug: 'otro-borrador', priceCents: 5050, priceInput: '50,50' });
      window.localStorage.setItem('tdf-course-builder-draft', replacement);
      await act(async () => { finish(buildMetadata({ price: 40.99 })); await flushPromises(); });
      expect(window.localStorage.getItem('tdf-course-builder-draft')).toBe(replacement);
      expect(upsertMock.mock.calls[0]?.[0].priceCents).toBe(4099);
    } finally { await cleanup(); }
  });

});
