import { jest } from '@jest/globals';
import { fireEvent, getByLabelText } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { MemoryRouter } from 'react-router-dom';
import type { RoomDTO } from '../api/types';
import type { ClassSessionDTO, StudentDTO, TeacherDTO, TrialSubject } from '../api/trials';

interface ClassSessionFilters {
  subjectId?: number;
  teacherId?: number;
  studentId?: number;
  from?: string;
  to?: string;
  status?: string;
}

const listSubjectsMock = jest.fn<() => Promise<TrialSubject[]>>();
const listTeachersMock = jest.fn<() => Promise<TeacherDTO[]>>();
const listRoomsMock = jest.fn<() => Promise<RoomDTO[]>>();
const listStudentsMock = jest.fn<() => Promise<StudentDTO[]>>();
const listClassSessionsMock = jest.fn<(params?: ClassSessionFilters) => Promise<ClassSessionDTO[]>>();
const createClassSessionMock = jest.fn<(payload: unknown) => Promise<unknown>>();
const updateClassSessionMock = jest.fn<(classId: number, payload: unknown) => Promise<ClassSessionDTO>>();
const attendClassSessionMock = jest.fn<(classId: number, payload: unknown) => Promise<unknown>>();
const createStudentMock = jest.fn<(payload: unknown, key: string) => Promise<StudentDTO>>();
const updateBookingMock = jest.fn<(bookingId: number, payload: unknown) => Promise<unknown>>();

jest.unstable_mockModule('../api/trials', () => ({
  Trials: {
    listSubjects: () => listSubjectsMock(),
    listTeachers: () => listTeachersMock(),
    listRequests: () => Promise.resolve([]),
    assignRequest: () => Promise.resolve({ requestId: 0, status: 'Assigned' }),
    scheduleRequest: () => Promise.resolve({ requestId: 0, status: 'Scheduled' }),
    listClassSessions: (params?: ClassSessionFilters) => listClassSessionsMock(params),
    createClassSession: (payload: unknown) => createClassSessionMock(payload),
    updateClassSession: (classId: number, payload: unknown) => updateClassSessionMock(classId, payload),
    attendClassSession: (classId: number, payload: unknown) => attendClassSessionMock(classId, payload),
    listStudents: () => listStudentsMock(),
    createStudent: (payload: unknown, key: string) => createStudentMock(payload, key),
  },
}));

jest.unstable_mockModule('../api/rooms', () => ({
  Rooms: {
    list: () => listRoomsMock(),
  },
}));

jest.unstable_mockModule('../api/bookings', () => ({
  Bookings: {
    update: (bookingId: number, payload: unknown) => updateBookingMock(bookingId, payload),
  },
}));

const { default: TrialLessonsPage } = await import('./TrialLessonsPage');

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

const renderPage = async (container: HTMLElement) => {
  const qc = new QueryClient({
    defaultOptions: { queries: { retry: false, gcTime: 0 } },
  });
  let root: Root | null = createRoot(container);

  await act(async () => {
    root?.render(
      <MemoryRouter>
        <QueryClientProvider client={qc}>
          <TrialLessonsPage />
        </QueryClientProvider>
      </MemoryRouter>,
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

const buttonText = (element: Element) => (element.textContent ?? '').replace(/\s+/g, ' ').trim();

const hasButton = (root: ParentNode, labelText: string) =>
  Array.from(root.querySelectorAll('button')).some((button) => buttonText(button) === labelText);

const hasExactText = (root: ParentNode, labelText: string) =>
  Array.from(root.querySelectorAll<HTMLElement>('*')).some((element) => buttonText(element) === labelText);

const clickButton = async (root: ParentNode, labelText: string) => {
  const button = Array.from(root.querySelectorAll<HTMLElement>('button')).find(
    (element) => buttonText(element) === labelText,
  );

  if (!(button instanceof HTMLElement)) {
    throw new Error(`Button not found: ${labelText}`);
  }

  await act(async () => {
    button.dispatchEvent(new MouseEvent('click', { bubbles: true }));
    await flushPromises();
    await flushPromises();
  });
};

const buildClassSession = (overrides: Partial<ClassSessionDTO> = {}): ClassSessionDTO => ({
  classSessionId: 301,
  teacherId: 7,
  teacherName: 'Ada Lovelace',
  subjectId: 1,
  subjectName: 'Produccion Musical',
  studentId: 11,
  studentName: 'Grace Hopper',
  startAt: '2030-01-02T15:00:00.000Z',
  endAt: '2030-01-02T15:45:00.000Z',
  status: 'programada',
  roomId: '1',
  roomName: 'Sala A',
  bookingId: null,
  notes: null,
  updatedAt: null,
  ...overrides,
});

const getRowByClassSessionId = (root: ParentNode, classSessionId: number) => {
  const row = root.querySelector<HTMLElement>(`[data-testid="trial-lesson-row-${classSessionId}"]`);
  if (!(row instanceof HTMLElement)) {
    throw new Error(`Row not found: ${classSessionId}`);
  }
  return row;
};

describe('TrialLessonsPage', () => {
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
    window.sessionStorage.clear();
    listSubjectsMock.mockReset();
    listTeachersMock.mockReset();
    listRoomsMock.mockReset();
    listStudentsMock.mockReset();
    listClassSessionsMock.mockReset();
    createClassSessionMock.mockReset();
    updateClassSessionMock.mockReset();
    attendClassSessionMock.mockReset();
    createStudentMock.mockReset();
    updateBookingMock.mockReset();

    listSubjectsMock.mockResolvedValue([
      { subjectId: 1, name: 'Produccion Musical', active: true, roomIds: ['1'] },
    ]);
    listTeachersMock.mockResolvedValue([
      { teacherId: 7, teacherName: 'Ada Lovelace', subjects: [{ subjectId: 1, name: 'Produccion Musical' }] },
    ]);
    listRoomsMock.mockResolvedValue([{ roomId: '1', rName: 'Sala A', rBookable: true }]);
    listStudentsMock.mockResolvedValue([{ studentId: 11, displayName: 'Grace Hopper', email: 'grace@example.com' }]);
    listClassSessionsMock.mockResolvedValue([]);
    createClassSessionMock.mockResolvedValue({ classSessionId: 301, consumedMinutes: 45 });
    updateClassSessionMock.mockResolvedValue(buildClassSession());
    attendClassSessionMock.mockResolvedValue({ classSessionId: 301, consumedMinutes: 45 });
    createStudentMock.mockResolvedValue({ studentId: 12, displayName: 'Katherine Johnson' });
    updateBookingMock.mockResolvedValue({});
  });

  it('retains the student request after failure and edits, blocks pending dismissal, and resets after success', async () => {
    let rejectPending!: (error: Error) => void;
    createStudentMock.mockImplementationOnce(() => new Promise((_resolve, reject) => { rejectPending = reject; }));
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);
    try {
      await clickButton(container, 'Nuevo alumno');
      await act(async () => {
        fireEvent.change(getByLabelText(document.body, 'Nombre completo'), { target: { value: 'Synthetic student' } });
        fireEvent.change(getByLabelText(document.body, 'Correo'), { target: { value: 'student@example.test' } });
      });
      await clickButton(document.body, 'Crear alumno');
      const key = createStudentMock.mock.calls[0]?.[1];
      expect(key).toMatch(/^[0-9a-f-]{36}$/);
      const cancel = Array.from(document.body.querySelectorAll('button')).find((button) => buttonText(button) === 'Cancelar');
      expect(cancel?.disabled).toBe(true);
      await act(async () => { fireEvent.keyDown(document.body.querySelector('[role="dialog"]')!, { key: 'Escape', code: 'Escape' }); });
      expect(document.body.querySelector('[role="dialog"]')).not.toBeNull();
      await act(async () => { rejectPending(new Error('Response lost')); await flushPromises(); });
      await act(async () => { fireEvent.change(getByLabelText(document.body, 'Nombre completo'), { target: { value: 'Edited student' } }); });
      await clickButton(document.body, 'Crear alumno');
      expect(createStudentMock.mock.calls[1]?.[1]).toBe(key);
      await clickButton(container, 'Nuevo alumno');
      await clickButton(document.body, 'Crear alumno');
      expect(createStudentMock.mock.calls[2]?.[1]).not.toBe(key);
    } finally {
      await cleanup();
    }
  });

  it.each(['getter', 'getItem', 'setItem'] as const)('keeps lesson filters usable when optional storage denies %s', async (operation) => {
    const descriptor = Object.getOwnPropertyDescriptor(window, 'localStorage')!;
    const deny = () => { throw new DOMException('Denied', 'SecurityError'); };
    const spy = operation === 'getter' ? undefined : jest.spyOn(Storage.prototype, operation).mockImplementation(deny);
    if (operation === 'getter') Object.defineProperty(window, 'localStorage', { configurable: true, get: deny });
    const container = document.createElement('div'); document.body.appendChild(container);
    let cleanup = async () => { container.remove(); };
    try {
      ({ cleanup } = await renderPage(container));
      await waitForExpectation(() => {
        expect(container.textContent).toContain('Trial lessons');
        expect(container.textContent).toContain('Nueva clase');
        expect(listClassSessionsMock).toHaveBeenCalledWith(expect.objectContaining({ from: expect.any(String), to: expect.any(String) }));
      });
      await waitForExpectation(() => expect(hasButton(container, 'Ajustar fechas')).toBe(true));
      await clickButton(container, 'Ajustar fechas');
      const from = container.querySelector<HTMLInputElement>('input[type="datetime-local"]')!;
      expect(from).not.toBeNull();
      const changed = '2020-01-02T10:30';
      await act(async () => { fireEvent.change(from, { target: { value: changed } }); });
      await waitForExpectation(() => expect(listClassSessionsMock).toHaveBeenLastCalledWith(expect.objectContaining({ from: new Date(changed).toISOString() })));
      expect(from.value).toBe(changed);
    } finally {
      await cleanup(); Object.defineProperty(window, 'localStorage', descriptor); spy?.mockRestore();
    }
  });

  it('replaces the empty export action with first-run guidance when there are no trial lessons', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      await waitForExpectation(() => {
        expect(listClassSessionsMock).toHaveBeenCalled();
        expect(container.querySelector('[data-testid="trial-lessons-empty-state"]')).not.toBeNull();
        expect(container.textContent).toContain('Primeros pasos');
        expect(container.textContent).toContain('Aún no hay clases de prueba en este rango.');
        expect(container.textContent).not.toContain('No hay clases de prueba para este filtro.');
        expect(hasButton(container, 'Exportar CSV')).toBe(false);
        expect(hasButton(container, 'Refrescar')).toBe(false);
        expect(hasButton(container, 'Nuevo alumno')).toBe(true);
        expect(hasButton(container, 'Nueva clase')).toBe(true);
        expect(hasButton(container, 'Ajustar fechas')).toBe(true);
        expect(hasButton(container, 'Últimos 7d / próximos 30d')).toBe(false);
        expect(hasButton(container, 'Próximas 12 semanas')).toBe(false);
        expect(hasButton(container, 'Restablecer filtros')).toBe(false);
        expect(hasButton(container, 'Filtrar por materia, profesor y estado')).toBe(false);
        expect(container.querySelectorAll('input[type="datetime-local"]')).toHaveLength(0);
      });

      await clickButton(container, 'Ajustar fechas');

      await waitForExpectation(() => {
        expect(hasButton(container, 'Ajustar fechas')).toBe(false);
        expect(hasButton(container, 'Últimos 7d / próximos 30d')).toBe(true);
        expect(hasButton(container, 'Próximas 12 semanas')).toBe(true);
        expect(hasButton(container, 'Restablecer filtros')).toBe(true);
        expect(hasButton(container, 'Filtrar por materia, profesor y estado')).toBe(true);
        expect(container.querySelectorAll('input[type="datetime-local"]')).toHaveLength(2);
      });
    } finally {
      await cleanup();
    }
  });

  it('keeps export available once there are trial lessons to download', async () => {
    listClassSessionsMock.mockResolvedValue([buildClassSession()]);

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      await waitForExpectation(() => {
        expect(container.querySelector('[data-testid="trial-lessons-empty-state"]')).toBeNull();
        expect(container.textContent).toContain('Grace Hopper');
        expect(container.textContent).toContain('Produccion Musical');
        expect(hasButton(container, 'Exportar CSV')).toBe(true);
        expect(hasButton(container, 'Refrescar')).toBe(true);
      });
    } finally {
      await cleanup();
    }
  });

  it('keeps subject, teacher, and status chips behind one explicit toggle until the admin asks for them', async () => {
    listSubjectsMock.mockResolvedValue([
      { subjectId: 1, name: 'Produccion Musical', active: true, roomIds: ['1'] },
      { subjectId: 2, name: 'Canto', active: true, roomIds: ['1'] },
    ]);
    listTeachersMock.mockResolvedValue([
      { teacherId: 7, teacherName: 'Ada Lovelace', subjects: [{ subjectId: 1, name: 'Produccion Musical' }] },
      { teacherId: 8, teacherName: 'Lin-Manuel Miranda', subjects: [{ subjectId: 2, name: 'Canto' }] },
    ]);
    listClassSessionsMock.mockResolvedValue([buildClassSession()]);

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      await waitForExpectation(() => {
        expect(hasButton(container, 'Filtrar por materia, profesor y estado')).toBe(true);
        expect(container.textContent).toContain(
          'Empieza por el rango de fechas. Abre filtros rápidos solo si necesitas acotar materia, profesor o estado.',
        );
        expect(hasExactText(container, 'Todas las materias')).toBe(false);
        expect(hasExactText(container, 'Todos los profesores')).toBe(false);
        expect(hasExactText(container, 'Todos los estados')).toBe(false);
        expect(hasExactText(container, 'Canto')).toBe(false);
        expect(hasExactText(container, 'Lin-Manuel Miranda')).toBe(false);
      });

      await clickButton(container, 'Filtrar por materia, profesor y estado');

      await waitForExpectation(() => {
        expect(hasButton(container, 'Ocultar filtros rápidos')).toBe(true);
        expect(container.textContent).not.toContain(
          'Empieza por el rango de fechas. Abre filtros rápidos solo si necesitas acotar materia, profesor o estado.',
        );
        expect(hasExactText(container, 'Todas las materias')).toBe(true);
        expect(hasExactText(container, 'Todos los profesores')).toBe(true);
        expect(hasExactText(container, 'Todos los estados')).toBe(true);
        expect(hasExactText(container, 'Canto')).toBe(true);
        expect(hasExactText(container, 'Lin-Manuel Miranda')).toBe(true);
      });
    } finally {
      await cleanup();
    }
  });

  it('hides the current quick-status action so each row only offers real state changes', async () => {
    listClassSessionsMock.mockResolvedValue([
      buildClassSession({ classSessionId: 401, status: 'realizada', studentName: 'Ada Sessions' }),
      buildClassSession({ classSessionId: 402, status: 'cancelada', studentName: 'Grace Hopper' }),
      buildClassSession({ classSessionId: 403, status: 'programada', studentName: 'Lin Manual' }),
    ]);

    const container = document.createElement('div');
    document.body.appendChild(container);
    const { cleanup } = await renderPage(container);

    try {
      await waitForExpectation(() => {
        const completedRow = getRowByClassSessionId(container, 401);
        const cancelledRow = getRowByClassSessionId(container, 402);
        const scheduledRow = getRowByClassSessionId(container, 403);

        expect(completedRow.textContent).toContain('Realizada');
        expect(hasButton(completedRow, 'Realizada')).toBe(false);
        expect(hasButton(completedRow, 'Cancelar')).toBe(true);

        expect(cancelledRow.textContent).toContain('Cancelada');
        expect(hasButton(cancelledRow, 'Cancelar')).toBe(false);
        expect(hasButton(cancelledRow, 'Realizada')).toBe(true);

        expect(scheduledRow.textContent).toContain('Programada');
        expect(hasButton(scheduledRow, 'Realizada')).toBe(true);
        expect(hasButton(scheduledRow, 'Cancelar')).toBe(true);
      });
    } finally {
      await cleanup();
    }
  });
});
