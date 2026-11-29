import { jest } from '@jest/globals';
import { fireEvent } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import type { TeacherDTO, TrialQueueItem } from '../api/trials';

const listRequestsMock = jest.fn<(params?: { status?: string }) => Promise<TrialQueueItem[]>>();
const listTeachersMock = jest.fn<() => Promise<TeacherDTO[]>>();
const assignRequestMock = jest.fn<(requestId: number, payload: { teacherId: number }) => Promise<unknown>>();
const scheduleRequestMock = jest.fn<(payload: unknown) => Promise<unknown>>();

jest.unstable_mockModule('../api/trials', () => ({
  Trials: {
    listRequests: (params?: { status?: string }) => listRequestsMock(params),
    listTeachers: () => listTeachersMock(),
    assignRequest: (requestId: number, payload: { teacherId: number }) => assignRequestMock(requestId, payload),
    scheduleRequest: (payload: unknown) => scheduleRequestMock(payload),
  },
}));

jest.unstable_mockModule('../api/rooms', () => ({
  Rooms: {
    list: () => Promise.resolve([
      { roomId: '3', rName: 'Sala A', rBookable: true },
      { roomId: '4', rName: 'Bodega', rBookable: false },
    ]),
  },
}));

const { default: TrialRequestQueue } = await import('./TrialRequestQueue');

const flush = async () => {
  for (let index = 0; index < 4; index += 1) {
    await act(async () => {
      await new Promise<void>((resolve) => setTimeout(resolve, 0));
    });
  }
};

const request: TrialQueueItem = {
  requestId: 7,
  studentId: 31,
  studentName: 'Ana Pérez',
  subjectId: 2,
  subjectName: 'Guitarra',
  status: 'Requested',
  preferred: [{ startAt: '2026-12-01T15:00:00Z', endAt: '2026-12-01T16:00:00Z' }],
  notes: 'Prefiere la tarde',
};

describe('TrialRequestQueue', () => {
  let container: HTMLElement;
  let root: Root;

  const render = async () => {
    const qc = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } });
    await act(async () => {
      root.render(
        <QueryClientProvider client={qc}>
          <TrialRequestQueue />
        </QueryClientProvider>,
      );
    });
    await flush();
  };

  beforeEach(() => {
    jest.clearAllMocks();
    container = document.createElement('div');
    document.body.appendChild(container);
    root = createRoot(container);
    listTeachersMock.mockResolvedValue([
      { teacherId: 5, teacherName: 'Luis', subjects: [{ subjectId: 2, name: 'Guitarra' }] },
      { teacherId: 6, teacherName: 'Marta', subjects: [{ subjectId: 9, name: 'Piano' }] },
    ]);
    assignRequestMock.mockResolvedValue({ requestId: 7, status: 'Assigned' });
    scheduleRequestMock.mockResolvedValue({ requestId: 7, status: 'Scheduled' });
  });

  afterEach(async () => {
    await act(async () => {
      root.unmount();
    });
    container.remove();
  });

  it('shows nothing when no request is waiting', async () => {
    listRequestsMock.mockResolvedValue([]);
    await render();
    expect(container.querySelector('[data-testid="trial-request-queue"]')).toBeNull();
    expect(listRequestsMock.mock.calls.map(([params]) => params?.status).sort()).toEqual(['assigned', 'requested']);
  });

  it('lists a saved request and assigns a teacher of its subject', async () => {
    listRequestsMock.mockImplementation((params) => Promise.resolve(params?.status === 'requested' ? [request] : []));
    await render();
    const row = container.querySelector('[data-testid="trial-request-row-7"]');
    expect(row?.textContent).toContain('Ana Pérez');
    expect(row?.textContent).toContain('Guitarra');
    expect(row?.textContent).toContain('Prefiere la tarde');
    const select = row?.querySelector('select');
    expect(Array.from(select?.querySelectorAll('option') ?? []).map((option) => option.textContent)).toEqual(['Elige un profesor', 'Luis']);
    const button = Array.from(row?.querySelectorAll('button') ?? []).find((element) => element.textContent === 'Asignar profesor');
    expect(button?.hasAttribute('disabled')).toBe(true);
    await act(async () => {
      fireEvent.change(select!, { target: { value: '5' } });
    });
    await act(async () => {
      fireEvent.click(button!);
    });
    await flush();
    expect(assignRequestMock).toHaveBeenCalledWith(7, { teacherId: 5 });
  });

  it('schedules the request in a preferred slot and a bookable room', async () => {
    listRequestsMock.mockImplementation((params) => Promise.resolve(params?.status === 'requested' ? [request] : []));
    await render();
    const row = container.querySelector('[data-testid="trial-request-row-7"]');
    const [teacherSelect, , roomSelect] = Array.from(row?.querySelectorAll('select') ?? []);
    expect(Array.from(roomSelect?.querySelectorAll('option') ?? []).map((option) => option.textContent)).toEqual(['Elige una sala', 'Sala A']);
    const button = Array.from(row?.querySelectorAll('button') ?? []).find((element) => element.textContent === 'Agendar clase');
    expect(button?.hasAttribute('disabled')).toBe(true);
    await act(async () => {
      fireEvent.change(teacherSelect!, { target: { value: '5' } });
      fireEvent.change(roomSelect!, { target: { value: '3' } });
    });
    await act(async () => {
      fireEvent.click(button!);
    });
    await flush();
    expect(scheduleRequestMock).toHaveBeenCalledWith({
      requestId: 7,
      teacherId: 5,
      roomId: 3,
      startAt: '2026-12-01T15:00:00Z',
      endAt: '2026-12-01T16:00:00Z',
    });
  });

  it('offers a retry when the list cannot be loaded', async () => {
    listRequestsMock.mockRejectedValue(new Error('403'));
    await render();
    expect(container.textContent).toContain('No pudimos cargar las solicitudes de clase de prueba.');
  });
});
