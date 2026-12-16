import { jest } from '@jest/globals';
import { cleanup, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';

const listMine = jest.fn(() => Promise.resolve([{
  requestId: 12, assignedTeacherId: 42, studentId: 31, studentName: 'Alumna de prueba', subjectId: 2,
  subjectName: 'Grabación', status: 'Assigned', preferred: [],
}]));
const empty = () => Promise.resolve([]);
jest.unstable_mockModule('../api/trials', () => ({ Trials: {
  listMyRequests: listMine, listTeachers: empty, listTeacherStudents: empty, listSubjects: empty,
  listAvailabilitySlots: empty, listTeacherClasses: empty,
} }));
jest.unstable_mockModule('../api/rooms', () => ({ Rooms: { list: empty } }));
jest.unstable_mockModule('../session/SessionContext', () => ({
  useSession: () => ({ session: { partyId: 42 } }),
}));
const { default: TeacherPortalPage } = await import('./TeacherPortalPage');
afterEach(cleanup);

it('opens the shared teacher link directly on assigned trials even before the first class', async () => {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  render(<MemoryRouter initialEntries={['/mi-profesor?tab=alumnos']}>
    <QueryClientProvider client={client}><TeacherPortalPage /></QueryClientProvider>
  </MemoryRouter>);
  expect(screen.getByRole('tab', { name: 'Alumnos' }).getAttribute('aria-selected')).toBe('true');
  expect(await screen.findByRole('button', { name: 'Alumna de prueba' })).toBeTruthy();
  expect(listMine).toHaveBeenCalled();
});

it('leaves out assigned trials while the API does not offer them', async () => {
  listMine.mockClear();
  listMine.mockRejectedValue(Object.assign(new Error('Not Found'), { status: 404 }));
  const client = new QueryClient();
  render(<MemoryRouter initialEntries={['/mi-profesor?tab=alumnos']}>
    <QueryClientProvider client={client}><TeacherPortalPage /></QueryClientProvider>
  </MemoryRouter>);
  await waitFor(() => expect(screen.queryByText('Solicitudes de prueba asignadas')).toBeNull());
  expect(listMine).toHaveBeenCalledTimes(1);
  expect(screen.queryByText('No pudimos cargar tus solicitudes.')).toBeNull();
  expect(screen.getByText('Alumnos de clases')).toBeTruthy();
  client.clear();
});
