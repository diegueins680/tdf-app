import { jest } from '@jest/globals';
import { render, screen } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';

const listMine = jest.fn(() => Promise.resolve([{
  requestId: 12, studentId: 31, studentName: 'Alumna de prueba', subjectId: 2,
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

it('opens the shared teacher link directly on assigned trials even before the first class', async () => {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  render(<MemoryRouter initialEntries={['/mi-profesor?tab=alumnos']}>
    <QueryClientProvider client={client}><TeacherPortalPage /></QueryClientProvider>
  </MemoryRouter>);
  expect(screen.getByRole('tab', { name: 'Alumnos' }).getAttribute('aria-selected')).toBe('true');
  expect(await screen.findByRole('button', { name: 'Alumna de prueba' })).toBeTruthy();
  expect(listMine).toHaveBeenCalled();
});
