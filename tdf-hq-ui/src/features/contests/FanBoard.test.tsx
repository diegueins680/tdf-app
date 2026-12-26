import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';
import FanBoard from './FanBoard';

afterEach(cleanup);
const board = { provisional: true, opensAt: '2027-02-03T05:00:00Z', closesAt: '2027-02-08T05:00:00Z', rows: [
  { entry: 1, artist: 11, name: 'Banda Uno', points: 16, supporters: 1, members: 1, fanScore: 100 },
  { entry: 2, artist: 12, name: 'Banda Dos', points: 11, supporters: 2, members: 2, fanScore: 68.75 }] };
const mine = [{ entry: 1, member: true, reacted: 6, commented: 1, points: 12 }, { entry: 2, member: false, reacted: 0, commented: 0, points: 0 }];
const view = (props: Partial<Parameters<typeof FanBoard>[0]> = {}) => render(<MemoryRouter>
  <FanBoard board={board} fans={{ mine, supporters: null, excluded: null }} staff={false} busy={false} act={jest.fn(() => Promise.resolve())} {...props} />
</MemoryRouter>);

it('shows the provisional public table with each finalist’s club and the visitor’s own support', () => {
  view();
  expect(screen.getByText(/Tabla provisional/)).toBeTruthy();
  const rows = screen.getAllByRole('row');
  expect(rows[1]?.textContent).toContain('Banda Uno');
  expect(rows[2]?.textContent).toContain('68,75');
  expect(screen.getByRole('link', { name: 'Banda Uno' }).getAttribute('href')).toBe('/fans/clubs/11');
  expect(screen.getByText(/Tu apoyo: 12 puntos/).textContent).toContain('5 reacciones');
  expect(screen.queryByText(/Revisar apoyos/)).toBeNull();
});

it('lets staff exclude a supporter only with a reason', async () => {
  const act = jest.fn((_a: string, _b: Record<string, unknown>, _c: string) => Promise.resolve());
  view({ staff: true, act, fans: { mine: [], excluded: [{ entry: 2, fan: 9, name: 'Ana' }],
    supporters: [{ entry: 1, fan: 7, name: 'Luis', member: true, reacted: 1, commented: 0, points: 6 }] } });
  const exclude = screen.getByRole<HTMLButtonElement>('button', { name: 'Excluir' });
  expect(exclude.disabled).toBe(true);
  fireEvent.change(screen.getByLabelText('Motivo'), { target: { value: 'Cuenta duplicada con #8' } });
  fireEvent.click(exclude);
  await waitFor(() => expect(act).toHaveBeenCalledWith('fan-exclude', { entry: 1, fan: 7, reason: 'Cuenta duplicada con #8' }, 'Excluiste a Luis.'));
  expect(screen.getByRole('button', { name: 'Restaurar' })).toBeTruthy();
});

it('says when the fan competition is closed or has no finalists yet', () => {
  view({ board: { ...board, provisional: false, rows: [] } });
  expect(screen.getByText(/competencia de fans cerró/)).toBeTruthy();
  expect(screen.getByText(/Pronto anunciaremos/)).toBeTruthy();
});
