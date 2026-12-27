import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';
import type { ContestResult, JuryDesk, JuryFinalist, ResultRow } from './contest';

jest.unstable_mockModule('../../components/party-selector/PartySelector', () => ({
  UserSelector: ({ field }: { field: { label: string } }) => <p>{field.label}</p>,
}));
const { default: JuryPanel, ContestResultView } = await import('./Jury');

afterEach(cleanup);
type Act = (action: string, body: Record<string, unknown>, success: string) => Promise<unknown>;
const finalist = (entry: number, name: string, extra: Partial<JuryFinalist> = {}): JuryFinalist => ({
  entry, artist: entry + 10, name, song: `Canción ${entry}`, media: `m${entry}`, media_type: 'audio/mpeg', links: [], conflict: false, mine: null, ...extra });
const row = (entry: number, name: string, position: number, final: number): ResultRow => ({
  entry, artist: entry + 10, name, fanScore: 100, juryScore: 50, final, members: 2, position });
const jury = (extra: Partial<JuryDesk> = {}): JuryDesk => ({ juror: true, complete: false, announced: false, size: 7, invitation: null, invites: null,
  finalists: [finalist(1, 'Banda Uno'), finalist(2, 'Banda Dos', { conflict: true })], jurors: null, preview: null, ...extra });
const view = (props: Partial<Parameters<typeof JuryPanel>[0]> = {}) => {
  const act = jest.fn<Act>(() => Promise.resolve());
  render(<MemoryRouter><JuryPanel jury={jury()} staff={false} director={false} busy={false} act={act} {...props} /></MemoryRouter>);
  return act;
};

it('lets a juror mark a finalist and only abstain from their own band', async () => {
  const act = view();
  const forms = screen.getAllByRole('article');
  expect(forms[1]?.textContent).toContain('solo puedes abstenerte');
  expect(forms[1]?.querySelector('input[name=score]')).toBeNull();
  fireEvent.change(forms[0]!.querySelector<HTMLInputElement>('input[name=score]')!, { target: { value: '87' } });
  fireEvent.click(screen.getByRole('button', { name: 'Guardar nota' }));
  await waitFor(() => expect(act).toHaveBeenCalledWith('jury-mark', { entry: 1, score: 87, note: '' }, 'Guardaste tu nota para Banda Uno.'));
  fireEvent.change(forms[1]!.querySelector('textarea')!, { target: { value: 'Toco en esta banda.' } });
  fireEvent.click(screen.getByRole('button', { name: 'Registrar abstención' }));
  await waitFor(() => expect(act).toHaveBeenCalledWith('jury-mark', { entry: 2, abstain: true, note: 'Toco en esta banda.' }, 'Registraste tu abstención para Banda Dos.'));
});

it('locks marks once the jury is complete and shows staff the progress', () => {
  view({ staff: true, jury: jury({ complete: true, finalists: [finalist(1, 'Banda Uno', { mine: { score: 70, abstained: false, note: '' } })],
    jurors: [{ party: 5, name: 'Carlos', marked: 1 }] }) });
  expect(screen.queryByRole('button', { name: 'Guardar nota' })).toBeNull();
  expect(screen.getByText('Tu nota: 70')).toBeTruthy();
  expect(screen.getByText(/Carlos: 1 de 1 finalistas/)).toBeTruthy();
  expect(screen.queryByText('Agregar al jurado')).toBeNull();
});

it('lets the director appoint jurors before anyone marks', () => {
  view({ staff: true, director: true, jury: jury({ juror: false, jurors: [{ party: 5, name: 'Carlos', marked: 0 }] }) });
  expect(screen.getByText('Agregar al jurado')).toBeTruthy();
  expect(screen.getByRole('button', { name: 'Quitar' })).toBeTruthy();
});

it('asks the director for a reason when the top place is tied', async () => {
  const act = view({ staff: true, director: true, jury: jury({ juror: false, complete: true, jurors: [],
    preview: [row(1, 'Banda Uno', 1, 80), row(2, 'Banda Dos', 1, 80), row(3, 'Banda Tres', 3, 40)] }) });
  const announce = screen.getByRole<HTMLButtonElement>('button', { name: /Anunciar ganador/ });
  expect(announce.disabled).toBe(true);
  fireEvent.click(screen.getByLabelText('Banda Dos'));
  fireEvent.change(screen.getByLabelText('Decisión motivada'), { target: { value: 'Mejor propuesta de sesión en vivo.' } });
  fireEvent.click(announce);
  await waitFor(() => expect(act).toHaveBeenCalledWith('result-announce', { winner: 2, reason: 'Mejor propuesta de sesión en vivo.' },
    'Anunciaste a Banda Dos como ganador.'));
});

it('follows the preview when exclusions change its leader', async () => {
  const act = jest.fn<Act>(() => Promise.resolve());
  const desk = (preview: ResultRow[]) => <MemoryRouter><JuryPanel staff director busy={false} act={act}
    jury={jury({ juror: false, complete: true, jurors: [], preview })} /></MemoryRouter>;
  const { rerender } = render(desk([row(1, 'Banda Uno', 1, 80), row(2, 'Banda Dos', 1, 80)]));
  fireEvent.click(screen.getByLabelText('Banda Uno'));
  rerender(desk([row(2, 'Banda Dos', 1, 80), row(1, 'Banda Uno', 2, 70)]));
  fireEvent.click(screen.getByRole('button', { name: 'Anunciar ganador: Banda Dos' }));
  await waitFor(() => expect(act).toHaveBeenCalledWith('result-announce', { winner: 2, reason: '' }, 'Anunciaste a Banda Dos como ganador.'));
  rerender(desk([row(1, 'Banda Uno', 1, 90), row(2, 'Banda Dos', 2, 80)]));
  expect(screen.getByRole('button', { name: 'Anunciar ganador: Banda Uno' })).toBeTruthy();
});

it('publishes the frozen table and any prize that passed down', () => {
  const result: ContestResult = { winner: 2, name: 'Banda Dos', reason: 'No puede viajar.', tied: [1],
    rows: [row(1, 'Banda Uno', 1, 85), row(2, 'Banda Dos', 2, 59)], passed: [{ entry: 1, reason: 'No puede viajar.' }], announcedAt: '2027-02-11T15:00:00Z' };
  render(<MemoryRouter><ContestResultView result={result} /></MemoryRouter>);
  expect(screen.getByRole('heading', { name: 'Ganador: Banda Dos' })).toBeTruthy();
  expect(screen.getByText(/pasó de Banda Uno/).textContent).toContain('No puede viajar.');
  expect(screen.getAllByRole('row')[2]?.textContent).toContain('Ganador');
});
