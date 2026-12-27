import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';
import type { JuryDesk, JuryInvite } from './contest';

const actApi = jest.fn((_path: string, _body: Record<string, unknown>) => Promise.resolve({ saved: true, token: 'tok-1', invite: 9 }));
jest.unstable_mockModule('../../api/client', () => ({ get: jest.fn(), post: actApi }));
const { InviteManager, JuryInvitation, PublicJury } = await import('./JuryInvitations');

afterEach(() => { cleanup(); actApi.mockClear(); });
type Act = (action: string, body: Record<string, unknown>, success: string) => Promise<unknown>;
const desk = (extra: Partial<JuryDesk> = {}): JuryDesk => ({ juror: false, complete: false, announced: false, finalists: null, size: 7,
  invitation: null, invites: null, jurors: null, preview: null, ...extra });
const invite = (extra: Partial<JuryInvite>): JuryInvite => ({ id: 1, name: 'Ana', handle: 'ana', createdAt: '2026-12-18T00:00:00Z', acceptedBy: null,
  acceptedName: null, acceptedAt: null, readyAt: null, declinedAt: null, revokedAt: null, withdrawnAt: null, seated: false, ...extra });
const invitation = (props: Partial<Parameters<typeof JuryInvitation>[0]>) => {
  const act = jest.fn<Act>(() => Promise.resolve());
  render(<MemoryRouter><JuryInvitation edition="batalla" token="abc" jury={desk()} signedIn busy={false} act={act} {...props} /></MemoryRouter>);
  return act;
};

it('asks a visitor with a personal link to sign in, keeping the link', () => {
  invitation({ signedIn: false });
  expect(screen.getByRole('link', { name: /Iniciar sesión/ }).getAttribute('href')).toBe('/login?redirect=%2Fconcursos%2Fbatalla%3Fjurado%3Dabc');
});

it('lets a signed-in person accept or decline the invitation', async () => {
  const act = invitation({});
  fireEvent.click(screen.getByRole('button', { name: 'Acepto ser jurado' }));
  await waitFor(() => expect(act).toHaveBeenCalledWith('jury-accept', { token: 'abc' }, 'Aceptaste la invitación.'));
  fireEvent.click(screen.getByRole('button', { name: 'No puedo esta vez' }));
  expect(act).toHaveBeenCalledWith('jury-decline', { token: 'abc' }, 'Gracias por avisarnos.');
});

it('guides an accepted person to the photo, then shows the seat or the waiting place', () => {
  invitation({ jury: desk({ invitation: { ready: false, seated: false, withdrawn: false, waiting: 0 } }) });
  expect(screen.getByRole('link', { name: 'agrega una foto' }).getAttribute('href')).toBe('/mi-artista');
  cleanup();
  invitation({ token: null, jury: desk({ invitation: { ready: true, seated: false, withdrawn: false, waiting: 1 } }) });
  expect(screen.getByText(/eres suplente 2/)).toBeTruthy();
  cleanup();
  invitation({ token: null, jury: desk({ invitation: { ready: true, seated: true, withdrawn: false, waiting: 0 } }) });
  expect(screen.getByText('Formas parte del jurado.')).toBeTruthy();
});

it('shows nothing without a link or an accepted invitation', () => {
  const { container } = render(<MemoryRouter><JuryInvitation edition="b" token={null} jury={desk()} signedIn busy={false} act={jest.fn<Act>()} /></MemoryRouter>);
  expect(container.textContent).toBe('');
});

it('publishes confirmed jurors with their photo', () => {
  render(<MemoryRouter><PublicJury size={7} jury={[{ artist: 5, name: 'Carla', photo: 'https://img.test/c.jpg', since: '2026-12-20T00:00:00Z' }]} /></MemoryRouter>);
  expect(screen.getByText('1 de 7 integrantes.')).toBeTruthy();
  expect(screen.getByRole('link', { name: 'Carla' }).getAttribute('href')).toBe('/fans/clubs/5');
});

it('creates a personal link once and lists each answer', async () => {
  const perform = jest.fn(async (work: () => Promise<unknown>) => { await work(); });
  render(<MemoryRouter><InviteManager edition="batalla" busy={false} perform={perform} act={jest.fn<Act>()} jury={desk({ invites: [
    invite({}), invite({ id: 2, name: 'Beto', handle: 'beto', acceptedBy: 8, acceptedName: 'Beto R', acceptedAt: '2026-12-19T00:00:00Z' }),
    invite({ id: 3, name: 'Caro', handle: 'caro', acceptedBy: 9, acceptedAt: '2026-12-19T00:00:00Z', readyAt: '2026-12-19T00:00:00Z', seated: true })] })} /></MemoryRouter>);
  expect(screen.getByText(/1 de 7 cupos/)).toBeTruthy();
  expect(screen.getByText('Aceptó, falta la foto')).toBeTruthy();
  expect(screen.getByText('En el jurado')).toBeTruthy();
  fireEvent.change(screen.getByLabelText('Nombre'), { target: { value: 'Dani' } });
  fireEvent.change(screen.getByLabelText('Instagram'), { target: { value: '@dani' } });
  fireEvent.click(screen.getByRole('button', { name: 'Crear enlace personal' }));
  await waitFor(() => expect(screen.getByRole('status').textContent).toContain('/concursos/batalla?jurado=tok-1'));
  expect(actApi).toHaveBeenCalledWith('/contests/batalla/jury-invite', { name: 'Dani', handle: '@dani' });
});
