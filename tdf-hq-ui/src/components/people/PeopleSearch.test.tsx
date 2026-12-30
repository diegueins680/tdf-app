import { jest } from '@jest/globals';
import { render, screen, fireEvent, waitFor, cleanup, configure } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';
import type { PartySelectorPage, PartySelectorSearchParams } from '../../api/partySelector';
import type { PartyFollowDTO } from '../../api/types';

// MUI cold rendering on the shared development host can exceed the 1s default.
configure({ asyncUtilTimeout: 5000 });
jest.setTimeout(15000);

let session: { partyId: number } | null = { partyId: 7 };
const search = jest.fn<(params: PartySelectorSearchParams) => Promise<PartySelectorPage>>();
const listFriends = jest.fn<() => Promise<PartyFollowDTO[]>>();
const addFriend = jest.fn<(partyId: number) => Promise<PartyFollowDTO[]>>();

jest.unstable_mockModule('../../api/partySelector', () => ({ searchPartiesForSelector: search }));
jest.unstable_mockModule('../../api/social', () => ({ SocialAPI: { listFriends, addFriend } }));
jest.unstable_mockModule('../../session/SessionContext', () => ({ useSession: () => ({ session }) }));

const { PeopleSearchResults } = await import('./PeopleSearch');
const { default: PeopleSearchButton } = await import('./PeopleSearchButton');

const person = (partyId: number, displayName: string) => ({
  partyId, displayName, partyType: 'person' as const, username: null, avatarUrl: null,
  secondaryLabel: null, accountStatus: 'active' as const,
});
const friendship = (follower: number, following: number): PartyFollowDTO => ({
  pfFollowerId: follower, pfFollowingId: following, pfViaNfc: false, pfStartedAt: '2026-12-26',
});

function show(ui: React.ReactNode) {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false }, mutations: { retry: false } } });
  return render(<QueryClientProvider client={client}><MemoryRouter>{ui}</MemoryRouter></QueryClientProvider>);
}

beforeEach(() => {
  session = { partyId: 7 };
  jest.clearAllMocks();
  search.mockResolvedValue({ items: [person(4, 'Ana Existente')], nextCursor: null });
  listFriends.mockResolvedValue([]);
  addFriend.mockResolvedValue([friendship(7, 4)]);
});
afterEach(cleanup);

it('offers the header entry only to a signed-in person and asks nothing until it is used', () => {
  session = null;
  show(<PeopleSearchButton />);
  expect(screen.queryByRole('button', { name: 'Buscar personas' })).toBeNull();
  cleanup();
  session = { partyId: 7 };
  show(<PeopleSearchButton />);
  expect(screen.getByRole('button', { name: 'Buscar personas' })).toBeTruthy();
  expect(search).not.toHaveBeenCalled();
  expect(listFriends).not.toHaveBeenCalled();
});

it('finds an account by name from the header and adds it as a friend', async () => {
  show(<PeopleSearchButton />);
  fireEvent.click(screen.getByRole('button', { name: 'Buscar personas' }));
  const field = await screen.findByLabelText('Nombre de la persona');
  expect(screen.getByText('Escribe al menos dos letras del nombre.')).toBeTruthy();
  fireEvent.change(field, { target: { value: 'a' } });
  expect(search).not.toHaveBeenCalled();
  fireEvent.change(field, { target: { value: '  ana   exis ' } });

  const profile = await screen.findByRole('link', { name: 'Ver perfil de Ana Existente' });
  expect(profile.getAttribute('href')).toBe('/perfil/4');
  expect(search).toHaveBeenCalledTimes(1);
  expect(search.mock.calls[0]?.[0]).toMatchObject({
    query: 'ana exis', context: 'social_connection', kind: 'person', accountOnly: true,
  });

  fireEvent.click(screen.getByRole('button', { name: 'Agregar a Ana Existente como amigo' }));
  await screen.findByText('Ya son amigos');
  expect(addFriend).toHaveBeenCalledWith(4);
  expect(screen.queryByRole('button', { name: 'Agregar a Ana Existente como amigo' })).toBeNull();
});

it('shows an existing friendship instead of the add action and never lists the viewer', async () => {
  search.mockResolvedValue({ items: [person(7, 'Yo Misma'), person(4, 'Ana Existente')], nextCursor: null });
  listFriends.mockResolvedValue([friendship(7, 4)]);
  show(<PeopleSearchResults viewerPartyId={7} query="ana" announceEmpty />);
  await screen.findByText('Ya son amigos');
  expect(screen.queryByText('Yo Misma')).toBeNull();
  expect(screen.queryByRole('button', { name: /Agregar a/ })).toBeNull();
});

it('explains a refused friendship next to the person and keeps the action available', async () => {
  addFriend.mockRejectedValue(new Error('Esta accion de amistad ya no esta disponible.'));
  show(<PeopleSearchResults viewerPartyId={7} query="ana" announceEmpty />);
  fireEvent.click(await screen.findByRole('button', { name: 'Agregar a Ana Existente como amigo' }));
  expect((await screen.findByRole('alert')).textContent).toContain('Esta accion de amistad ya no esta disponible.');
  expect(screen.getByRole('button', { name: 'Agregar a Ana Existente como amigo' })).toBeTruthy();
});

it('says when nobody matches in the dialog and stays silent inside another page', async () => {
  search.mockResolvedValue({ items: [], nextCursor: null });
  show(<PeopleSearchResults viewerPartyId={7} query="zz" announceEmpty />);
  await screen.findByText('No encontramos personas con ese nombre.');
  cleanup();
  const embedded = show(<PeopleSearchResults viewerPartyId={7} query="zz" heading="Personas en TDF" />);
  await waitFor(() => expect(search).toHaveBeenCalledTimes(2));
  await waitFor(() => expect(embedded.container.textContent).toBe(''));
});

it('requests nothing for a signed-out visitor or a text that is too short', () => {
  show(<PeopleSearchResults viewerPartyId={7} query="a" announceEmpty />);
  show(<PeopleSearchResults viewerPartyId={null} query="ana" announceEmpty />);
  expect(search).not.toHaveBeenCalled();
});

it('keeps a failed search out of the way inside another page and offers a retry in the dialog', async () => {
  search.mockRejectedValue(new Error('Demasiadas búsquedas por hoy.'));
  const embedded = show(<PeopleSearchResults viewerPartyId={7} query="ana" heading="Personas en TDF" />);
  await waitFor(() => expect(search).toHaveBeenCalledTimes(1));
  await waitFor(() => expect(embedded.container.textContent).toBe(''));
  cleanup();
  show(<PeopleSearchResults viewerPartyId={7} query="ana" announceEmpty />);
  expect((await screen.findByRole('alert')).textContent).toContain('Demasiadas búsquedas por hoy.');
  search.mockResolvedValue({ items: [person(4, 'Ana Existente')], nextCursor: null });
  fireEvent.click(screen.getByRole('button', { name: 'Reintentar' }));
  await screen.findByRole('link', { name: 'Ver perfil de Ana Existente' });
});

it('treats a reply in another shape as a failed search and never breaks the page around it', async () => {
  search.mockResolvedValue([] as unknown as PartySelectorPage);
  listFriends.mockResolvedValue({} as unknown as PartyFollowDTO[]);
  const { container } = show(<><p>Resultados de la página</p><PeopleSearchResults viewerPartyId={7} query="music" heading="Personas en TDF" /></>);
  await waitFor(() => expect(search).toHaveBeenCalledTimes(1));
  await waitFor(() => expect(container.querySelector('[role="status"]')).toBeNull());
  expect(screen.getByText('Resultados de la página')).toBeTruthy();
  expect(screen.queryByText('Personas en TDF')).toBeNull();
  cleanup();

  show(<PeopleSearchResults viewerPartyId={7} query="music" announceEmpty />);
  expect(await screen.findByText('No pudimos buscar personas. Inténtalo otra vez.')).toBeTruthy();
  cleanup();

  search.mockResolvedValue({ items: [person(4, 'Ana Existente'), null, { partyId: 'x' }], nextCursor: 'later' } as unknown as PartySelectorPage);
  show(<PeopleSearchResults viewerPartyId={7} query="ana" />);
  expect(await screen.findByRole('link', { name: 'Ver perfil de Ana Existente' })).toBeTruthy();
  expect(screen.getAllByRole('listitem')).toHaveLength(1);
  expect(screen.getByRole('button', { name: 'Agregar a Ana Existente como amigo' })).toBeTruthy();
  expect(screen.queryByRole('button', { name: 'Ver más personas' })).toBeNull();
});

it('loads the next page so people who share a name can all be reached', async () => {
  search.mockImplementation(async ({ cursor }) => (cursor === 8
    ? { items: [person(12, 'Ana Existente')], nextCursor: null }
    : { items: [person(4, 'Ana Existente')], nextCursor: 8 }));
  show(<PeopleSearchResults viewerPartyId={7} query="ana" announceEmpty />);
  fireEvent.click(await screen.findByRole('button', { name: 'Ver más personas' }));
  await waitFor(() => expect(screen.getAllByRole('link', { name: 'Ver perfil de Ana Existente' })).toHaveLength(2));
  expect(search.mock.calls.map(([params]) => params.cursor)).toEqual([undefined, 8]);
  expect(screen.getAllByRole('link').map((link) => link.getAttribute('href'))).toEqual(['/perfil/4', '/perfil/12']);
  expect(screen.queryByRole('button', { name: 'Ver más personas' })).toBeNull();
});

it('keeps the people already listed when the next page fails', async () => {
  search.mockImplementation(async ({ cursor }) => {
    if (cursor === 8) throw new Error('Sin conexión.');
    return { items: [person(4, 'Ana Existente')], nextCursor: 8 };
  });
  show(<PeopleSearchResults viewerPartyId={7} query="ana" heading="Personas en TDF" />);
  fireEvent.click(await screen.findByRole('button', { name: 'Ver más personas' }));
  expect((await screen.findByRole('alert')).textContent).toContain('Sin conexión.');
  expect(screen.getByRole('link', { name: 'Ver perfil de Ana Existente' })).toBeTruthy();
  expect(screen.getByRole('button', { name: 'Ver más personas' })).toBeTruthy();
});
