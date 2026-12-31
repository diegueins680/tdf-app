import { jest } from '@jest/globals';
import { render, screen, fireEvent, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import type { MusicNode } from '../../api/musicNeighborhood';

const command = jest.fn<() => Promise<unknown>>();
const node = (partyId: number, displayName: string, following: boolean): MusicNode =>
  ({partyId, displayName, following, revision: 7, fit: 1, edge: true, mutual: 0, genre: true, listening: false, skill: false});
jest.unstable_mockModule('../../api/socialV2', () => ({ SocialV2: {
  neighborhood: async (_mode: string, center?: number) => center === 2
    ? {center: 'Luna', items: [node(3, 'Sol', command.mock.calls.length > 0)], preferences: null}
    : {center: 'Yo', items: [node(2, 'Luna', true)], preferences: null}, command,
} }));
const {default: MusicNeighborhood} = await import('./MusicNeighborhood');

test('explores with the keyboard and follows the selected musician', async () => {
  const client = new QueryClient({ defaultOptions: { queries: { gcTime: 0 }, mutations: { gcTime: 0 } } });
  command.mockResolvedValue({});
  const original = Object.getOwnPropertyDescriptor(crypto, 'randomUUID');
  Object.defineProperty(crypto, 'randomUUID', {configurable: true, value: () => 'synthetic-follow'});
  try {
    render(<QueryClientProvider client={client}><MusicNeighborhood actor={1}/></QueryClientProvider>);
    fireEvent.keyDown(await screen.findByRole('button', {name:'Luna'}), {key:'Enter'});
    fireEvent.click(screen.getByRole('button', {name:'Centrar el mapa aquí'}));
    fireEvent.keyDown(await screen.findByRole('button', {name:'Sol'}), {key:' '});
    fireEvent.click(screen.getByRole('button', {name:'Seguir perfil seleccionado'}));
    await waitFor(() => expect(command).toHaveBeenCalledWith(3,'follow',7,'synthetic-follow'));
    expect(await screen.findByRole('button', {name:'Siguiendo Sol'})).toBeDefined();
  } finally {
    client.clear();
    if (original) Object.defineProperty(crypto, 'randomUUID', original);
    else Reflect.deleteProperty(crypto,'randomUUID');
  }
});

test('says when a follow needs approval and when the request is already waiting', async () => {
  const {followLabel} = await import('../../api/musicNeighborhood');
  const open = node(4, 'Mar', false);
  expect(followLabel(open, 'Mar')).toBe('Seguir Mar');
  expect(followLabel({...open, private: true}, 'Mar')).toBe('Solicitar seguir a Mar');
  expect(followLabel({...open, private: true, followRequested: true}, 'Mar')).toBe('Solicitud enviada a Mar');
  expect(followLabel({...open, private: true, following: true}, 'Mar')).toBe('Siguiendo Mar');
});
