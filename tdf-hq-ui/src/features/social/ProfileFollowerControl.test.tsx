import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';

const state = (followedBy: boolean, revision: number) => ({
  partyId: 9, revision, following: false, requested: false, incoming: false, connected: false,
  blocked: false, muted: false, dismissed: false, followedBy,
});
const relationship = jest.fn<(partyId: number) => Promise<unknown>>();
const command = jest.fn<(...args: unknown[]) => Promise<unknown>>();
jest.unstable_mockModule('../../api/socialV2', () => ({ SocialV2: { relationship, command } }));
jest.unstable_mockModule('../../session/SessionContext', () => ({ useSession: () => ({ session: { partyId: 1 } }) }));
const { default: ProfileFollowerControl } = await import('./ProfileFollowerControl');

function show(partyId = 9) {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  render(<QueryClientProvider client={client}>
    <ProfileFollowerControl partyId={partyId} displayName="Seguidora antigua" />
  </QueryClientProvider>);
}

afterEach(() => { cleanup(); relationship.mockReset(); command.mockReset(); });

it('removes a follower from the follower profile, with the revision that was read', async () => {
  relationship.mockResolvedValueOnce(state(true, 7)).mockResolvedValue(state(false, 8));
  command.mockResolvedValue(state(false, 8));
  show();
  fireEvent.click(await screen.findByRole('button', { name: 'Quitar seguidor: Seguidora antigua' }));
  await waitFor(() => expect(command).toHaveBeenCalledWith(9, 'remove', 7, expect.any(String)));
  await waitFor(() => expect(screen.queryByRole('button', { name: /Quitar seguidor/ })).toBeNull());
});

it('shows nothing for someone who does not follow the account', async () => {
  relationship.mockResolvedValue(state(false, 3));
  show();
  await waitFor(() => expect(relationship).toHaveBeenCalledWith(9));
  expect(screen.queryByRole('button', { name: /Quitar seguidor/ })).toBeNull();
});

it('shows nothing where the newer graph is off, and does not ask about the own profile', async () => {
  relationship.mockRejectedValue(Object.assign(new Error('Not found'), { status: 404 }));
  show();
  await waitFor(() => expect(relationship).toHaveBeenCalled());
  expect(screen.queryByRole('button', { name: /Quitar seguidor/ })).toBeNull();
  cleanup(); relationship.mockClear();
  show(1);
  await new Promise((done) => setTimeout(done, 20));
  expect(relationship).not.toHaveBeenCalled();
});
