/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { cleanup, render, screen, waitFor } from '@testing-library/react';

let session: { partyId: number } | null = { partyId: 7 };
const sellerStores = jest.fn<() => Promise<unknown[]>>();
const merchantInvitation = jest.fn<() => Promise<{ status: string }>>();
jest.unstable_mockModule('../session/SessionContext', () => ({ useSession: () => ({ session }) }));
jest.unstable_mockModule('../api/merch', () => ({ Merch: { sellerStores, merchantInvitation } }));
const { useMerchSellerAccess } = await import('./useMerchSellerAccess');

function Probe({ name }: { name: string }) {
  return <p>{name}:{useMerchSellerAccess() ? 'seller' : 'no'}</p>;
}
let client: QueryClient;
const mount = (probes = 1) => {
  client = new QueryClient();
  render(<QueryClientProvider client={client}>{Array.from({ length: probes }, (_value, index) => <Probe key={index} name={`p${index}`} />)}</QueryClientProvider>);
};
const settle = () => new Promise((resolve) => setTimeout(resolve, 30));

beforeEach(() => { session = { partyId: 7 }; sellerStores.mockReset(); merchantInvitation.mockReset(); });
afterEach(() => { cleanup(); client.clear(); });

describe('useMerchSellerAccess', () => {
  it('is true for an account with a store, without asking about invitations', async () => {
    sellerStores.mockResolvedValue([{ id: 'store-1' }]);
    mount();
    await screen.findByText('p0:seller');
    expect(merchantInvitation).not.toHaveBeenCalled();
  });

  it('is true for an invited account that has not opened its store yet', async () => {
    sellerStores.mockResolvedValue([]);
    merchantInvitation.mockResolvedValue({ status: 'redeemed' });
    mount();
    await screen.findByText('p0:seller');
  });

  it('asks once for an account with neither, however many places use it', async () => {
    sellerStores.mockResolvedValue([]);
    merchantInvitation.mockResolvedValue({ status: 'none' });
    mount(3);
    await waitFor(() => expect(merchantInvitation).toHaveBeenCalled());
    await settle();
    expect(screen.getByText('p2:no')).toBeTruthy();
    expect(sellerStores).toHaveBeenCalledTimes(1);
    expect(merchantInvitation).toHaveBeenCalledTimes(1);
  });

  it('stays silent and does not retry when the pilot is closed to the account', async () => {
    sellerStores.mockRejectedValue(Object.assign(new Error('Feature disabled'), { status: 404 }));
    merchantInvitation.mockRejectedValue(Object.assign(new Error('Forbidden'), { status: 403 }));
    mount(2);
    await waitFor(() => expect(merchantInvitation).toHaveBeenCalled());
    await settle();
    expect(screen.getByText('p0:no')).toBeTruthy();
    expect(sellerStores).toHaveBeenCalledTimes(1);
    expect(merchantInvitation).toHaveBeenCalledTimes(1);
  });

  it('asks nothing without a session', async () => {
    session = null;
    mount();
    await settle();
    expect(screen.getByText('p0:no')).toBeTruthy();
    expect(sellerStores).not.toHaveBeenCalled();
    expect(merchantInvitation).not.toHaveBeenCalled();
  });
});
