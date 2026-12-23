/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';
import { ApiError } from '../../api/client';
import type { IncentiveCampaign, IncentiveRedemption, IncentiveSummary, MyIncentive } from '../../api/eventIncentive';

const getCampaignMock = jest.fn<(eventId: number) => Promise<IncentiveCampaign | null>>();
const claimMock = jest.fn<(eventId: number) => Promise<MyIncentive>>();
const sendEmailCodeMock = jest.fn<(eventId: number) => Promise<void>>();
const confirmEmailCodeMock = jest.fn<(eventId: number, code: string) => Promise<MyIncentive>>();
const redeemMock = jest.fn<(eventId: number, code: string) => Promise<IncentiveRedemption>>();
const getSummaryMock = jest.fn<(eventId: number) => Promise<IncentiveSummary>>();
const followMock = jest.fn<(artistId: number) => Promise<unknown>>();

jest.unstable_mockModule('../../api/eventIncentive', () => ({
  EventIncentiveAPI: {
    getCampaign: (eventId: number) => getCampaignMock(eventId),
    claim: (eventId: number) => claimMock(eventId),
    sendEmailCode: (eventId: number) => sendEmailCodeMock(eventId),
    confirmEmailCode: (eventId: number, code: string) => confirmEmailCodeMock(eventId, code),
    redeem: (eventId: number, code: string) => redeemMock(eventId, code),
    getSummary: (eventId: number) => getSummaryMock(eventId),
  },
  incentiveErrorCode: (message: string) => /(incentive_[a-z_]+):/.exec(message)?.[1] ?? null,
  incentiveCampaignQueryKey: (eventId: number) => ['event-incentive-campaign', eventId],
  incentiveMineQueryKey: (eventId: number, account: string) => ['event-incentive-mine', eventId, account],
  incentiveSummaryQueryKey: (eventId: number) => ['event-incentive-summary', eventId],
}));
jest.unstable_mockModule('../../api/fans', () => ({
  Fans: { follow: (artistId: number) => followMock(artistId) },
}));
jest.unstable_mockModule('../TicketCodeQR', () => ({
  default: ({ code }: { code: string }) => <div data-testid="voucher-qr">{code}</div>,
}));

const { default: EventIncentiveSection } = await import('./EventIncentiveSection');

const campaign: IncentiveCampaign = {
  incentiveText: 'un trago gratis',
  startsAt: '2026-12-22T05:00:00Z',
  validFrom: '2026-12-27T00:00:00Z',
  validUntil: '2026-12-27T07:00:00Z',
  accountAction: true,
  followAction: true,
  momentAction: true,
  followPartyId: 9,
  followName: 'Blue Records',
};

const mine = (overrides: Partial<MyIncentive> = {}): MyIncentive => ({
  verified: true,
  hasEmail: true,
  open: true,
  actions: [
    { action: 'account', available: true, completed: true, voucher: { code: 'TDFV-ACCOUNT', issuedAt: '2026-12-26T23:00:00Z', redeemedAt: null } },
    { action: 'follow', available: true, completed: false, voucher: null },
    { action: 'moment', available: true, completed: false, voucher: null },
  ],
  ...overrides,
});

const renderSection = (props: { accountId?: number | null; canManage?: boolean } = {}) => {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } });
  return render(
    <QueryClientProvider client={client}>
      <MemoryRouter>
        <EventIncentiveSection
          eventId="301"
          eventTitle="BLUE NIGHT"
          timeZone="America/Guayaquil"
          accountId={props.accountId ?? null}
          canManage={props.canManage ?? false}
          momentPath="/social/eventos/301?compose=1#momentos"
        />
      </MemoryRouter>
    </QueryClientProvider>,
  );
};

describe('EventIncentiveSection (EVT-INCENTIVE-001)', () => {
  beforeEach(() => {
    getCampaignMock.mockReset().mockResolvedValue(campaign);
    claimMock.mockReset().mockResolvedValue(mine());
    sendEmailCodeMock.mockReset().mockResolvedValue(undefined);
    confirmEmailCodeMock.mockReset().mockResolvedValue(mine());
    redeemMock.mockReset();
    getSummaryMock.mockReset().mockResolvedValue({ actions: [
      { action: 'account', issued: 4, redeemed: 1 },
      { action: 'follow', issued: 2, redeemed: 2 },
      { action: 'moment', issued: 0, redeemed: 0 },
    ] });
    followMock.mockReset().mockResolvedValue({});
  });

  it('renders nothing for an event without a campaign', async () => {
    getCampaignMock.mockResolvedValue(null);
    const { container } = renderSection();
    await waitFor(() => expect(getCampaignMock).toHaveBeenCalledWith(301));
    expect(container.innerHTML).toBe('');
    expect(claimMock).not.toHaveBeenCalled();
  });

  it('shows a visitor the offer and sends them to create an account for this event', async () => {
    renderSection();
    expect(await screen.findByRole('heading', { name: 'Gana un trago gratis' })).toBeTruthy();
    expect((screen.getByText(/hasta 3/)).textContent).toContain('26 de diciembre, 19:00 a 02:00');
    expect(screen.getByText('Sigue a Blue Records')).toBeTruthy();
    const link = screen.getByRole('link', { name: 'Crear mi cuenta' });
    expect(link.getAttribute('href')).toContain('signup=1');
    expect(link.getAttribute('href')).toContain(encodeURIComponent('/eventos/301'));
    expect(claimMock).not.toHaveBeenCalled();
  });

  it('shows the account its voucher and what is left to do', async () => {
    renderSection({ accountId: 77 });
    expect((await screen.findByTestId('voucher-qr')).textContent).toContain('TDFV-ACCOUNT');
    expect(screen.getByRole('button', { name: 'Descargar voucher' })).toBeTruthy();
    expect(screen.getByRole('link', { name: 'Compartir un momento' }).getAttribute('href')).toBe('/social/eventos/301?compose=1#momentos');
    claimMock.mockResolvedValue(mine({ actions: [
      mine().actions[0]!,
      { action: 'follow', available: true, completed: true, voucher: { code: 'TDFV-FOLLOW', issuedAt: '2026-12-26T23:10:00Z', redeemedAt: null } },
      mine().actions[2]!,
    ] }));
    fireEvent.click(screen.getByRole('button', { name: 'Sigue a Blue Records' }));
    await waitFor(() => expect(followMock).toHaveBeenCalledWith(9));
    expect(await screen.findByText('TDFV-FOLLOW')).toBeTruthy();
    expect(screen.queryByText(/Canje de vouchers/)).toBeNull();
  });

  it('marks a redeemed voucher and an action an older account cannot earn', async () => {
    claimMock.mockResolvedValue(mine({ actions: [
      { action: 'account', available: false, completed: false, voucher: null },
      { action: 'follow', available: true, completed: true, voucher: { code: 'TDFV-FOLLOW', issuedAt: '2026-12-26T23:10:00Z', redeemedAt: '2026-12-27T01:00:00Z' } },
    ] }));
    renderSection({ accountId: 77 });
    expect(await screen.findByText('Ya canjeado')).toBeTruthy();
    expect(screen.getByText('Solo para cuentas nuevas.')).toBeTruthy();
    expect(screen.queryByRole('button', { name: 'Descargar voucher' })).toBeNull();
  });

  it('asks an unverified account to confirm its email with the code', async () => {
    claimMock.mockResolvedValueOnce(mine({ verified: false, actions: [
      { action: 'account', available: true, completed: true, voucher: null },
    ] }));
    confirmEmailCodeMock.mockRejectedValueOnce(new ApiError('incentive_code_wrong: That code is not correct', 409));
    renderSection({ accountId: 77 });
    fireEvent.click(await screen.findByRole('button', { name: 'Enviarme el código' }));
    await waitFor(() => expect(sendEmailCodeMock).toHaveBeenCalledWith(301));
    fireEvent.change(await screen.findByLabelText('Código de 6 dígitos'), { target: { value: '123456' } });
    fireEvent.click(screen.getByRole('button', { name: 'Confirmar' }));
    expect(await screen.findByText(/no es correcto/)).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: 'Confirmar' }));
    await waitFor(() => expect(confirmEmailCodeMock).toHaveBeenCalledTimes(2));
    expect((await screen.findByTestId('voucher-qr')).textContent).toContain('TDFV-ACCOUNT');
  });

  it('keeps the code field after a resend that came too soon', async () => {
    claimMock.mockResolvedValueOnce(mine({ verified: false, actions: [
      { action: 'account', available: true, completed: true, voucher: null },
    ] }));
    renderSection({ accountId: 77 });
    fireEvent.click(await screen.findByRole('button', { name: 'Enviarme el código' }));
    const again = await screen.findByRole('button', { name: 'Enviar otro código' });
    sendEmailCodeMock.mockRejectedValueOnce(new ApiError('incentive_email_wait: Wait a minute before asking for another code', 429));
    fireEvent.click(again);
    await waitFor(() => expect(sendEmailCodeMock).toHaveBeenCalledTimes(2));
    await waitFor(() => expect(screen.getByRole('button', { name: 'Enviar otro código' })).toHaveProperty('disabled', false));
    fireEvent.change(screen.getByLabelText('Código de 6 dígitos'), { target: { value: '123456' } });
    fireEvent.click(screen.getByRole('button', { name: 'Confirmar' }));
    await waitFor(() => expect(confirmEmailCodeMock).toHaveBeenCalledWith(301, '123456'));
  });

  it('lets the event team redeem a typed code and see the counts', async () => {
    redeemMock.mockResolvedValueOnce({ action: 'account', incentiveText: 'un trago gratis', holderName: 'Ana', redeemedAt: '2026-12-27T01:00:00Z' });
    redeemMock.mockRejectedValueOnce(new ApiError('incentive_voucher_used: This voucher was already redeemed', 409));
    renderSection({ accountId: 5, canManage: true });
    expect(await screen.findByRole('heading', { name: 'Canje de vouchers' })).toBeTruthy();
    expect(await screen.findByRole('row', { name: 'Total 6 3' })).toBeTruthy();
    fireEvent.change(screen.getByLabelText('Código del voucher'), { target: { value: ' TDFV-ACCOUNT ' } });
    fireEvent.click(screen.getByRole('button', { name: 'Canjear' }));
    expect((await screen.findByText(/Voucher válido: entrega un trago gratis/)).textContent).toContain('Ana · TDFV-ACCOUNT');
    expect(redeemMock).toHaveBeenCalledWith(301, 'TDFV-ACCOUNT');
    fireEvent.change(screen.getByLabelText('Código del voucher'), { target: { value: 'TDFV-ACCOUNT' } });
    fireEvent.click(screen.getByRole('button', { name: 'Canjear' }));
    expect(await screen.findByText(/Este voucher ya fue canjeado/)).toBeTruthy();
  });
});
