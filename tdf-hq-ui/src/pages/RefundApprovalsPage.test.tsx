/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';
import type { RefundDTO, RefundQueueItemDTO } from '../api/socialEvents';

const listMock = jest.fn<(status?: 'pending' | 'all') => Promise<RefundQueueItemDTO[]>>();
const approveMock = jest.fn<(eventId: string, refundId: string) => Promise<RefundDTO>>();
const rejectMock = jest.fn<(eventId: string, refundId: string, data: { rrReason: string }) => Promise<RefundDTO>>();
const bankMock = jest.fn<(eventId: string, refundId: string, reference: string) => Promise<RefundDTO>>();

jest.unstable_mockModule('../api/socialEvents', () => ({
  SocialEventsAPI: {
    listRefundQueue: (status?: 'pending' | 'all') => listMock(status),
    approveRefund: (eventId: string, refundId: string) => approveMock(eventId, refundId),
    rejectRefund: (eventId: string, refundId: string, data: { rrReason: string }) => rejectMock(eventId, refundId, data),
    completeBankTransferRefund: (eventId: string, refundId: string, reference: string) => bankMock(eventId, refundId, reference),
  },
}));

const { default: RefundApprovalsPage } = await import('./RefundApprovalsPage');

const refund = (overrides: Partial<RefundDTO> = {}): RefundDTO => ({
  refundId: '7',
  refundOrderId: '13',
  refundReason: 'Reverso PayPhone',
  refundAmountCents: 100,
  refundCurrency: 'USD',
  refundStatus: 'pending',
  refundCreatedAt: '2026-12-16T22:30:00Z',
  ...overrides,
});

const item = (overrides: Partial<RefundQueueItemDTO> = {}): RefundQueueItemDTO => ({
  rqiRefund: refund(),
  rqiEventId: '242',
  rqiEventTitle: 'Jueves de Jam',
  rqiBuyerName: 'Ana',
  rqiBuyerEmail: 'ana@example.com',
  rqiRequestedByYou: false,
  rqiCanApprove: true,
  ...overrides,
});

const renderPage = () => {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } });
  return render(
    <QueryClientProvider client={client}>
      <MemoryRouter><RefundApprovalsPage /></MemoryRouter>
    </QueryClientProvider>,
  );
};

describe('RefundApprovalsPage', () => {
  beforeEach(() => {
    listMock.mockReset().mockResolvedValue([item()]);
    approveMock.mockReset().mockResolvedValue(refund({ refundStatus: 'approved' }));
    rejectMock.mockReset().mockResolvedValue(refund({ refundStatus: 'rejected' }));
    bankMock.mockReset().mockResolvedValue(refund({ refundStatus: 'completed' }));
  });

  it('records a bank-transfer refund with its receipt instead of approving it', async () => {
    renderPage();
    fireEvent.click(await screen.findByRole('button', { name: 'Devuelto por transferencia' }));
    const dialog = await screen.findByRole('dialog');
    const submit = within(dialog).getByRole('button', { name: 'Registrar devolución' });
    expect((submit as HTMLButtonElement).disabled).toBe(true);
    fireEvent.change(within(dialog).getByLabelText(/Comprobante de la devolución/), { target: { value: 'TRX-991' } });
    fireEvent.click(submit);

    await waitFor(() => expect(bankMock).toHaveBeenCalledWith('242', '7', 'TRX-991'));
    expect(approveMock).not.toHaveBeenCalled();
    expect(await screen.findByText('Devolución por transferencia registrada.')).toBeTruthy();
  });

  it('lists pending requests across events and approves one after confirming', async () => {
    renderPage();
    expect(await screen.findByText('Jueves de Jam')).toBeTruthy();
    expect(listMock).toHaveBeenCalledWith('pending');
    expect(screen.getByText(/Orden 13 · Ana \(ana@example.com\)/)).toBeTruthy();

    fireEvent.click(screen.getByRole('button', { name: 'Aprobar' }));
    const dialog = await screen.findByRole('dialog');
    fireEvent.click(within(dialog).getByRole('button', { name: 'Aprobar reembolso' }));

    await waitFor(() => expect(approveMock).toHaveBeenCalledWith('242', '7'));
    expect(await screen.findByText(/Reembolso registrado/)).toBeTruthy();
  });

  it('does not offer approval on a request the viewer made', async () => {
    listMock.mockResolvedValue([item({ rqiRequestedByYou: true, rqiCanApprove: false })]);
    renderPage();
    expect(await screen.findByText(/Otra persona organizadora o administradora debe aprobarlo/)).toBeTruthy();
    expect(screen.queryByRole('button', { name: 'Aprobar' })).toBeNull();
  });

  it('requires a reason to reject and sends it', async () => {
    renderPage();
    fireEvent.click(await screen.findByRole('button', { name: 'Rechazar' }));
    const dialog = await screen.findByRole('dialog');
    const submit = within(dialog).getByRole('button', { name: 'Rechazar' });
    expect((submit as HTMLButtonElement).disabled).toBe(true);
    fireEvent.change(within(dialog).getByLabelText(/Motivo del rechazo/), { target: { value: 'Fuera de plazo' } });
    fireEvent.click(submit);
    await waitFor(() => expect(rejectMock).toHaveBeenCalledWith('242', '7', { rrReason: 'Fuera de plazo' }));
  });

  it('shows the approval error from the server', async () => {
    approveMock.mockRejectedValue(new Error('Refund approval requires a different authenticated party'));
    renderPage();
    fireEvent.click(await screen.findByRole('button', { name: 'Aprobar' }));
    fireEvent.click(within(await screen.findByRole('dialog')).getByRole('button', { name: 'Aprobar reembolso' }));
    expect(await screen.findByRole('alert')).toBeTruthy();
  });

  it('switches to every request', async () => {
    renderPage();
    await screen.findByText('Jueves de Jam');
    fireEvent.click(screen.getByRole('tab', { name: 'Todas' }));
    await waitFor(() => expect(listMock).toHaveBeenCalledWith('all'));
  });
});
