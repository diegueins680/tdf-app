/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import type { RefundDTO, RefundRequestDTO } from '../../api/socialEvents';

const requestMock = jest.fn<(eventId: string, orderId: string, data: RefundRequestDTO) => Promise<RefundDTO>>();

jest.unstable_mockModule('../../api/socialEvents', () => ({
  SocialEventsAPI: {
    requestRefund: (eventId: string, orderId: string, data: RefundRequestDTO) => requestMock(eventId, orderId, data),
  },
}));

const { default: RequestTicketRefundDialog, hasRefundInProgress } = await import('./RequestTicketRefundDialog');

const renderDialog = (props: { onClose?: () => void; onRequested?: (refund: RefundDTO) => void } = {}) => {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } });
  return render(
    <QueryClientProvider client={client}>
      <RequestTicketRefundDialog
        open
        eventId="242"
        orderId="13"
        orderSummary="Orden de Ana · USD 1.00 · 1 entrada"
        asOrganizer
        onClose={props.onClose ?? (() => undefined)}
        onRequested={props.onRequested}
      />
    </QueryClientProvider>,
  );
};

describe('RequestTicketRefundDialog', () => {
  beforeEach(() => {
    requestMock.mockReset().mockResolvedValue({ refundId: '7', refundAmountCents: 100, refundStatus: 'pending' });
  });

  it('requests a whole-order refund with the reason and closes', async () => {
    const onClose = jest.fn();
    const onRequested = jest.fn();
    renderDialog({ onClose, onRequested });
    const invalidate = jest.spyOn(QueryClient.prototype, 'invalidateQueries');
    expect(screen.getByText(/otra persona organizadora o administradora debe aprobar/)).toBeTruthy();
    expect(screen.getByText(/quedan suspendidas y no sirven para entrar/)).toBeTruthy();
    expect(screen.getByText(/el monto puede ser menor que el total de la orden/)).toBeTruthy();
    fireEvent.change(screen.getByLabelText(/Motivo/), { target: { value: '  Reverso ya hecho  ' } });
    fireEvent.click(screen.getByRole('button', { name: 'Solicitar reembolso' }));
    await waitFor(() => expect(requestMock).toHaveBeenCalledWith('242', '13', { refundRequestReason: 'Reverso ya hecho' }));
    await waitFor(() => expect(onRequested).toHaveBeenCalled());
    expect(onClose).toHaveBeenCalled();
    expect(invalidate).toHaveBeenCalledWith({ queryKey: ['refund-queue'] });
    expect(invalidate).toHaveBeenCalledWith({ queryKey: ['my-ticket-orders'] });
    invalidate.mockRestore();
  });

  it('explains when the order already has a request', async () => {
    requestMock.mockRejectedValue(new Error('Refund request already exists for this order'));
    renderDialog();
    fireEvent.click(screen.getByRole('button', { name: 'Solicitar reembolso' }));
    expect(await screen.findByText(/ya tiene una solicitud de reembolso/)).toBeTruthy();
  });

  it('treats an order with a refund_pending ticket as having an open request', () => {
    expect(hasRefundInProgress([{ ticketStatus: 'issued' }, { ticketStatus: 'refund_pending' }])).toBe(true);
    expect(hasRefundInProgress([{ ticketStatus: 'issued' }, { ticketStatus: 'refunded' }])).toBe(false);
    expect(hasRefundInProgress([])).toBe(false);
  });
});
