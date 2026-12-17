import { useEffect, useId, useState } from 'react';
import { useMutation, useQueryClient } from '@tanstack/react-query';
import { Link as RouterLink } from 'react-router-dom';
import { REFUND_APPROVALS_PATH } from './RefundQueueBanner';
import {
  Alert,
  Button,
  CircularProgress,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  TextField,
  Typography,
} from '@mui/material';
import { SocialEventsAPI, type RefundDTO } from '../../api/socialEvents';
import { formatCurrencyForUser } from '../../utils/formatters';

export interface RequestTicketRefundDialogProps {
  open: boolean;
  eventId: string;
  orderId: string;
  /** Who bought and what, e.g. "Ana (ana@x.com) · USD 10.00 · 2 entradas". */
  orderSummary: string;
  /** The organizer asks on the buyer's behalf; a buyer asks for their own order. */
  asOrganizer: boolean;
  english?: boolean;
  onClose: () => void;
  onRequested?: (refund: RefundDTO) => void;
}

const MAX_REASON_LENGTH = 500;

/**
 * The amount the server actually reserved for a new request. It covers only the
 * order's tickets that were not used or transferred, so it can be less than the
 * order total; confirmations show this figure, never the order's original total.
 */
export const requestedRefundAmount = (refund: RefundDTO): string => {
  const code = refund.refundCurrency?.trim().toUpperCase() ?? '';
  return formatCurrencyForUser(refund.refundAmountCents / 100, code.length > 0 ? code : 'USD');
};

/**
 * True while a refund request is open on the order: the server holds its tickets
 * as refund_pending until the request is approved or rejected, and refuses a
 * second request, so request and manual status actions are not offered.
 */
export const hasRefundInProgress = (tickets: readonly { ticketStatus: string }[]): boolean =>
  tickets.some((ticket) => ticket.ticketStatus === 'refund_pending');

/** Shown on an order in place of its actions while its refund request is open. */
export function RefundInProgressNotice({ isOrganizer }: { isOrganizer: boolean }) {
  return (
    <Alert
      severity="info"
      sx={{ mt: 1 }}
      action={isOrganizer
        ? <Button component={RouterLink} to={REFUND_APPROVALS_PATH} color="inherit" size="small">Ver en Reembolsos</Button>
        : undefined}
    >
      {isOrganizer
        ? 'Reembolso solicitado. Sus entradas están suspendidas hasta que otra persona organizadora o administradora lo apruebe o lo rechace.'
        : 'Reembolso solicitado. Tus entradas están suspendidas mientras la organización lo revisa.'}
    </Alert>
  );
}

/**
 * Requests a refund of a paid ticket order. It only creates a pending request:
 * a different organizer or admin approves it, and approval is what moves money or
 * records a reversal. The amount is left to the server, which covers the order's
 * tickets that were not used or transferred.
 */
export default function RequestTicketRefundDialog({
  open,
  eventId,
  orderId,
  orderSummary,
  asOrganizer,
  english = false,
  onClose,
  onRequested,
}: RequestTicketRefundDialogProps) {
  const qc = useQueryClient();
  const titleId = useId();
  const [reason, setReason] = useState('');

  useEffect(() => {
    if (open) setReason('');
  }, [open, orderId]);

  const mutation = useMutation({
    mutationFn: () =>
      SocialEventsAPI.requestRefund(eventId, orderId, {
        refundRequestReason: reason.trim() || null,
      }),
    onSuccess: (refund) => {
      void qc.invalidateQueries({ queryKey: ['refunds', eventId] });
      void qc.invalidateQueries({ queryKey: ['social-ticket-orders', eventId] });
      void qc.invalidateQueries({ queryKey: ['refund-queue'] });
      void qc.invalidateQueries({ queryKey: ['my-ticket-orders'] });
      onRequested?.(refund);
      onClose();
    },
  });

  useEffect(() => {
    if (!open) mutation.reset();
    // eslint-disable-next-line react-hooks/exhaustive-deps -- reset only when the dialog closes
  }, [open]);

  const errorText = (() => {
    const message = mutation.error instanceof Error ? mutation.error.message : '';
    if (/already exists/i.test(message)) {
      return english
        ? 'This order already has a refund request. Its status is under Refunds.'
        : 'Esta orden ya tiene una solicitud de reembolso. Su estado está en Reembolsos.';
    }
    return english
      ? 'The refund request was not accepted. The order may not be refundable through TDF; contact TDF.'
      : 'No se aceptó la solicitud. Puede que esta orden no se pueda reembolsar desde TDF; escribe a TDF.';
  })();

  return (
    <Dialog open={open} onClose={mutation.isPending ? undefined : onClose} aria-labelledby={titleId} fullWidth maxWidth="sm">
      <DialogTitle id={titleId}>
        {english ? 'Request a refund for this order?' : '¿Solicitar el reembolso de esta orden?'}
      </DialogTitle>
      <DialogContent>
        <Typography sx={{ mb: 1.5, overflowWrap: 'anywhere' }}>{orderSummary}</Typography>
        <Typography variant="body2" color="text.secondary" sx={{ mb: 2 }}>
          {asOrganizer
            ? (english
              ? 'This asks to refund the order\'s tickets that were not used or transferred, so the amount can be less than the order total. Nothing is returned yet: a different organizer or admin must approve the request. Until then the order\'s tickets are suspended and cannot be used to enter; if the request is rejected, they become valid again.'
              : 'Esto pide reembolsar las entradas de la orden que no se usaron ni se transfirieron, así que el monto puede ser menor que el total de la orden. Todavía no se devuelve nada: otra persona organizadora o administradora debe aprobar la solicitud. Mientras tanto, las entradas de la orden quedan suspendidas y no sirven para entrar; si se rechaza la solicitud, vuelven a ser válidas.')
            : (english
              ? 'This asks to refund the tickets of your order that were not used or transferred, so the amount can be less than what you paid. As soon as you send it, your tickets are suspended and cannot be used to enter while the organizer decides. If the request is rejected, they become valid again.'
              : 'Esto pide reembolsar las entradas de tu orden que no se usaron ni se transfirieron, así que el monto puede ser menor que lo que pagaste. Apenas la envíes, tus entradas quedan suspendidas y no sirven para entrar mientras la organización decide. Si se rechaza la solicitud, vuelven a ser válidas.')}
        </Typography>
        <TextField
          label={english ? 'Reason (optional)' : 'Motivo (opcional)'}
          value={reason}
          onChange={(event) => setReason(event.target.value.slice(0, MAX_REASON_LENGTH))}
          fullWidth
          multiline
          minRows={2}
          disabled={mutation.isPending}
        />
        {mutation.isError && (
          <Alert severity="error" sx={{ mt: 2 }}>{errorText}</Alert>
        )}
      </DialogContent>
      <DialogActions>
        <Button onClick={onClose} disabled={mutation.isPending}>
          {english ? 'Back' : 'Volver'}
        </Button>
        <Button
          variant="contained"
          color="warning"
          onClick={() => mutation.mutate()}
          disabled={mutation.isPending}
          startIcon={mutation.isPending ? <CircularProgress size={16} /> : undefined}
        >
          {english ? 'Request refund' : 'Solicitar reembolso'}
        </Button>
      </DialogActions>
    </Dialog>
  );
}
