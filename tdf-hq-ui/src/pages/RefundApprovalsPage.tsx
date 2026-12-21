import { useState } from 'react';
import { Link as RouterLink } from 'react-router-dom';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import {
  Alert,
  Box,
  Button,
  Card,
  CardContent,
  Chip,
  CircularProgress,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  Link,
  Stack,
  Tab,
  Tabs,
  TextField,
  Typography,
} from '@mui/material';
import { friendlyErrorMessage } from '../api/errorMessage';
import { SocialEventsAPI, type RefundQueueItemDTO } from '../api/socialEvents';
import ConfirmDialog from '../components/ConfirmDialog';
import { getRefundStatusColor } from '../components/RefundManagementPanel.logic';
import { formatCurrencyForUser, formatDateForUser } from '../utils/formatters';

export const REFUND_QUEUE_QUERY_KEY = ['refund-queue'] as const;

const STATUS_LABELS: Record<string, string> = {
  pending: 'Pendiente',
  processing: 'En proceso',
  approved: 'Aprobado',
  completed: 'Reembolsado',
  processed: 'Reembolsado',
  refunded: 'Reembolsado',
  rejected: 'Rechazado',
};

const statusLabel = (status: string): string => STATUS_LABELS[status.toLowerCase()] ?? status;

const money = (cents: number, currency?: string | null): string => {
  const code = currency?.trim().toUpperCase() ?? '';
  return formatCurrencyForUser(cents / 100, code.length > 0 ? code : 'USD');
};

const buyerLabel = (item: RefundQueueItemDTO): string => {
  const name = item.rqiBuyerName?.trim() ?? '';
  const email = item.rqiBuyerEmail?.trim() ?? '';
  if (name && email) return `${name} (${email})`;
  return name || email || 'Compra sin nombre';
};

/**
 * Ticket refund requests across every event the signed-in person manages
 * (organizer, or strict admin for all events), with the same approve and
 * reject actions as an event's own refund panel. The server re-checks every
 * approval, including that the approver did not make the request.
 */
export default function RefundApprovalsPage() {
  const qc = useQueryClient();
  const [view, setView] = useState<'pending' | 'all'>('pending');
  const [approving, setApproving] = useState<RefundQueueItemDTO | null>(null);
  const [rejecting, setRejecting] = useState<RefundQueueItemDTO | null>(null);
  const [rejectionReason, setRejectionReason] = useState('');
  const [bankRefund, setBankRefund] = useState<RefundQueueItemDTO | null>(null);
  const [bankReference, setBankReference] = useState('');
  const [feedback, setFeedback] = useState<{ kind: 'success' | 'error'; message: string } | null>(null);

  const queueQuery = useQuery({
    queryKey: [...REFUND_QUEUE_QUERY_KEY, view],
    queryFn: () => SocialEventsAPI.listRefundQueue(view),
  });

  const refreshAfter = (eventId: string) => {
    void qc.invalidateQueries({ queryKey: REFUND_QUEUE_QUERY_KEY });
    void qc.invalidateQueries({ queryKey: ['refunds', eventId] });
    void qc.invalidateQueries({ queryKey: ['social-ticket-orders', eventId] });
  };

  const approveMutation = useMutation({
    mutationFn: (item: RefundQueueItemDTO) =>
      SocialEventsAPI.approveRefund(item.rqiEventId, item.rqiRefund.refundId ?? ''),
    onSuccess: (refund, item) => {
      refreshAfter(item.rqiEventId);
      setFeedback({
        kind: 'success',
        message: refund.refundStatus === 'processing'
          ? 'Aprobado. El reembolso sigue en proceso; vuelve a consultar su estado más tarde.'
          : `Reembolso registrado: ${statusLabel(refund.refundStatus)}.`,
      });
    },
    onError: (error, item) => {
      refreshAfter(item.rqiEventId);
      setFeedback({ kind: 'error', message: friendlyErrorMessage(error, 'No se pudo aprobar el reembolso.') });
    },
  });

  const rejectMutation = useMutation({
    mutationFn: ({ item, reason }: { item: RefundQueueItemDTO; reason: string }) =>
      SocialEventsAPI.rejectRefund(item.rqiEventId, item.rqiRefund.refundId ?? '', { rrReason: reason }),
    onSuccess: (_refund, { item }) => {
      refreshAfter(item.rqiEventId);
      setRejecting(null);
      setRejectionReason('');
      setFeedback({ kind: 'success', message: 'Solicitud rechazada.' });
    },
    onError: (error) => {
      setFeedback({ kind: 'error', message: friendlyErrorMessage(error, 'No se pudo rechazar la solicitud.') });
    },
  });

  // Orders paid by bank transfer are returned by staff outside TDF; recording the
  // transfer receipt is what completes those refunds, not the approve action.
  const bankRefundMutation = useMutation({
    mutationFn: ({ item, reference }: { item: RefundQueueItemDTO; reference: string }) =>
      SocialEventsAPI.completeBankTransferRefund(item.rqiEventId, item.rqiRefund.refundId ?? '', reference),
    onSuccess: (_refund, { item }) => {
      refreshAfter(item.rqiEventId);
      setBankRefund(null);
      setBankReference('');
      setFeedback({ kind: 'success', message: 'Devolución por transferencia registrada.' });
    },
    onError: (error) => {
      setFeedback({ kind: 'error', message: friendlyErrorMessage(error, 'No se pudo registrar la devolución por transferencia.') });
    },
  });

  const items = queueQuery.data ?? [];
  const busy = approveMutation.isPending || rejectMutation.isPending || bankRefundMutation.isPending;

  return (
    <Box>
      <Stack spacing={2}>
        <Box>
          <Link component={RouterLink} to="/social/eventos" variant="body2">← Eventos</Link>
          <Typography variant="h4" fontWeight={800}>Reembolsos</Typography>
          <Typography color="text.secondary">
            Solicitudes de reembolso de entradas de los eventos que gestionas. Quien solicita un reembolso no puede aprobarlo: lo aprueba otra persona organizadora o administradora.
          </Typography>
        </Box>

        <Tabs value={view} onChange={(_e, next: 'pending' | 'all') => setView(next)} aria-label="Filtrar reembolsos">
          <Tab value="pending" label="Por decidir" />
          <Tab value="all" label="Todas" />
        </Tabs>

        {feedback && (
          <Alert severity={feedback.kind} onClose={() => setFeedback(null)}>{feedback.message}</Alert>
        )}

        {queueQuery.isLoading && (
          <Box sx={{ display: 'flex', justifyContent: 'center', py: 4 }}>
            <CircularProgress aria-label="Cargando reembolsos" />
          </Box>
        )}

        {queueQuery.isError && (
          <Alert
            severity="error"
            action={<Button color="inherit" size="small" onClick={() => { void queueQuery.refetch(); }}>Reintentar</Button>}
          >
            No se pudieron cargar los reembolsos.
          </Alert>
        )}

        {queueQuery.isSuccess && items.length === 0 && (
          <Typography color="text.secondary">
            {view === 'pending' ? 'No hay reembolsos por decidir.' : 'Todavía no hay solicitudes de reembolso.'}
          </Typography>
        )}

        {items.map((item) => {
          const refund = item.rqiRefund;
          const status = refund.refundStatus.toLowerCase();
          return (
            <Card key={refund.refundId ?? `${item.rqiEventId}-${refund.refundOrderId}`} variant="outlined">
              <CardContent>
                <Stack spacing={1}>
                  <Stack direction="row" spacing={1} justifyContent="space-between" alignItems="flex-start">
                    <Box sx={{ minWidth: 0 }}>
                      <Link component={RouterLink} to={`/eventos/${encodeURIComponent(item.rqiEventId)}`} fontWeight={700} sx={{ overflowWrap: 'anywhere' }}>
                        {item.rqiEventTitle}
                      </Link>
                      <Typography variant="body2" sx={{ overflowWrap: 'anywhere' }}>
                        Orden {refund.refundOrderId} · {buyerLabel(item)}
                      </Typography>
                    </Box>
                    <Chip size="small" label={statusLabel(status)} color={getRefundStatusColor(status)} />
                  </Stack>
                  <Typography variant="body2">
                    {money(refund.refundAmountCents, refund.refundCurrency)}
                    {refund.refundCreatedAt ? ` · solicitado ${formatDateForUser(refund.refundCreatedAt)}` : ''}
                    {item.rqiRequestedByYou ? ' · lo solicitaste tú' : ''}
                  </Typography>
                  {refund.refundReason && (
                    <Typography variant="body2" color="text.secondary" sx={{ overflowWrap: 'anywhere' }}>
                      Motivo: {refund.refundReason}
                    </Typography>
                  )}
                  {status === 'rejected' && refund.refundRejectionReason && (
                    <Typography variant="body2" color="error" sx={{ overflowWrap: 'anywhere' }}>
                      Rechazado: {refund.refundRejectionReason}
                    </Typography>
                  )}
                  {status === 'pending' && item.rqiRequestedByYou && (
                    <Typography variant="body2" color="text.secondary">
                      Otra persona organizadora o administradora debe aprobarlo.
                    </Typography>
                  )}
                  {item.rqiCanApprove && (
                    <Stack direction="row" spacing={1}>
                      <Button size="small" variant="contained" color="success" disabled={busy || !refund.refundId} onClick={() => setApproving(item)}>
                        Aprobar
                      </Button>
                      <Button size="small" variant="outlined" color="error" disabled={busy || !refund.refundId} onClick={() => { setRejecting(item); setRejectionReason(''); }}>
                        Rechazar
                      </Button>
                      <Button size="small" variant="outlined" disabled={busy || !refund.refundId} onClick={() => { setBankRefund(item); setBankReference(''); }}>
                        Devuelto por transferencia
                      </Button>
                    </Stack>
                  )}
                  {status === 'processing' && (
                    <Box>
                      <Button size="small" disabled={busy || !refund.refundId} onClick={() => approveMutation.mutate(item)}>
                        Consultar estado
                      </Button>
                    </Box>
                  )}
                </Stack>
              </CardContent>
            </Card>
          );
        })}
      </Stack>

      {approving && (
        <ConfirmDialog
          open
          severity="warning"
          title="¿Aprobar este reembolso?"
          description={`${approving.rqiEventTitle}\nOrden ${approving.rqiRefund.refundOrderId} · ${buyerLabel(approving)}\n${money(approving.rqiRefund.refundAmountCents, approving.rqiRefund.refundCurrency)}\n\nTDF devuelve el pago por el medio en que se cobró, o registra la devolución si el proveedor ya la hizo. Las entradas de la orden dejan de ser válidas.\n\nSi la orden se pagó por transferencia bancaria, no la apruebes aquí: devuelve el dinero por transferencia y usa «Devuelto por transferencia».`}
          confirmLabel="Aprobar reembolso"
          cancelLabel="Volver"
          onClose={() => setApproving(null)}
          onConfirm={() => {
            approveMutation.mutate(approving);
            setApproving(null);
          }}
        />
      )}

      <Dialog open={Boolean(rejecting)} onClose={() => setRejecting(null)} maxWidth="sm" fullWidth aria-labelledby="refund-queue-reject-title">
        <form onSubmit={(event) => {
          event.preventDefault();
          const reason = rejectionReason.trim();
          if (rejecting && reason) rejectMutation.mutate({ item: rejecting, reason });
        }}
        >
          <DialogTitle id="refund-queue-reject-title">Rechazar solicitud de reembolso</DialogTitle>
          <DialogContent>
            <TextField
              label="Motivo del rechazo"
              value={rejectionReason}
              onChange={(event) => setRejectionReason(event.target.value)}
              multiline
              minRows={3}
              fullWidth
              required
              sx={{ mt: 1 }}
            />
          </DialogContent>
          <DialogActions>
            <Button onClick={() => setRejecting(null)} disabled={rejectMutation.isPending}>Volver</Button>
            <Button type="submit" color="error" variant="contained" disabled={rejectMutation.isPending || !rejectionReason.trim()}>
              Rechazar
            </Button>
          </DialogActions>
        </form>
      </Dialog>

      <Dialog open={Boolean(bankRefund)} onClose={() => setBankRefund(null)} maxWidth="sm" fullWidth aria-labelledby="refund-queue-bank-title">
        <form onSubmit={(event) => {
          event.preventDefault();
          const reference = bankReference.trim();
          if (bankRefund && reference.length >= 3) bankRefundMutation.mutate({ item: bankRefund, reference });
        }}
        >
          <DialogTitle id="refund-queue-bank-title">Registrar devolución por transferencia</DialogTitle>
          <DialogContent>
            <Typography variant="body2" color="text.secondary" sx={{ mb: 2 }}>
              Solo para órdenes pagadas por transferencia. Transfiere primero el monto al comprador y registra aquí el número de comprobante; las entradas quedarán anuladas. Debe registrarlo una persona distinta de quien solicitó el reembolso.
            </Typography>
            <TextField
              label="Comprobante de la devolución"
              value={bankReference}
              onChange={(event) => setBankReference(event.target.value)}
              fullWidth
              required
            />
          </DialogContent>
          <DialogActions>
            <Button onClick={() => setBankRefund(null)} disabled={bankRefundMutation.isPending}>Volver</Button>
            <Button type="submit" variant="contained" disabled={bankRefundMutation.isPending || bankReference.trim().length < 3}>
              Registrar devolución
            </Button>
          </DialogActions>
        </form>
      </Dialog>
    </Box>
  );
}
