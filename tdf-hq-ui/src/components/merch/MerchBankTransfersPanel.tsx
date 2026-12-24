import { useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Button, Chip, Paper, Stack, TextField, Typography } from '@mui/material';
import { Merch, type MerchAdminBankTransfer } from '../../api/merch';
import { formatMerchMoney } from '../../utils/merch';

/** The state of a transfer's review, in the reader's language. */
export const transferStatusLabel = (status: string, en: boolean): string => {
  switch (status) {
    case 'awaiting_evidence': return en ? 'No transfer reported' : 'Sin aviso de transferencia';
    case 'submitted': return en ? 'To confirm' : 'Por confirmar';
    case 'under_review': return en ? 'Under review' : 'En revisión';
    case 'approved': return en ? 'Payment confirmed' : 'Pago confirmado';
    case 'rejected': return en ? 'Refused' : 'Rechazada';
    default: return status;
  }
};

/** A transfer waits for a decision once the buyer reported it and the order is still open. */
export const transferNeedsDecision = (transfer: Pick<MerchAdminBankTransfer, 'evidenceStatus'>) =>
  transfer.evidenceStatus === 'submitted' || transfer.evidenceStatus === 'under_review';

/** Review notes as the API takes them: trimmed, 3 to 2000 characters. */
export const readTransferReviewNotes = (raw: string): string | null => {
  const notes = raw.trim();
  return notes.length >= 3 && notes.length <= 2000 ? notes : null;
};

function TransferRow({ transfer, language }: { transfer: MerchAdminBankTransfer; language: 'es' | 'en' }) {
  const client = useQueryClient();
  const en = language === 'en';
  const [notes, setNotes] = useState('');
  const review = useMutation({
    mutationFn: (action: 'approve' | 'reject') => Merch.reviewBankTransfer(transfer.orderId, { action, notes: readTransferReviewNotes(notes)! }),
    onSuccess: () => { setNotes(''); void client.invalidateQueries({ queryKey: ['merch-admin-bank-transfers'] }); },
  });
  const ready = readTransferReviewNotes(notes) !== null && !review.isPending;
  const heldUntil = new Date(transfer.holdExpiresAt).toLocaleString(en ? 'en-US' : 'es-EC', { dateStyle: 'medium', timeStyle: 'short' });
  const notesId = `bank-transfer-notes-${transfer.orderId}`;
  return (
    <Paper variant="outlined" sx={{ p: 2 }}>
      <Stack spacing={1}>
        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} justifyContent="space-between" alignItems={{ sm: 'center' }}>
          <Typography fontWeight={700}>{transfer.orderNumber} · {transfer.storeName} · {formatMerchMoney(transfer.amountMinor, transfer.currency)}</Typography>
          <Chip size="small" label={transferStatusLabel(transfer.evidenceStatus, en)} />
        </Stack>
        <Typography variant="body2">{transfer.buyerName} · {transfer.buyerEmail}</Typography>
        <Typography variant="body2">
          {transfer.customerReference
            ? `${en ? 'Reference reported by the buyer' : 'Referencia que dio la compradora'}: ${transfer.customerReference}`
            : (en ? 'The buyer has not reported a transfer yet.' : 'La compradora todavía no avisa de una transferencia.')}
        </Typography>
        <Typography variant="body2" color="text.secondary">{en ? 'Items held until' : 'Productos apartados hasta el'} {heldUntil}</Typography>
        {transfer.reviewNotes && <Typography variant="body2" color="text.secondary">{en ? 'Review notes' : 'Notas de la revisión'}: {transfer.reviewNotes}</Typography>}
        {transferNeedsDecision(transfer) && <>
          <TextField
            id={notesId}
            size="small"
            multiline
            minRows={2}
            label={en ? `Review notes for ${transfer.orderNumber}` : `Notas de la revisión de ${transfer.orderNumber}`}
            helperText={en
              ? 'Say where you saw the money (date and bank movement), or why you refuse. The buyer reads the reason of a refusal.'
              : 'Indica dónde viste el dinero (fecha y movimiento del banco) o por qué rechazas. La compradora lee el motivo de un rechazo.'}
            value={notes}
            onChange={(event) => setNotes(event.target.value)}
            inputProps={{ maxLength: 2000 }}
          />
          <Stack direction="row" spacing={1}>
            <Button variant="contained" disabled={!ready} onClick={() => review.mutate('approve')}>{en ? 'Confirm payment' : 'Confirmar pago'}</Button>
            <Button color="warning" disabled={!ready} onClick={() => review.mutate('reject')}>{en ? 'Refuse transfer' : 'Rechazar transferencia'}</Button>
          </Stack>
          {review.isError && <Alert severity="error">
            {en ? 'The decision was not saved: ' : 'La decisión no se guardó: '}{review.error instanceof Error ? review.error.message : ''}
          </Alert>}
        </>}
      </Stack>
    </Paper>
  );
}

/**
 * Staff confirm the bank transfers buyers report for store orders
 * (MKT-MERCH-TRANSFER-001). Confirming marks the order paid; refusing closes it.
 */
export default function MerchBankTransfersPanel({ language }: { language: 'es' | 'en' }) {
  const en = language === 'en';
  const transfers = useQuery({ queryKey: ['merch-admin-bank-transfers'], queryFn: () => Merch.adminBankTransfers(), retry: false });
  return (
    <Paper component="section" variant="outlined" sx={{ p: 3, borderRadius: 3 }}>
      <Stack spacing={2}>
        <Typography component="h2" variant="h5" fontWeight={800}>{en ? 'Bank transfers for store orders' : 'Transferencias de pedidos de tienda'}</Typography>
        <Typography variant="body2" color="text.secondary">
          {en
            ? 'Confirm a payment only after you see the exact amount in the bank account. Confirming marks the order paid and takes its stock; refusing closes the order and releases the stock. Neither can be undone here.'
            : 'Confirma un pago solo después de ver el monto exacto en la cuenta bancaria. Confirmar marca el pedido como pagado y descuenta su stock; rechazar cierra el pedido y libera el stock. Ninguna de las dos acciones se deshace aquí.'}
        </Typography>
        {transfers.isError && <Alert severity="error">{en ? 'Bank transfers could not be loaded.' : 'No se pudieron cargar las transferencias.'}</Alert>}
        <Stack spacing={1.5}>
          {transfers.data?.map((transfer) => <TransferRow key={transfer.orderId} transfer={transfer} language={language} />)}
          {transfers.data?.length === 0 && <Typography color="text.secondary">{en ? 'No bank transfers yet.' : 'Todavía no hay transferencias.'}</Typography>}
        </Stack>
      </Stack>
    </Paper>
  );
}
