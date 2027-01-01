import { useState } from 'react';
import { useMutation } from '@tanstack/react-query';
import { Alert, Button, Paper, Stack, TextField, Typography } from '@mui/material';
import { Merch, type MerchOrder } from '../../api/merch';
import { formatMerchMoney } from '../../utils/merch';

type BankTransfer = NonNullable<MerchOrder['bankTransfer']>;

/** The reference a buyer reports: trimmed, 3 to 120 characters, one line. */
export const readTransferReference = (raw: string, en: boolean): { reference: string | null; error: string | null } => {
  const reference = raw.trim();
  if (reference.length < 3 || reference.length > 120 || /\p{Cc}/u.test(reference)) {
    return {
      reference: null,
      error: en
        ? 'Write the receipt or reference number of your transfer (3 to 120 characters).'
        : 'Escribe el número de comprobante o referencia de tu transferencia (de 3 a 120 caracteres).',
    };
  }
  return { reference, error: null };
};

/** What the buyer is told about a transfer, by the state of its review. */
export const transferNotice = (transfer: Pick<BankTransfer, 'evidenceStatus' | 'reviewNotes'>, heldUntil: string, en: boolean): { severity: 'info' | 'success' | 'error'; text: string } | null => {
  if (transfer.evidenceStatus === 'submitted' || transfer.evidenceStatus === 'under_review') {
    return {
      severity: 'info',
      text: en
        ? `We received your notice. The order is paid when we see the transfer in the account; we keep your items until ${heldUntil}.`
        : `Recibimos tu aviso. El pedido queda pagado cuando veamos la transferencia en la cuenta; guardamos tus productos hasta el ${heldUntil}.`,
    };
  }
  if (transfer.evidenceStatus === 'approved') {
    return { severity: 'success', text: en ? 'We confirmed your transfer. This order is paid.' : 'Confirmamos tu transferencia. Este pedido está pagado.' };
  }
  if (transfer.evidenceStatus === 'rejected') {
    const reason = transfer.reviewNotes ? ` ${transfer.reviewNotes}` : '';
    return {
      severity: 'error',
      text: en
        ? `We could not confirm your transfer and the order was closed.${reason} If you did transfer, report a problem below and we will help you.`
        : `No pudimos confirmar tu transferencia y el pedido se cerró.${reason} Si sí transferiste, registra una incidencia abajo y te ayudamos.`,
    };
  }
  return null;
};

interface Props {
  orderId: string;
  token: string;
  order: MerchOrder;
  /** Bank transfer is ready for store orders and this order can still choose it. */
  offered: boolean;
  english: boolean;
  onChanged: () => Promise<unknown>;
}

/**
 * Paying a store order by bank transfer (MKT-MERCH-TRANSFER-001): the buyer
 * chooses the transfer, sees where to send the money, and reports it. Staff
 * confirm the money; nothing here marks an order paid.
 */
export default function MerchOrderBankTransfer({ orderId, token, order, offered, english: en, onChanged }: Props) {
  const [reference, setReference] = useState('');
  const [touched, setTouched] = useState(false);
  const choose = useMutation({ mutationFn: () => Merch.selectBankTransfer(orderId, token), onSuccess: onChanged });
  const report = useMutation({ mutationFn: (value: string) => Merch.reportBankTransfer(orderId, token, value), onSuccess: onChanged });
  const transfer = order.bankTransfer ?? null;

  if (!transfer) {
    if (!offered) return null;
    return (
      <Paper component="section" aria-labelledby="order-bank-transfer" variant="outlined" sx={{ p: 3, borderRadius: 3 }}>
        <Stack spacing={2}>
          <Typography id="order-bank-transfer" component="h2" variant="h5" fontWeight={800}>{en ? 'Pay by bank transfer' : 'Paga por transferencia bancaria'}</Typography>
          <Typography variant="body2" color="text.secondary">
            {en
              ? 'We show you the account and keep your items for 2 hours while you transfer. After you choose a transfer, this order can no longer be paid online or cancelled here.'
              : 'Te mostramos la cuenta y apartamos tus productos por 2 horas mientras transfieres. Al elegir transferencia, este pedido ya no se puede pagar en línea ni cancelar aquí.'}
          </Typography>
          {choose.isError && <Alert severity="error">{en ? 'Bank transfer could not be chosen for this order. Reload and try again.' : 'No se pudo elegir la transferencia para este pedido. Recarga e inténtalo de nuevo.'}</Alert>}
          <Button variant="outlined" disabled={choose.isPending} onClick={() => choose.mutate()} sx={{ alignSelf: 'flex-start' }}>
            {choose.isPending ? (en ? 'Preparing…' : 'Preparando…') : (en ? 'Pay by bank transfer' : 'Pagar por transferencia')}
          </Button>
        </Stack>
      </Paper>
    );
  }

  const heldUntil = new Date(transfer.holdExpiresAt).toLocaleString(en ? 'en-US' : 'es-EC', { dateStyle: 'medium', timeStyle: 'short' });
  const notice = transferNotice(transfer, heldUntil, en);
  const awaiting = transfer.evidenceStatus === 'awaiting_evidence' && order.paymentStatus === 'pending';
  const parsed = readTransferReference(reference, en);

  return (
    <Paper component="section" aria-labelledby="order-bank-transfer" variant="outlined" sx={{ p: 3, borderRadius: 3 }}>
      <Stack spacing={2}>
        <Typography id="order-bank-transfer" component="h2" variant="h5" fontWeight={800}>{en ? 'Bank transfer' : 'Transferencia bancaria'}</Typography>
        {notice && <Alert severity={notice.severity}>{notice.text}</Alert>}
        {awaiting && <>
          <Typography>
            {en ? 'Transfer exactly ' : 'Transfiere exactamente '}<strong>{formatMerchMoney(transfer.amountMinor, transfer.currency)}</strong>
            {en ? ' and write this reference: ' : ' y escribe esta referencia: '}<strong>{transfer.paymentReference}</strong>
          </Typography>
          <Typography sx={{ whiteSpace: 'pre-line' }}>{transfer.instructions}</Typography>
          <Typography variant="body2" color="text.secondary">
            {en
              ? `Report your transfer before ${heldUntil}. After that the items are released and the order closes.`
              : `Avísanos de tu transferencia antes del ${heldUntil}. Después los productos se liberan y el pedido se cierra.`}
          </Typography>
          <Stack
            component="form"
            noValidate
            aria-label={en ? 'Report your transfer' : 'Avisar de tu transferencia'}
            direction={{ xs: 'column', sm: 'row' }}
            spacing={1.5}
            alignItems={{ sm: 'flex-start' }}
            onSubmit={(event) => {
              event.preventDefault();
              setTouched(true);
              if (parsed.reference && !report.isPending) report.mutate(parsed.reference);
            }}
          >
            <TextField
              required
              size="small"
              label={en ? 'Receipt or reference number' : 'Número de comprobante o referencia'}
              value={reference}
              onChange={(event) => setReference(event.target.value)}
              onBlur={() => setTouched(true)}
              error={touched && Boolean(parsed.error)}
              helperText={touched ? parsed.error : null}
              inputProps={{ maxLength: 120 }}
            />
            <Button type="submit" variant="contained" disabled={report.isPending}>
              {report.isPending ? (en ? 'Sending…' : 'Enviando…') : (en ? 'I made the transfer' : 'Ya hice la transferencia')}
            </Button>
          </Stack>
          {report.isError && <Alert severity="error">{en ? 'Your notice could not be saved. Reload and try again.' : 'No se pudo guardar tu aviso. Recarga e inténtalo de nuevo.'}</Alert>}
        </>}
        {transfer.evidenceStatus === 'awaiting_evidence' && order.paymentStatus !== 'pending' && <Alert severity="warning">
          {en
            ? 'This order closed before a transfer was reported. If you did transfer, report a problem below and we will help you.'
            : 'Este pedido se cerró antes de recibir el aviso de una transferencia. Si sí transferiste, registra una incidencia abajo y te ayudamos.'}
        </Alert>}
        {transfer.customerReference && <Typography variant="body2" color="text.secondary">{en ? 'Reference you reported: ' : 'Referencia que nos diste: '}{transfer.customerReference}</Typography>}
      </Stack>
    </Paper>
  );
}
