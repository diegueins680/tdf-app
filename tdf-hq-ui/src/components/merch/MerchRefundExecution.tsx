import { useState } from 'react';
import { useMutation } from '@tanstack/react-query';
import { Alert, Button, Stack, TextField, Typography } from '@mui/material';
import { Merch, createMerchIdempotencyKey, type MerchRefund } from '../../api/merch';
import { formatMerchMoney, localDateTimeInputDefault } from '../../utils/merch';

export type RefundNextStep = 'send' | 'readback' | 'reference' | 'receipt' | 'done' | 'none';

type RefundProgress = Pick<MerchRefund, 'status' | 'executionAvailable' | 'readbackAvailable' | 'providerReferenceNeeded' | 'receiptRequired'>;

/** What staff can do next with a refund, from what the server reports. */
export const refundNextStep = (refund: RefundProgress): RefundNextStep => {
  if (refund.status === 'succeeded') return 'done';
  if (refund.executionAvailable) return 'send';
  if (refund.readbackAvailable) return 'readback';
  if (refund.providerReferenceNeeded) return 'reference';
  if (refund.receiptRequired) return 'receipt';
  return 'none';
};

export const paypalRefundIdLooksValid = (value: string) => /^[A-Za-z0-9._-]{1,256}$/.test(value.trim());
export const refundReceiptReferenceLooksValid = (value: string) => /^[A-Za-z0-9._-]{3,160}$/.test(value.trim());

const failure = (error: unknown) => (error instanceof Error ? error.message : '');

export default function MerchRefundExecution({ refund, language, onChanged }: { refund: MerchRefund; language: 'es' | 'en'; onChanged: () => void }) {
  const en = language === 'en';
  const step = refundNextStep(refund);
  const amount = formatMerchMoney(refund.amountMinor, refund.currency);
  const [providerRefundId, setProviderRefundId] = useState('');
  const [file, setFile] = useState<File | null>(null);
  const [refundedAt, setRefundedAt] = useState(() => localDateTimeInputDefault(new Date(), refund.createdAt));
  const [externalReference, setExternalReference] = useState('');
  const [notes, setNotes] = useState('');
  const [idempotencyKey] = useState(() => createMerchIdempotencyKey('refund-receipt'));
  const options = { onSettled: onChanged };
  const send = useMutation({ mutationFn: () => Merch.executeAdminRefund(refund.id), ...options });
  const readback = useMutation({ mutationFn: () => Merch.reconcileAdminRefund(refund.id), ...options });
  const reference = useMutation({ mutationFn: () => Merch.recordAdminRefundProviderReference(refund.id, providerRefundId.trim()), ...options });
  const receipt = useMutation({
    mutationFn: () => Merch.recordAdminRefundManualEvidence(refund.id, file!, new Date(refundedAt).toISOString(), externalReference.trim(), notes.trim() || null, idempotencyKey),
    ...options,
  });
  const error = send.error ?? readback.error ?? reference.error ?? receipt.error;

  return <Stack spacing={1.5} role="group" aria-label={`${en ? 'Execution of refund' : 'Ejecución del reembolso'} ${refund.orderNumber}`}>
    {step === 'done' && <Alert severity="success">
      {refund.rail === 'paypal'
        ? (en ? `PayPal confirmed this refund of ${amount}.` : `PayPal confirmó este reembolso de ${amount}.`)
        : (en ? `Refund of ${amount} made outside TDF; receipt recorded` : `Reembolso de ${amount} hecho fuera de TDF; comprobante registrado`)
          + (refund.manualEvidence ? ` ${en ? 'by' : 'por'} ${refund.manualEvidence.submittedByName} (${refund.manualEvidence.externalReference}).` : '.')}
      {refund.rail === 'paypal' && (refund.providerFeeRefundedMinor == null
        ? (en ? ' PayPal did not say whether it returned any of its fee.' : ' PayPal no indicó si devolvió parte de su comisión.')
        : ` ${en ? 'PayPal fee returned' : 'Comisión de PayPal devuelta'}: ${formatMerchMoney(refund.providerFeeRefundedMinor, refund.currency)}.`)}
      {refund.settlementStatus === 'adjusted' && (en
        ? ` The order was already paid to the seller. Commission returned so far: ${formatMerchMoney(refund.commissionReversedMinor, refund.currency)}. Recover the refunded amount from the seller in the next settlement.`
        : ` El pedido ya se había pagado al vendedor. Comisión devuelta hasta ahora: ${formatMerchMoney(refund.commissionReversedMinor, refund.currency)}. Recupera el monto reembolsado en la próxima liquidación del vendedor.`)}
    </Alert>}

    {step === 'none' && refund.status === 'requested' && <Alert severity="info">
      {en ? 'Nothing is sent until a different person approves this request.' : 'No se envía nada hasta que otra persona apruebe esta solicitud.'}
    </Alert>}

    {step === 'send' && <>
      <Alert severity="warning">
        {en
          ? `This sends ${amount} back to the buyer through PayPal. It is sent once: if PayPal's answer is lost, the refund stays on hold for review and is never sent again automatically. The requester cannot do this.`
          : `Esto devuelve ${amount} al comprador por PayPal. Se envía una sola vez: si la respuesta de PayPal se pierde, el reembolso queda en espera de revisión y nunca se reenvía automáticamente. Quien lo solicitó no puede hacerlo.`}
      </Alert>
      <Button variant="contained" color="warning" sx={{ alignSelf: 'flex-start' }} disabled={send.isPending} onClick={() => send.mutate()}>
        {en ? `Send ${amount} refund to PayPal` : `Enviar reembolso de ${amount} a PayPal`}
      </Button>
    </>}

    {step === 'readback' && <>
      <Alert severity="info">
        {en
          ? `PayPal named this refund (${refund.providerRefundId ?? ''}). It counts once PayPal's own record is read and matches. Nothing is sent again.`
          : `PayPal identificó este reembolso (${refund.providerRefundId ?? ''}). Cuenta cuando el registro de PayPal se lee y coincide. No se envía nada de nuevo.`}
      </Alert>
      <Button variant="outlined" sx={{ alignSelf: 'flex-start' }} disabled={readback.isPending} onClick={() => readback.mutate()}>
        {en ? 'Check the refund in PayPal' : 'Comprobar el reembolso en PayPal'}
      </Button>
    </>}

    {step === 'reference' && <>
      <Alert severity="error">
        {en
          ? `Nobody knows yet whether PayPal received this refund of ${amount}. It stays on hold and will not be sent again. If it shows in PayPal, record its refund ID below so it can be checked against PayPal's own record. If it does not show, do not make another refund: the request may still be on its way. Leave it on hold and ask an administrator to reconcile it with PayPal.`
          : `Todavía nadie sabe si PayPal recibió este reembolso de ${amount}. Queda en espera y no se volverá a enviar. Si aparece en PayPal, registra abajo su ID de reembolso para comprobarlo con el registro de PayPal. Si no aparece, no hagas otro reembolso: la solicitud puede seguir en camino. Déjalo en espera y pide a un administrador que lo concilie con PayPal.`}
      </Alert>
      <TextField label={en ? 'PayPal refund ID' : 'ID del reembolso en PayPal'} value={providerRefundId} inputProps={{ maxLength: 256 }}
        onChange={(event) => setProviderRefundId(event.target.value)}
        error={providerRefundId.trim() !== '' && !paypalRefundIdLooksValid(providerRefundId)} />
      <Button variant="outlined" sx={{ alignSelf: 'flex-start' }} disabled={!paypalRefundIdLooksValid(providerRefundId) || reference.isPending} onClick={() => reference.mutate()}>
        {en ? 'Record PayPal refund ID' : 'Registrar ID del reembolso'}
      </Button>
    </>}

    {step === 'receipt' && <Stack component="form" spacing={1.5} onSubmit={(event) => { event.preventDefault(); receipt.mutate(); }}>
      <Alert severity="warning">
        {en
          ? `This payment method is refunded outside TDF. Return ${amount} to the buyer first (bank transfer, or the card provider's own panel), then record the receipt here. This form moves no money, and the requester cannot record it.`
          : `Este medio de pago se reembolsa fuera de TDF. Primero devuelve ${amount} al comprador (transferencia bancaria o el panel del proveedor de tarjetas) y luego registra aquí el comprobante. Este formulario no mueve dinero, y quien solicitó el reembolso no puede registrarlo.`}
      </Alert>
      <Button component="label" variant="outlined" sx={{ alignSelf: 'flex-start' }}>
        {file?.name ?? (en ? 'Choose JPEG/PNG receipt' : 'Elegir comprobante JPEG/PNG')}
        <input hidden type="file" accept="image/jpeg,image/png" aria-label={en ? 'Refund receipt' : 'Comprobante del reembolso'} onChange={(event) => setFile(event.target.files?.[0] ?? null)} />
      </Button>
      <TextField required type="datetime-local" InputLabelProps={{ shrink: true }} label={en ? 'When the refund was made' : 'Cuándo se hizo el reembolso'} value={refundedAt} onChange={(event) => setRefundedAt(event.target.value)} />
      <TextField required inputProps={{ maxLength: 160 }} label={en ? 'Bank or provider reference' : 'Referencia del banco o proveedor'} value={externalReference}
        onChange={(event) => setExternalReference(event.target.value)}
        error={externalReference.trim() !== '' && !refundReceiptReferenceLooksValid(externalReference)}
        helperText={en ? 'Letters, digits, dots, hyphens and underscores. Each reference is used once.' : 'Letras, dígitos, puntos, guiones y guiones bajos. Cada referencia se usa una sola vez.'} />
      <TextField multiline minRows={2} inputProps={{ maxLength: 2000 }} label={en ? 'Note (optional)' : 'Nota (opcional)'} value={notes} onChange={(event) => setNotes(event.target.value)} />
      <Button type="submit" variant="contained" sx={{ alignSelf: 'flex-start' }} disabled={!file || !refundedAt || !refundReceiptReferenceLooksValid(externalReference) || (notes.trim() !== '' && notes.trim().length < 3) || receipt.isPending}>
        {en ? 'Record refund receipt' : 'Registrar comprobante del reembolso'}
      </Button>
    </Stack>}

    {refund.failureCode && step !== 'done' && <Typography variant="caption" color="text.secondary">
      {en ? 'Under reconciliation' : 'En conciliación'}: {refund.failureCode}
    </Typography>}
    {error != null && <Alert severity="error" role="alert">
      {en ? 'The refund did not change: ' : 'El reembolso no cambió: '}{failure(error)}
    </Alert>}
  </Stack>;
}
