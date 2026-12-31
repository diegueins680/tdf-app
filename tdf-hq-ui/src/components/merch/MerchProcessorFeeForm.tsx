import { useState } from 'react';
import { useMutation } from '@tanstack/react-query';
import { Alert, Button, Stack, TextField, Typography } from '@mui/material';
import { Merch, type MerchProcessorFeeStatus } from '../../api/merch';
import { formatMerchMoney, readMerchMoneyInput } from '../../utils/merch';

export const processorFeeStatusLabel = (status: MerchProcessorFeeStatus, language: 'es' | 'en') => {
  const labels: Record<MerchProcessorFeeStatus, readonly [string, string]> = {
    unknown: ['sin registrar', 'not recorded'],
    provider_reported: ['informado por el medio de pago', 'reported by the payment method'],
    staff_recorded: ['registrado por el equipo', 'recorded by staff'],
    no_fee: ['sin costo (transferencia)', 'none (bank transfer)'],
  };
  return labels[status][language === 'en' ? 1 : 0];
};

/** Staff may record or correct a cost only while no payment method reported it. */
export const processorFeeEditable = (status: MerchProcessorFeeStatus) => status === 'unknown' || status === 'staff_recorded';

interface FeeOrder { id: string; orderNumber: string; currency: string; processorFeeMinor: number; processorFeeStatus: MerchProcessorFeeStatus }

export default function MerchProcessorFeeForm({ order, language, onRecorded }: { order: FeeOrder; language: 'es' | 'en'; onRecorded: () => void }) {
  const en = language === 'en';
  const [amount, setAmount] = useState('');
  const [evidenceReference, setEvidenceReference] = useState('');
  const parsed = readMerchMoneyInput(amount, language, { required: true });
  const record = useMutation({
    mutationFn: () => Merch.recordOrderProcessorFee(order.id, { amountMinor: parsed.minor!, evidenceReference: evidenceReference.trim() }),
    onSuccess: () => { setAmount(''); setEvidenceReference(''); onRecorded(); },
  });
  const unknown = order.processorFeeStatus === 'unknown';

  return <Stack spacing={1} sx={{ pb: 1 }} role="group" aria-label={`${en ? 'Processor cost of' : 'Costo del procesador de'} ${order.orderNumber}`}>
    <Typography variant="body2" color={unknown ? 'error' : 'text.secondary'}>
      {unknown
        ? (en ? 'Processor cost not recorded. This order cannot enter a settlement until it is. Read it from the provider\'s statement; enter 0 only if the statement shows no charge.'
          : 'Costo del procesador sin registrar. Este pedido no puede entrar en una liquidación hasta registrarlo. Tómalo del estado de cuenta del proveedor; ingresa 0 solo si el estado de cuenta no muestra cobro.')
        : `${en ? 'Processor cost' : 'Costo del procesador'}: ${formatMerchMoney(order.processorFeeMinor, order.currency)} (${processorFeeStatusLabel(order.processorFeeStatus, language)})`}
    </Typography>
    {processorFeeEditable(order.processorFeeStatus) && <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ sm: 'flex-start' }}>
      <TextField size="small" label={`${en ? 'Processor cost of' : 'Costo del procesador de'} ${order.orderNumber}`} value={amount} inputProps={{ inputMode: 'decimal' }}
        onChange={(event) => setAmount(event.target.value)} error={amount !== '' && parsed.error !== null} helperText={amount !== '' ? parsed.error : undefined} />
      <TextField size="small" label={en ? 'Statement or batch reference' : 'Referencia del estado de cuenta o lote'} value={evidenceReference} inputProps={{ maxLength: 160 }}
        onChange={(event) => setEvidenceReference(event.target.value)} />
      <Button variant="outlined" disabled={parsed.minor === null || parsed.error !== null || evidenceReference.trim().length < 3 || record.isPending} onClick={() => record.mutate()}>
        {unknown ? (en ? 'Record cost' : 'Registrar costo') : (en ? 'Correct cost' : 'Corregir costo')}
      </Button>
    </Stack>}
    {record.isError && <Alert severity="error" role="alert">
      {en ? 'The cost was not recorded: ' : 'El costo no se registró: '}{record.error instanceof Error ? record.error.message : ''}
    </Alert>}
  </Stack>;
}
