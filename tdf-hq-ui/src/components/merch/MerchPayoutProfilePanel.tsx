import { useEffect, useState } from 'react';
import { useMutation, useQuery } from '@tanstack/react-query';
import { Alert, Button, Checkbox, Chip, FormControlLabel, MenuItem, Paper, Stack, TextField, Typography } from '@mui/material';
import { Merch, type MerchPayoutProfile, type MerchPayoutProfileRequest } from '../../api/merch';
import { validCedula, validRuc } from '../payments/HostedProviderCheckout';

// MKT-MERCH-PAYOUT-001: who invoices the buyer and which account TDF pays.

export const emptyPayoutForm = () => ({
  taxRegime: 'rimpe_emprendedor' as MerchPayoutProfileRequest['taxRegime'],
  taxId: '', legalName: '', bankName: '',
  accountType: 'savings' as MerchPayoutProfileRequest['accountType'],
  accountNumber: '', accountHolderName: '', accountHolderId: '', accepted: false,
});
export type PayoutForm = ReturnType<typeof emptyPayoutForm>;

const digits = (raw: string) => raw.replace(/\D/g, '');

/** Reads the form into a request, or says in the seller's language what is missing. */
export function readPayoutForm(form: PayoutForm, language: 'es' | 'en'): { request: MerchPayoutProfileRequest | null; error: string | null } {
  const en = language === 'en';
  const fail = (es: string, english: string) => ({ request: null, error: en ? english : es });
  const taxId = digits(form.taxId), accountNumber = digits(form.accountNumber), accountHolderId = digits(form.accountHolderId);
  if (!validRuc(taxId) || !taxId.endsWith('001')) return fail('Ingresa un RUC válido de 13 dígitos.', 'Enter a valid 13-digit RUC.');
  if (form.legalName.trim().length < 3) return fail('Escribe el nombre o razón social como consta en tu RUC.', 'Enter the legal name as it appears on your RUC.');
  if (form.bankName.trim().length < 2) return fail('Escribe el nombre de tu banco o cooperativa.', 'Enter the name of your bank or cooperative.');
  if (accountNumber.length < 6 || accountNumber.length > 20) return fail('El número de cuenta debe tener entre 6 y 20 dígitos.', 'The account number needs 6 to 20 digits.');
  if (form.accountHolderName.trim().length < 3) return fail('Escribe el nombre de quien es titular de la cuenta.', 'Enter the account holder’s name.');
  if (!validCedula(accountHolderId) && !validRuc(accountHolderId)) return fail('Ingresa la cédula o el RUC de quien es titular de la cuenta.', 'Enter the account holder’s cédula or RUC.');
  if (!form.accepted) return fail('Confirma que tú vendes y facturas tus productos.', 'Confirm that you sell and invoice your products.');
  return {
    request: {
      taxRegime: form.taxRegime, taxId, legalName: form.legalName.trim(), bankName: form.bankName.trim(),
      accountType: form.accountType, accountNumber, accountHolderName: form.accountHolderName.trim(), accountHolderId,
      sellerOfRecordAccepted: true,
    },
    error: null,
  };
}

const regimes: readonly [MerchPayoutProfileRequest['taxRegime'], string, string][] = [
  ['rimpe_negocio_popular', 'RIMPE – Negocio popular', 'RIMPE – Negocio popular'],
  ['rimpe_emprendedor', 'RIMPE – Emprendedor', 'RIMPE – Emprendedor'],
  ['ruc_general', 'Régimen general', 'General regime'],
];

interface Props { storeId: string; language: 'es' | 'en'; onChanged?: () => void }

export default function MerchPayoutProfilePanel({ storeId, language, onChanged }: Props) {
  const en = language === 'en';
  const [form, setForm] = useState<PayoutForm>(emptyPayoutForm);
  const [editing, setEditing] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const profile = useQuery({ queryKey: ['merch-payout-profile', storeId], queryFn: () => Merch.payoutProfile(storeId), retry: false });
  const save = useMutation({
    mutationFn: (request: MerchPayoutProfileRequest) => Merch.savePayoutProfile(storeId, request),
    onSuccess: async () => { setEditing(false); setForm(emptyPayoutForm()); await profile.refetch(); onChanged?.(); },
  });
  useEffect(() => { setEditing(false); setForm(emptyPayoutForm()); setError(null); }, [storeId]);

  const current: MerchPayoutProfile | undefined = profile.data;
  const missing = current?.status === 'missing';
  const showForm = editing || missing;
  const set = <K extends keyof PayoutForm>(key: K, value: PayoutForm[K]) => { setForm((previous) => ({ ...previous, [key]: value })); setError(null); };
  const submit = (event: React.FormEvent) => {
    event.preventDefault();
    if (save.isPending) return;
    const read = readPayoutForm(form, language);
    setError(read.error);
    if (read.request) save.mutate(read.request);
  };
  // The account number comes back masked, so editing starts it empty: the seller types the account again.
  const startEditing = () => {
    if (!current || current.status === 'missing') return;
    setForm({
      taxRegime: current.taxRegime ?? 'rimpe_emprendedor', taxId: current.taxId ?? '', legalName: current.legalName ?? '',
      bankName: current.bankName ?? '', accountType: current.accountType ?? 'savings', accountNumber: '',
      accountHolderName: current.accountHolderName ?? '', accountHolderId: current.accountHolderId ?? '', accepted: false,
    });
    setEditing(true);
  };

  return (
    <Paper id="merch-seller-payout" component="section" aria-labelledby="merch-payout-title" variant="outlined" sx={{ p: 3, borderRadius: 3 }}>
      <Stack spacing={2}>
        <Stack direction="row" spacing={1} alignItems="center" flexWrap="wrap" useFlexGap>
          <Typography id="merch-payout-title" component="h2" variant="h5" fontWeight={800}>{en ? 'Invoicing and payout details' : 'Datos de facturación y pago'}</Typography>
          {current?.status === 'verified' && <Chip size="small" color="success" label={en ? 'Verified' : 'Verificados'} />}
          {current?.status === 'submitted' && <Chip size="small" color="warning" label={en ? 'Waiting for TDF to verify' : 'TDF los está verificando'} />}
        </Stack>
        <Typography variant="body2" color="text.secondary">
          {en
            ? 'You sell and invoice your products with your own RUC. TDF collects the payment for you and transfers what you sold to this account, less the payment processor’s cost and TDF’s commission. TDF invoices you only its commission.'
            : 'Tú vendes y facturas tus productos con tu propio RUC. TDF cobra por ti y te transfiere lo vendido a esta cuenta, menos el costo del procesador de pagos y la comisión de TDF. TDF te factura solo su comisión.'}
        </Typography>
        {profile.isError && <Alert severity="error" action={<Button onClick={() => void profile.refetch()}>{en ? 'Try again' : 'Reintentar'}</Button>}>{en ? 'We could not load these details.' : 'No pudimos cargar estos datos.'}</Alert>}
        {current && !missing && !showForm && <Stack spacing={0.5}>
          <Typography>{current.legalName} · RUC {current.taxId}</Typography>
          <Typography>{current.bankName} · {current.accountType === 'checking' ? (en ? 'Checking' : 'Corriente') : (en ? 'Savings' : 'Ahorros')} · {current.accountNumber}</Typography>
          <Typography color="text.secondary">{en ? 'Account holder' : 'Titular'}: {current.accountHolderName}</Typography>
          <Button variant="outlined" onClick={startEditing} sx={{ alignSelf: 'flex-start', mt: 1 }}>{en ? 'Change details' : 'Cambiar datos'}</Button>
        </Stack>}
        {current && showForm && <Stack component="form" noValidate spacing={2} onSubmit={submit}>
          {editing && <Alert severity="info">{en ? 'After a change, TDF verifies the details again before your next payout. Type the full account number again.' : 'Después de un cambio, TDF vuelve a verificar los datos antes de tu próximo pago. Escribe otra vez el número de cuenta completo.'}</Alert>}
          <TextField select label={en ? 'Tax regime' : 'Régimen tributario'} value={form.taxRegime} onChange={(event) => set('taxRegime', event.target.value as PayoutForm['taxRegime'])}>
            {regimes.map(([value, es, english]) => <MenuItem key={value} value={value}>{en ? english : es}</MenuItem>)}
          </TextField>
          <TextField required label="RUC" value={form.taxId} inputProps={{ inputMode: 'numeric', maxLength: 13 }} onChange={(event) => set('taxId', digits(event.target.value))} />
          <TextField required label={en ? 'Legal name on your RUC' : 'Nombre o razón social de tu RUC'} value={form.legalName} inputProps={{ maxLength: 160 }} onChange={(event) => set('legalName', event.target.value)} />
          <TextField required label={en ? 'Bank or cooperative' : 'Banco o cooperativa'} value={form.bankName} inputProps={{ maxLength: 80 }} onChange={(event) => set('bankName', event.target.value)} />
          <TextField select label={en ? 'Account type' : 'Tipo de cuenta'} value={form.accountType} onChange={(event) => set('accountType', event.target.value as PayoutForm['accountType'])}>
            <MenuItem value="savings">{en ? 'Savings' : 'Ahorros'}</MenuItem>
            <MenuItem value="checking">{en ? 'Checking' : 'Corriente'}</MenuItem>
          </TextField>
          <TextField required label={en ? 'Account number' : 'Número de cuenta'} value={form.accountNumber} inputProps={{ inputMode: 'numeric', maxLength: 20 }} onChange={(event) => set('accountNumber', digits(event.target.value))} />
          <TextField required label={en ? 'Account holder' : 'Titular de la cuenta'} value={form.accountHolderName} inputProps={{ maxLength: 160 }} onChange={(event) => set('accountHolderName', event.target.value)} />
          <TextField required label={en ? 'Holder’s cédula or RUC' : 'Cédula o RUC del titular'} value={form.accountHolderId} inputProps={{ inputMode: 'numeric', maxLength: 13 }} onChange={(event) => set('accountHolderId', digits(event.target.value))} />
          <FormControlLabel control={<Checkbox checked={form.accepted} onChange={(event) => set('accepted', event.target.checked)} />}
            label={en ? 'I sell these products and I issue the invoice to each buyer.' : 'Yo vendo estos productos y emito la factura a cada persona que compra.'} />
          {error && <Alert severity="error">{error}</Alert>}
          {save.isError && <Alert severity="error">{en ? 'The details could not be saved. Check them and try again.' : 'No se pudieron guardar los datos. Revísalos e inténtalo de nuevo.'}</Alert>}
          <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
            <Button type="submit" variant="contained" disabled={save.isPending}>{save.isPending ? (en ? 'Saving…' : 'Guardando…') : (en ? 'Save details' : 'Guardar datos')}</Button>
            {editing && <Button onClick={() => { setEditing(false); setError(null); }} disabled={save.isPending}>{en ? 'Cancel' : 'Cancelar'}</Button>}
          </Stack>
        </Stack>}
      </Stack>
    </Paper>
  );
}
