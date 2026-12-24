import { useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Button, Chip, MenuItem, Paper, Stack, TextField, Typography } from '@mui/material';
import { Merch, type MerchDiscountCode, type MerchDiscountCodeRequest } from '../../api/merch';
import { formatMerchMoney, readMerchIntegerInput, readMerchMoneyInput } from '../../utils/merch';

const emptyForm = () => ({ code: '', kind: 'percent' as 'percent' | 'fixed', percent: '10', amount: '', startsOn: '', endsOn: '', maxRedemptions: '', minSubtotal: '' });
type Form = ReturnType<typeof emptyForm>;

export const normalizeDiscountCodeInput = (raw: string) => raw.toUpperCase().replace(/[^A-Z0-9-]/g, '').slice(0, 32);

/** What a code gives, in words a seller and a buyer both read the same way. */
export const describeDiscount = (code: Pick<MerchDiscountCode, 'kind' | 'percentBps' | 'amountMinor'>, language: 'es' | 'en') =>
  code.kind === 'percent'
    ? `${(code.percentBps ?? 0) / 100}%`
    : `${formatMerchMoney(code.amountMinor ?? 0, 'USD', language === 'en' ? 'en-US' : 'es-EC')}`;

/**
 * Reads the form into a request. Dates are whole local days: a code starts at
 * the beginning of its first day and stops at the end of its last one.
 */
export function readDiscountForm(form: Form, language: 'es' | 'en'): { request: MerchDiscountCodeRequest | null; error: string | null } {
  const en = language === 'en';
  if (form.code.length < 3) return { request: null, error: en ? 'The code needs at least 3 characters.' : 'El código necesita al menos 3 caracteres.' };
  const request: MerchDiscountCodeRequest = { code: form.code, kind: form.kind };
  if (form.kind === 'percent') {
    const percent = readMerchIntegerInput(form.percent, language, 1, 100);
    if (percent.value === null) return { request: null, error: en ? 'Enter a whole percentage from 1 to 100.' : 'Ingresa un porcentaje entero entre 1 y 100.' };
    request.percentBps = percent.value * 100;
  } else {
    const amount = readMerchMoneyInput(form.amount, language, { required: true, positive: true });
    if (amount.error || amount.minor === null) return { request: null, error: amount.error ?? '' };
    request.amountMinor = amount.minor;
  }
  if (form.maxRedemptions.trim()) {
    const cap = readMerchIntegerInput(form.maxRedemptions, language, 1, 1000000);
    if (cap.value === null) return { request: null, error: cap.error };
    request.maxRedemptions = cap.value;
  }
  if (form.minSubtotal.trim()) {
    const minimum = readMerchMoneyInput(form.minSubtotal, language);
    if (minimum.error) return { request: null, error: minimum.error };
    request.minSubtotalMinor = minimum.minor ?? 0;
  }
  const startsAt = form.startsOn ? new Date(`${form.startsOn}T00:00:00`) : null;
  const endsAt = form.endsOn ? new Date(`${form.endsOn}T23:59:59`) : null;
  if (startsAt && endsAt && endsAt <= startsAt) return { request: null, error: en ? 'The last day must be on or after the first day.' : 'El último día debe ser igual o posterior al primero.' };
  if (startsAt) request.startsAt = startsAt.toISOString();
  if (endsAt) request.endsAt = endsAt.toISOString();
  return { request, error: null };
}

const codeState = (code: MerchDiscountCode, now: Date, language: 'es' | 'en'): { label: string; color: 'success' | 'default' | 'warning' } => {
  const en = language === 'en';
  if (!code.active) return { label: en ? 'Off' : 'Apagado', color: 'default' };
  if (code.endsAt && new Date(code.endsAt) <= now) return { label: en ? 'Ended' : 'Terminó', color: 'default' };
  if (code.maxRedemptions != null && code.uses >= code.maxRedemptions) return { label: en ? 'Used up' : 'Agotado', color: 'default' };
  if (code.startsAt && new Date(code.startsAt) > now) return { label: en ? 'Not started' : 'Aún no empieza', color: 'warning' };
  return { label: en ? 'Active' : 'Activo', color: 'success' };
};

/** MKT-MERCH-DISCOUNT-001: a store's own discount codes. */
export default function MerchDiscountCodesPanel({ storeId, canEdit, language, onChanged }: { storeId: string; canEdit: boolean; language: 'es' | 'en'; onChanged?: () => void }) {
  const en = language === 'en';
  const client = useQueryClient();
  const [form, setForm] = useState<Form>(emptyForm);
  const [formError, setFormError] = useState<string | null>(null);
  const codes = useQuery({ queryKey: ['merch-discount-codes', storeId], queryFn: () => Merch.discountCodes(storeId), enabled: canEdit, retry: false });
  const refresh = () => { void client.invalidateQueries({ queryKey: ['merch-discount-codes', storeId] }); onChanged?.(); };
  const create = useMutation({ mutationFn: (request: MerchDiscountCodeRequest) => Merch.createDiscountCode(storeId, request), onSuccess: () => { setForm(emptyForm()); refresh(); } });
  const toggle = useMutation({ mutationFn: ({ id, active }: { id: string; active: boolean }) => Merch.setDiscountCodeActive(storeId, id, active), onSuccess: refresh });
  const now = new Date();
  const locale = en ? 'en-US' : 'es-EC';
  const day = (value?: string | null) => (value ? new Date(value).toLocaleDateString(locale) : null);

  return (
    <Paper id="merch-seller-discounts" variant="outlined" sx={{ p: { xs: 2, sm: 3 }, borderRadius: 3 }}>
      <Stack spacing={2}>
        <Typography component="h2" variant="h5" fontWeight={800}>{en ? 'Discount codes' : 'Códigos de descuento'}</Typography>
        <Alert severity="info">{en
          ? 'You pay for the discount: it comes off your product price, never off delivery. TDF charges its commission on what is left. A code cannot be edited after you create it; switch it off and create another.'
          : 'El descuento lo asumes tú: se resta del precio de tus productos, nunca de la entrega. TDF cobra su comisión sobre lo que queda. Un código no se puede editar después de crearlo; apágalo y crea otro.'}</Alert>
        {!canEdit && <Alert severity="warning">{en ? 'Only someone with store settings access can manage discount codes.' : 'Solo quien tiene acceso a la configuración de la tienda puede gestionar los códigos.'}</Alert>}
        {codes.isError && <Alert severity="error">{en ? 'The codes could not be loaded.' : 'No se pudieron cargar los códigos.'}</Alert>}
        <Stack spacing={1}>
          {codes.data?.map((code) => {
            const state = codeState(code, now, language);
            const details = [
              code.maxRedemptions != null ? (en ? `${code.uses} of ${code.maxRedemptions} uses` : `${code.uses} de ${code.maxRedemptions} usos`) : (en ? `${code.uses} uses` : `${code.uses} usos`),
              code.minSubtotalMinor > 0 ? (en ? `minimum ${formatMerchMoney(code.minSubtotalMinor, 'USD', locale)}` : `mínimo ${formatMerchMoney(code.minSubtotalMinor, 'USD', locale)}`) : null,
              day(code.startsAt) ? (en ? `from ${day(code.startsAt)}` : `desde ${day(code.startsAt)}`) : null,
              day(code.endsAt) ? (en ? `until ${day(code.endsAt)}` : `hasta ${day(code.endsAt)}`) : null,
            ].filter(Boolean).join(' · ');
            return (
              <Stack key={code.id} direction={{ xs: 'column', sm: 'row' }} spacing={1} justifyContent="space-between" alignItems={{ sm: 'center' }}>
                <Stack>
                  <Stack direction="row" spacing={1} alignItems="center"><Typography fontWeight={800} sx={{ fontFamily: 'monospace' }}>{code.code}</Typography><Typography>{describeDiscount(code, language)}</Typography><Chip size="small" color={state.color} label={state.label} /></Stack>
                  <Typography variant="body2" color="text.secondary">{details}</Typography>
                </Stack>
                {canEdit && <Button size="small" disabled={toggle.isPending} onClick={() => toggle.mutate({ id: code.id, active: !code.active })}>{code.active ? (en ? 'Switch off' : 'Apagar') : (en ? 'Switch on' : 'Encender')}</Button>}
              </Stack>
            );
          })}
          {codes.data?.length === 0 && <Typography color="text.secondary">{en ? 'No codes yet.' : 'Todavía no hay códigos.'}</Typography>}
        </Stack>
        {canEdit && <Stack component="form" spacing={2} aria-label={en ? 'New discount code' : 'Nuevo código de descuento'} onSubmit={(event) => {
          event.preventDefault();
          const read = readDiscountForm(form, language);
          setFormError(read.error);
          if (read.request) create.mutate(read.request);
        }}>
          <Typography component="h3" variant="subtitle1" fontWeight={800}>{en ? 'New code' : 'Nuevo código'}</Typography>
          <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
            <TextField required fullWidth label={en ? 'Code' : 'Código'} value={form.code} helperText={en ? 'What buyers type, e.g. FRIENDS10.' : 'Lo que escribe quien compra, por ejemplo AMIGOS10.'} onChange={(event) => setForm({ ...form, code: normalizeDiscountCodeInput(event.target.value) })} />
            <TextField select fullWidth label={en ? 'Type' : 'Tipo'} value={form.kind} onChange={(event) => setForm({ ...form, kind: event.target.value as Form['kind'] })}>
              <MenuItem value="percent">{en ? 'Percentage' : 'Porcentaje'}</MenuItem>
              <MenuItem value="fixed">{en ? 'Fixed amount' : 'Monto fijo'}</MenuItem>
            </TextField>
            {form.kind === 'percent'
              ? <TextField required fullWidth inputProps={{ inputMode: 'numeric' }} label={en ? 'Percentage off' : 'Porcentaje de descuento'} value={form.percent} onChange={(event) => setForm({ ...form, percent: event.target.value })} />
              : <TextField required fullWidth inputProps={{ inputMode: 'decimal' }} label={en ? 'Amount off (USD)' : 'Monto de descuento (USD)'} value={form.amount} onChange={(event) => setForm({ ...form, amount: event.target.value })} />}
          </Stack>
          <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
            <TextField fullWidth type="date" InputLabelProps={{ shrink: true }} label={en ? 'First day (optional)' : 'Primer día (opcional)'} value={form.startsOn} onChange={(event) => setForm({ ...form, startsOn: event.target.value })} />
            <TextField fullWidth type="date" InputLabelProps={{ shrink: true }} label={en ? 'Last day (optional)' : 'Último día (opcional)'} value={form.endsOn} onChange={(event) => setForm({ ...form, endsOn: event.target.value })} />
          </Stack>
          <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
            <TextField fullWidth inputProps={{ inputMode: 'numeric' }} label={en ? 'Maximum uses (optional)' : 'Usos máximos (opcional)'} value={form.maxRedemptions} onChange={(event) => setForm({ ...form, maxRedemptions: event.target.value })} />
            <TextField fullWidth inputProps={{ inputMode: 'decimal' }} label={en ? 'Minimum purchase in USD (optional)' : 'Compra mínima en USD (opcional)'} value={form.minSubtotal} onChange={(event) => setForm({ ...form, minSubtotal: event.target.value })} />
          </Stack>
          {formError && <Alert severity="error">{formError}</Alert>}
          {create.isError && <Alert severity="error">{create.error instanceof Error ? create.error.message : 'Error'}</Alert>}
          <Button type="submit" variant="contained" sx={{ alignSelf: 'flex-start' }} disabled={create.isPending}>{en ? 'Create code' : 'Crear código'}</Button>
        </Stack>}
      </Stack>
    </Paper>
  );
}
