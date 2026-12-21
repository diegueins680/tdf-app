import { useEffect, useMemo, useState } from 'react';
import { useQuery } from '@tanstack/react-query';
import { useLocation } from 'react-router-dom';
import {
  Alert,
  Box,
  Button,
  Chip,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import VolunteerActivismIcon from '@mui/icons-material/VolunteerActivism';
import { markProviderPaymentResumeCompleted } from '../../utils/providerPaymentResume';
import { ArtistTips } from '../../api/artistTips';
import {
  artistTipSplitPreview,
  formatUsd,
  parseTipAmount,
  startArtistTip,
  storedTipLookupToken,
  type ArtistTipStart,
} from './artistTip';

const PRESET_AMOUNTS_MINOR = [200, 500, 1000, 2000];
const EMAIL_PATTERN = /^[^\s@]+@[^\s@]+\.[^\s@]+$/;
const UUID_PATTERN = /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i;

interface ArtistTipCardProps {
  artistId: number;
  artistName: string;
}

/** The state of a tip the fan comes back to from PayPhone (?propina=<tipId>). */
function ArtistTipReturn({ artistId, artistName, tipId }: ArtistTipCardProps & { tipId: string }) {
  const lookupToken = storedTipLookupToken(tipId);
  const tipQuery = useQuery({
    queryKey: ['artist-tip', artistId, tipId],
    queryFn: () => ArtistTips.getPayPhone(artistId, tipId, lookupToken ?? ''),
    enabled: lookupToken !== null,
    retry: false,
    refetchInterval: (query) => (query.state.data?.status === 'pending' || query.state.data?.status === 'expired' ? 5000 : false),
  });
  const tip = tipQuery.data;
  useEffect(() => {
    if (tip?.status === 'paid') markProviderPaymentResumeCompleted(tip.checkoutId);
  }, [tip]);
  if (lookupToken === null) return null;
  if (tipQuery.isError) {
    return <Alert severity="warning">No pudimos leer el estado de tu propina. Si PayPhone te cobró, el pago llegará a {artistName}.</Alert>;
  }
  if (!tip) return null;
  if (tip.status === 'paid') {
    return (
      <Alert severity="success">
        ¡Gracias! Tu propina de {formatUsd(tip.amountMinor)} llegó. {artistName} recibe {formatUsd(tip.artistAmountMinor)}.
      </Alert>
    );
  }
  if (tip.status === 'expired') {
    return <Alert severity="info">El plazo de pago venció. Aún esperamos la confirmación de PayPhone. Evita repetir el pago mientras se confirma.</Alert>;
  }
  if (tip.status === 'pending') {
    return <Alert severity="info">Estamos confirmando tu pago con PayPhone…</Alert>;
  }
  return <Alert severity="warning">Esta propina no se completó y no se te cobró por ella. Puedes intentarlo de nuevo.</Alert>;
}

/**
 * «Dar propina» on the public artist profile (PAY-TIP-002, ADR 0137). Shown
 * only when the server says the artist takes a PayPhone tip now; the fan picks
 * an amount, sees how it is split and pays on PayPhone's page.
 */
export default function ArtistTipCard({ artistId, artistName }: ArtistTipCardProps) {
  const location = useLocation();
  const returnedTipId = useMemo(() => {
    const value = new URLSearchParams(location.search).get('propina');
    return value && UUID_PATTERN.test(value) ? value : null;
  }, [location.search]);
  const optionsQuery = useQuery({
    queryKey: ['artist-tip-options', artistId],
    queryFn: () => ArtistTips.options(artistId),
    retry: false,
    staleTime: 60_000,
  });
  const [open, setOpen] = useState(false);
  const [amountText, setAmountText] = useState('5');
  const [email, setEmail] = useState('');
  const [name, setName] = useState('');
  const [message, setMessage] = useState('');
  const [submitting, setSubmitting] = useState(false);
  const [result, setResult] = useState<ArtistTipStart | null>(null);
  const [failed, setFailed] = useState(false);

  const rule = optionsQuery.data?.payphone;
  const amountMinor = parseTipAmount(amountText);
  const split = rule && amountMinor !== null ? artistTipSplitPreview(rule, amountMinor) : null;
  const emailValid = EMAIL_PATTERN.test(email.trim());
  const returnView = returnedTipId
    ? <ArtistTipReturn artistId={artistId} artistName={artistName} tipId={returnedTipId} />
    : null;

  const submit = async () => {
    if (!rule || !split || !emailValid || submitting) return;
    setSubmitting(true);
    setFailed(false);
    setResult(null);
    try {
      const normalizedMessage = message.replace(/[\r\n]+/g, ' ').trim();
      const started = await startArtistTip(artistId, {
        amountCents: split.amountMinor,
        currency: rule.currency.toLowerCase(),
        tipperEmail: email.trim().toLowerCase(),
        ...(name.trim() ? { tipperName: name.trim() } : {}),
        ...(normalizedMessage ? { message: normalizedMessage } : {}),
      });
      setResult(started);
    } catch {
      setFailed(true);
    } finally {
      setSubmitting(false);
    }
  };

  // The return view keeps one position so it is not remounted when the
  // options arrive.
  return (
    <>
      {returnView}
      {rule?.available && (
    <Box component="section" aria-labelledby="artist-tip-heading">
      <Stack spacing={1.5}>
        <Stack direction="row" spacing={1} alignItems="center" justifyContent="space-between" flexWrap="wrap">
          <Typography id="artist-tip-heading" component="h2" variant="h6" fontWeight={800}>
            Apoya a {artistName}
          </Typography>
          {!open && (
            <Button variant="contained" startIcon={<VolunteerActivismIcon />} onClick={() => setOpen(true)} sx={{ textTransform: 'none' }}>
              Dar propina
            </Button>
          )}
        </Stack>
        {open && (
          <Stack spacing={1.5}>
            <Stack direction="row" spacing={1} flexWrap="wrap" useFlexGap role="group" aria-label="Montos sugeridos">
              {PRESET_AMOUNTS_MINOR.filter((value) => value >= rule.minAmountMinor && value <= rule.maxAmountMinor).map((value) => (
                <Chip
                  key={value}
                  label={formatUsd(value)}
                  color={amountMinor === value ? 'primary' : 'default'}
                  onClick={() => setAmountText(String(value / 100))}
                  aria-pressed={amountMinor === value}
                />
              ))}
            </Stack>
            <TextField
              label="Monto (USD)"
              value={amountText}
              onChange={(event) => setAmountText(event.target.value)}
              inputProps={{ inputMode: 'decimal' }}
              error={amountText.trim() !== '' && !split}
              helperText={split
                ? `${artistName} recibe ${formatUsd(split.artistAmountMinor)} · TDF ${formatUsd(split.platformFeeMinor)} · PayPhone ${formatUsd(split.processingFeeMinor)}`
                : `Entre ${formatUsd(rule.minAmountMinor)} y ${formatUsd(rule.maxAmountMinor)}`}
            />
            <TextField
              label="Tu correo"
              type="email"
              required
              value={email}
              onChange={(event) => setEmail(event.target.value)}
              error={email.trim() !== '' && !emailValid}
              helperText="PayPhone te enviará el comprobante."
            />
            <TextField label="Tu nombre (opcional)" value={name} onChange={(event) => setName(event.target.value)} inputProps={{ maxLength: 160 }} />
            <TextField
              label="Mensaje para el artista (opcional)"
              value={message}
              onChange={(event) => setMessage(event.target.value)}
              multiline
              minRows={2}
              inputProps={{ maxLength: 1000 }}
            />
            {result?.notEnabled && <Alert severity="info">Las propinas con PayPhone aún no están disponibles.</Alert>}
            {result?.notAvailable && <Alert severity="info">Este artista aún no recibe propinas.</Alert>}
            {result?.inProgress && <Alert severity="info">Ya hay un pago de propina en curso en esta pestaña. Espera a que PayPhone lo confirme.</Alert>}
            {result?.recoveryUnavailable && <Alert severity="warning">Tu navegador no permite guardar el pago en curso. Activa el almacenamiento de la página e inténtalo de nuevo.</Alert>}
            {failed && <Alert severity="error">No pudimos iniciar el pago. Inténtalo de nuevo.</Alert>}
            <Stack direction="row" spacing={1}>
              <Button variant="contained" onClick={() => { void submit(); }} disabled={!split || !emailValid || submitting} sx={{ textTransform: 'none' }}>
                {submitting ? 'Abriendo PayPhone…' : split ? `Pagar ${formatUsd(split.amountMinor)} con PayPhone` : 'Pagar con PayPhone'}
              </Button>
              <Button onClick={() => setOpen(false)} disabled={submitting} sx={{ textTransform: 'none' }}>
                Cancelar
              </Button>
            </Stack>
          </Stack>
        )}
      </Stack>
    </Box>
      )}
    </>
  );
}
