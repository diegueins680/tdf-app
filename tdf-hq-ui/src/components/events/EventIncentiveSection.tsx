import { useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Box, Button, Chip, Divider, Paper, Stack, TextField, Typography } from '@mui/material';
import PhotoCameraIcon from '@mui/icons-material/PhotoCamera';
import { Link as RouterLink } from 'react-router-dom';
import QRCode from 'qrcode';
import {
  EventIncentiveAPI,
  incentiveCampaignQueryKey,
  incentiveMineQueryKey,
  incentiveSummaryQueryKey,
  type IncentiveActionState,
  type IncentiveCampaign,
  type IncentiveVoucher,
} from '../../api/eventIncentive';
import { Fans } from '../../api/fans';
import { friendlyErrorMessage } from '../../api/errorMessage';
import { buildEventSignupPath } from '../../utils/loginRouting';
import TicketCodeQR from '../TicketCodeQR';
import TicketCheckInScanner, { type QrFrameDecoder } from './TicketCheckInScanner';
import {
  incentiveAcceptedOutcome,
  incentiveActionCount,
  incentiveActionLabel,
  incentiveEmailError,
  incentiveRejectedOutcome,
  incentiveScannerWording,
  incentiveTotals,
  incentiveWindowLabel,
} from './eventIncentive.logic';
import type { ScanOutcome } from './ticketCheckInScan';

interface Props {
  eventId: string;
  eventTitle?: string | null;
  timeZone?: string | null;
  /** The signed-in account, or null for a visitor. */
  accountId?: number | null;
  canManage: boolean;
  /** Where the visitor writes a moment of this event. */
  momentPath: string;
  createDecoder?: () => Promise<QrFrameDecoder>;
}

/** A PNG of the voucher for the phone's gallery: what it is worth, the QR and the code. */
async function voucherImage(code: string, heading: string, lines: string[]): Promise<string> {
  const canvas = document.createElement('canvas');
  canvas.width = 1080;
  canvas.height = 1440;
  const context = canvas.getContext('2d');
  if (!context) throw new Error('No canvas');
  context.fillStyle = '#ffffff';
  context.fillRect(0, 0, canvas.width, canvas.height);
  const qr = document.createElement('canvas');
  await QRCode.toCanvas(qr, code, { width: 820, margin: 2, errorCorrectionLevel: 'M' });
  context.drawImage(qr, (canvas.width - qr.width) / 2, 300);
  context.fillStyle = '#111111';
  context.textAlign = 'center';
  context.font = 'bold 64px sans-serif';
  context.fillText(heading.slice(0, 30), canvas.width / 2, 140, 1000);
  context.font = '40px sans-serif';
  lines.forEach((line, index) => context.fillText(line, canvas.width / 2, 215 + index * 54, 1000));
  context.font = '32px monospace';
  context.fillText(code, canvas.width / 2, 1210, 1000);
  context.font = '34px sans-serif';
  context.fillText('TDF Records · tdfrecords.net', canvas.width / 2, 1330, 1000);
  return canvas.toDataURL('image/png');
}

function VoucherCard({ voucher, action, campaign, eventTitle, window }: {
  voucher: IncentiveVoucher;
  action: string;
  campaign: IncentiveCampaign;
  eventTitle?: string | null;
  window: string | null;
}) {
  const [failed, setFailed] = useState(false);
  const used = Boolean(voucher.redeemedAt);
  const save = async () => {
    setFailed(false);
    try {
      const url = await voucherImage(
        voucher.code,
        campaign.incentiveText,
        [eventTitle?.trim() ?? '', window ? `Válido el ${window}` : ''].filter(Boolean),
      );
      const link = document.createElement('a');
      link.download = `tdf-voucher-${action}.png`;
      link.href = url;
      link.click();
    } catch {
      setFailed(true);
    }
  };
  return (
    <Stack spacing={1} alignItems="center" sx={{ opacity: used ? 0.55 : 1 }}>
      <TicketCodeQR code={voucher.code} english={false} />
      {used
        ? <Chip size="small" label="Ya canjeado" />
        : <Button size="small" variant="outlined" onClick={() => { void save(); }}>Descargar voucher</Button>}
      {failed && <Alert severity="warning">No pudimos crear la imagen. Toma una captura de pantalla del QR.</Alert>}
    </Stack>
  );
}

function EmailVerification({ eventId, hasEmail, onVerified }: { eventId: number; hasEmail: boolean; onVerified: () => void }) {
  const [code, setCode] = useState('');
  // A refused resend must not hide the field: the code already sent still works.
  const [codeSent, setCodeSent] = useState(false);
  const send = useMutation({ mutationFn: () => EventIncentiveAPI.sendEmailCode(eventId), onSuccess: () => setCodeSent(true) });
  const confirm = useMutation({
    mutationFn: () => EventIncentiveAPI.confirmEmailCode(eventId, code.trim()),
    onSuccess: onVerified,
  });
  if (!hasEmail) {
    return <Alert severity="info">Para recibir tus vouchers tu cuenta necesita un correo confirmado. Agrégalo en tu perfil y vuelve a esta página.</Alert>;
  }
  const failure = confirm.error ?? send.error;
  return (
    <Stack spacing={1.5}>
      <Alert severity="info">Confirma tu correo para recibir tus vouchers. Te enviamos un código de 6 dígitos.</Alert>
      <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
        <Button variant="contained" onClick={() => send.mutate()} disabled={send.isPending}>
          {codeSent ? 'Enviar otro código' : 'Enviarme el código'}
        </Button>
        {codeSent && <>
          <TextField
            label="Código de 6 dígitos"
            size="small"
            value={code}
            onChange={(event) => setCode(event.target.value)}
            slotProps={{ htmlInput: { inputMode: 'numeric', maxLength: 6, autoComplete: 'one-time-code' } }}
          />
          <Button variant="outlined" onClick={() => confirm.mutate()} disabled={confirm.isPending || code.trim().length !== 6}>Confirmar</Button>
        </>}
      </Stack>
      {codeSent && !failure && <Typography variant="body2" color="text.secondary">Revisa tu correo, también la carpeta de spam.</Typography>}
      {failure && <Alert severity="error">{incentiveEmailError(failure)}</Alert>}
    </Stack>
  );
}

function RedeemPanel({ eventId, campaign, createDecoder }: { eventId: number; campaign: IncentiveCampaign; createDecoder?: () => Promise<QrFrameDecoder> }) {
  const client = useQueryClient();
  const [code, setCode] = useState('');
  const [scannerOpen, setScannerOpen] = useState(false);
  const [typedOutcome, setTypedOutcome] = useState<ScanOutcome | null>(null);
  const summary = useQuery({
    queryKey: incentiveSummaryQueryKey(eventId),
    queryFn: () => EventIncentiveAPI.getSummary(eventId),
  });
  const redeem = useMutation({
    mutationFn: (voucherCode: string) => EventIncentiveAPI.redeem(eventId, voucherCode),
    onSettled: () => { void client.invalidateQueries({ queryKey: incentiveSummaryQueryKey(eventId) }); },
  });
  const submitTyped = () => {
    const typed = code.trim();
    if (!typed) return;
    redeem.mutate(typed, {
      onSuccess: (redemption) => { setCode(''); setTypedOutcome(incentiveAcceptedOutcome(typed, redemption.holderName, redemption.incentiveText)); },
      onError: (err) => setTypedOutcome(incentiveRejectedOutcome(typed, err)),
    });
  };
  const totals = summary.data ? incentiveTotals(summary.data) : null;
  return (
    <Stack spacing={1.5} component="section" aria-label="Canje de vouchers">
      <Typography variant="h6" component="h3">Canje de vouchers</Typography>
      <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
        <TextField label="Código del voucher" size="small" value={code} onChange={(event) => setCode(event.target.value)} sx={{ flex: 1 }} />
        <Button variant="outlined" size="small" onClick={submitTyped} disabled={redeem.isPending || !code.trim()}>Canjear</Button>
        <Button variant="contained" size="small" startIcon={<PhotoCameraIcon />} onClick={() => setScannerOpen(true)}>Escanear con la cámara</Button>
      </Stack>
      {typedOutcome && <Alert severity={typedOutcome.severity} role="status">{typedOutcome.title}{typedOutcome.detail ? ` · ${typedOutcome.detail}` : ''}</Alert>}
      {summary.data && totals && (
        <Box component="table" sx={{ borderCollapse: 'collapse', '& td, & th': { textAlign: 'left', pr: 3, py: 0.25 } }}>
          <thead><tr><th>Acción</th><th>Emitidos</th><th>Canjeados</th></tr></thead>
          <tbody>
            {summary.data.actions.map((row) => (
              <tr key={row.action}><td>{incentiveActionLabel(row.action, campaign)}</td><td>{row.issued}</td><td>{row.redeemed}</td></tr>
            ))}
            <tr><th scope="row">Total</th><td>{totals.issued}</td><td>{totals.redeemed}</td></tr>
          </tbody>
        </Box>
      )}
      {summary.isError && <Alert severity="warning">No se pudo cargar el conteo de vouchers.</Alert>}
      <TicketCheckInScanner
        open={scannerOpen}
        onClose={() => setScannerOpen(false)}
        onCode={async (scanned) => ({ ticketHolderName: (await redeem.mutateAsync(scanned)).holderName })}
        createDecoder={createDecoder}
        wording={incentiveScannerWording(campaign.incentiveText)}
      />
    </Stack>
  );
}

/**
 * EVT-INCENTIVE-001: the event's offer, the visitor's vouchers and, for the
 * event's team, the redemption desk. Renders nothing for an event without a campaign.
 */
export default function EventIncentiveSection({ eventId, eventTitle, timeZone, accountId, canManage, momentPath, createDecoder }: Props) {
  const numericId = /^[1-9][0-9]{0,17}$/.test(eventId) ? Number(eventId) : 0;
  const client = useQueryClient();
  const campaignQuery = useQuery({
    queryKey: incentiveCampaignQueryKey(numericId),
    queryFn: () => EventIncentiveAPI.getCampaign(numericId),
    enabled: numericId > 0,
    staleTime: 60_000,
  });
  const campaign = campaignQuery.data ?? null;
  const mineKey = incentiveMineQueryKey(numericId, String(accountId ?? ''));
  const mine = useQuery({
    queryKey: mineKey,
    queryFn: () => EventIncentiveAPI.claim(numericId),
    enabled: Boolean(campaign) && Boolean(accountId),
  });
  const follow = useMutation({
    mutationFn: async () => {
      if (!campaign?.followPartyId) throw new Error('No hay a quién seguir.');
      await Fans.follow(campaign.followPartyId);
    },
    onSuccess: () => { void client.invalidateQueries({ queryKey: mineKey }); },
  });

  if (!campaign) return null;
  const windowLabel = incentiveWindowLabel(campaign, timeZone);
  const count = incentiveActionCount(campaign);
  const state = mine.data;

  const actionControl = (action: IncentiveActionState) => {
    if (action.voucher) {
      return <VoucherCard voucher={action.voucher} action={action.action} campaign={campaign} eventTitle={eventTitle} window={windowLabel} />;
    }
    if (!action.available) return <Typography variant="body2" color="text.secondary">Solo para cuentas nuevas.</Typography>;
    if (action.completed) {
      return <Typography variant="body2" color="text.secondary">
        {state?.open === false ? 'La promoción ya cerró.' : 'Hecho. Confirma tu correo para recibir el voucher.'}
      </Typography>;
    }
    if (state?.open === false) return <Typography variant="body2" color="text.secondary">La promoción ya cerró.</Typography>;
    if (action.action === 'follow') {
      return <Button variant="contained" size="small" onClick={() => follow.mutate()} disabled={follow.isPending}>
        {incentiveActionLabel('follow', campaign)}
      </Button>;
    }
    if (action.action === 'moment') {
      return <Button component={RouterLink} to={momentPath} variant="contained" size="small">Compartir un momento</Button>;
    }
    return null;
  };

  return (
    <Paper component="section" aria-labelledby="event-incentive-title" variant="outlined" sx={{ p: { xs: 2, md: 3 }, borderRadius: 3 }}>
      <Stack spacing={2}>
        <Box>
          <Typography id="event-incentive-title" variant="h5" component="h2" fontWeight={800}>
            Gana {campaign.incentiveText}
          </Typography>
          <Typography color="text.secondary">
            {count > 1 ? `Un voucher por cada acción, hasta ${count}.` : 'Un voucher por cuenta.'}
            {windowLabel ? ` Se canjea en el evento: ${windowLabel}.` : ''}
          </Typography>
        </Box>

        {!accountId && (
          <Stack spacing={1.5}>
            <Box component="ol" sx={{ m: 0, pl: 3 }}>
              {campaign.accountAction && <li>{incentiveActionLabel('account', campaign)}</li>}
              {campaign.followAction && <li>{incentiveActionLabel('follow', campaign)}</li>}
              {campaign.momentAction && <li>{incentiveActionLabel('moment', campaign)}</li>}
            </Box>
            <Box>
              <Button component={RouterLink} to={buildEventSignupPath(eventId)} variant="contained">Crear mi cuenta</Button>
            </Box>
          </Stack>
        )}

        {accountId && mine.isLoading && <Typography color="text.secondary">Cargando tus vouchers…</Typography>}
        {accountId && mine.isError && (
          <Alert severity="warning" action={<Button onClick={() => { void mine.refetch(); }}>Reintentar</Button>}>
            No pudimos cargar tus vouchers.
          </Alert>
        )}

        {state && !state.verified && state.open && (
          <EmailVerification eventId={numericId} hasEmail={state.hasEmail} onVerified={() => { void client.invalidateQueries({ queryKey: mineKey }); }} />
        )}

        {state && (
          <Stack spacing={2} divider={<Divider flexItem />}>
            {state.actions.map((action) => (
              <Stack key={action.action} spacing={1}>
                <Typography fontWeight={700}>{incentiveActionLabel(action.action, campaign)}</Typography>
                {actionControl(action)}
              </Stack>
            ))}
          </Stack>
        )}
        {follow.isError && <Alert severity="error">{friendlyErrorMessage(follow.error, 'No se pudo seguir. Inténtalo de nuevo.')}</Alert>}
        {state && state.actions.some((action) => action.voucher && !action.voucher.redeemedAt) && (
          <Typography variant="body2" color="text.secondary">Muestra el QR en la barra. Cada voucher se usa una sola vez.</Typography>
        )}

        {canManage && accountId && <>
          <Divider />
          <RedeemPanel eventId={numericId} campaign={campaign} createDecoder={createDecoder} />
        </>}
      </Stack>
    </Paper>
  );
}
