import { useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Button, Chip, Paper, Stack, TextField, Typography } from '@mui/material';
import { Merch } from '../../api/merch';

/** Absolute sign-up link that lands the invitee on her store panel with the token. */
export const merchantInvitationUrl = (origin: string, path: string) =>
  `${origin}/login?${new URLSearchParams({ signup: '1', redirect: path }).toString()}`;

const statusLabels: Readonly<Record<string, readonly [string, string]>> = {
  pending: ['Sin usar', 'Unused'],
  redeemed: ['Canjeada, sin tienda', 'Redeemed, no store yet'],
  store_opened: ['Tienda abierta', 'Store opened'],
  revoked: ['Revocada', 'Revoked'],
  expired: ['Vencida', 'Expired'],
};

/**
 * Staff issue personal, single-use merchant invitation links
 * (MKT-BRAND-INVITE-001). The link is shown once, right after it is created.
 */
export default function MerchMerchantInvitationsPanel({ language }: { language: 'es' | 'en' }) {
  const client = useQueryClient();
  const en = language === 'en';
  const [label, setLabel] = useState('');
  const [pilotMonths, setPilotMonths] = useState('3');
  const [createdLink, setCreatedLink] = useState<string | null>(null);
  const invitations = useQuery({ queryKey: ['merch-admin-merchant-invitations'], queryFn: () => Merch.adminMerchantInvitations(), retry: false });
  const months = Number.parseInt(pilotMonths, 10);
  const validMonths = /^\d{1,2}$/.test(pilotMonths.trim()) && months >= 0 && months <= 12;
  const create = useMutation({
    mutationFn: () => Merch.createMerchantInvitation({
      inviteeLabel: label.trim(),
      expiresInDays: 30,
      pilotCommissionBps: months > 0 ? 0 : null,
      pilotDays: months > 0 ? months * 30 : null,
    }),
    onSuccess: (created) => {
      setCreatedLink(merchantInvitationUrl(window.location.origin, created.path));
      setLabel('');
      void client.invalidateQueries({ queryKey: ['merch-admin-merchant-invitations'] });
    },
  });
  const revoke = useMutation({
    mutationFn: (id: string) => Merch.revokeMerchantInvitation(id),
    onSuccess: () => void client.invalidateQueries({ queryKey: ['merch-admin-merchant-invitations'] }),
  });

  return (
    <Paper component="section" variant="outlined" sx={{ p: 3, borderRadius: 3 }}>
      <Stack spacing={2}>
        <Typography component="h2" variant="h5" fontWeight={800}>{en ? 'Merchant invitations' : 'Invitaciones a marcas'}</Typography>
        <Typography variant="body2" color="text.secondary">
          {en
            ? 'A personal link for one brand. Whoever redeems it can open a brand store without the verification queue; each product is still reviewed. Links work once and expire in 30 days.'
            : 'Un enlace personal para una marca. Quien lo canjea puede abrir una tienda de marca sin pasar por la cola de verificación; cada producto se sigue revisando. El enlace sirve una vez y vence en 30 días.'}
        </Typography>
        <Stack component="form" direction={{ xs: 'column', sm: 'row' }} spacing={1.5} alignItems={{ sm: 'flex-start' }} onSubmit={(event) => { event.preventDefault(); create.mutate(); }}>
          <TextField required size="small" label={en ? 'Who is it for?' : '¿Para quién es?'} value={label} onChange={(event) => setLabel(event.target.value)} inputProps={{ maxLength: 120 }} />
          <TextField size="small" label={en ? 'Months at 0% commission' : 'Meses con 0% de comisión'} value={pilotMonths} onChange={(event) => setPilotMonths(event.target.value)} error={!validMonths} helperText={en ? '0 keeps the standard commission.' : '0 mantiene la comisión estándar.'} inputProps={{ inputMode: 'numeric', maxLength: 2 }} />
          <Button type="submit" variant="contained" disabled={!label.trim() || !validMonths || create.isPending}>{en ? 'Create link' : 'Crear enlace'}</Button>
        </Stack>
        {create.isError && <Alert severity="error">{en ? 'The invitation could not be created.' : 'No se pudo crear la invitación.'}</Alert>}
        {createdLink && (
          <Alert severity="success" onClose={() => setCreatedLink(null)}>
            <Typography variant="body2" fontWeight={700}>{en ? 'Copy this link now. It will not be shown again.' : 'Copia este enlace ahora. No se volverá a mostrar.'}</Typography>
            <Typography variant="body2" sx={{ wordBreak: 'break-all' }}>{createdLink}</Typography>
          </Alert>
        )}
        {invitations.isError && <Alert severity="error">{en ? 'Invitations could not be loaded.' : 'No se pudieron cargar las invitaciones.'}</Alert>}
        <Stack spacing={1}>
          {invitations.data?.map((invitation) => (
            <Stack key={invitation.id} direction={{ xs: 'column', sm: 'row' }} spacing={1} justifyContent="space-between" alignItems={{ sm: 'center' }}>
              <Typography>
                {invitation.inviteeLabel}
                {invitation.pilotDays ? ` · ${(invitation.pilotCommissionBps ?? 0) / 100}% ${en ? 'for' : 'por'} ${invitation.pilotDays} ${en ? 'days' : 'días'}` : ''}
              </Typography>
              <Stack direction="row" spacing={1} alignItems="center">
                <Chip size="small" label={(statusLabels[invitation.status] ?? [invitation.status, invitation.status])[en ? 1 : 0]} />
                {invitation.status === 'pending' && invitation.id && <Button size="small" color="warning" disabled={revoke.isPending} onClick={() => revoke.mutate(invitation.id!)}>{en ? 'Revoke' : 'Revocar'}</Button>}
              </Stack>
            </Stack>
          ))}
          {invitations.data?.length === 0 && <Typography color="text.secondary">{en ? 'No invitations yet.' : 'Todavía no hay invitaciones.'}</Typography>}
        </Stack>
      </Stack>
    </Paper>
  );
}
