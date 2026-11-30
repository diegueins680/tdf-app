import { useState } from 'react';
import { Alert, Button, Checkbox, FormControlLabel, Stack, TextField, Typography } from '@mui/material';
import { post, postEmpty } from '../api/client';

export default function CommunityReferralPanel() {
  const [open, setOpen] = useState(false);
  const [issued, setIssued] = useState('');
  const [token, setToken] = useState('');
  const [consent, setConsent] = useState(false);
  const [pending, setPending] = useState(false);
  const [error, setError] = useState('');
  const [accepted, setAccepted] = useState(false);

  async function submit(action: 'issue' | 'claim') {
    setPending(true);
    setError('');
    try {
      if (action === 'issue') {
        setIssued(await postEmpty<string>('/community-referrals/code'));
      } else {
        await post<void>('/community-referrals/claim', {
          referralToken: token.trim(), consentToAttribution: consent,
        });
        setAccepted(true);
        setToken('');
      }
    } catch {
      setError(action === 'issue' ? 'No pudimos obtener tu código.' :
        'No pudimos registrar el referido. Comprueba el código y que tu cuenta siga en sus primeras 24 horas.');
    } finally {
      setPending(false);
    }
  }

  return (
    <details onToggle={event => setOpen(event.currentTarget.open)}>
      <summary>Invitaciones de la comunidad</summary>
      {open && <Stack spacing={2} sx={{ p: 2, maxWidth: 560 }}>
        {issued ? <TextField label="Tu código para compartir" value={issued} slotProps={{ input: { readOnly: true } }} /> :
          <Button disabled={pending} onClick={() => void submit('issue')}>Obtener mi código para invitar</Button>}
        {accepted ? <Alert severity="success">Registramos tu referido.</Alert> : <>
          <Typography>Si alguien te invitó, puedes registrar su código durante tus primeras 24 horas, antes de completar la bienvenida.</Typography>
          <TextField label="Código de quien te invitó" value={token} onChange={event => setToken(event.target.value)} />
          <FormControlLabel control={<Checkbox checked={consent} onChange={event => setConsent(event.target.checked)} />}
            label="Acepto vincular mi cuenta con quien me invitó y que TDF mida mi primera acción." />
          <Button disabled={pending || !consent || !token.trim()} onClick={() => void submit('claim')}>Registrar referido</Button>
        </>}
        {error && <Alert severity="error">{error}</Alert>}
      </Stack>}
    </details>
  );
}
