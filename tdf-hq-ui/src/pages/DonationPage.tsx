import { useEffect, useState } from 'react';
import { useMetaTags } from '../hooks/useMetaTags';
import { Alert, Box, Button, Card, CardContent, Divider, Stack, TextField, Typography } from '@mui/material';
import ContentCopyIcon from '@mui/icons-material/ContentCopy';
import QrCode2Icon from '@mui/icons-material/QrCode2';
import { CARDANO_ADDRESS } from '../config/appConfig';
import { friendlyErrorMessage } from '../api/errorMessage';

export default function DonationPage() {
  useMetaTags({
    title: 'Donaciones',
    description: 'Apoya a los artistas y proyectos de TDF Records con tu contribución.',
  });

  const [qrDataUrl, setQrDataUrl] = useState<string | null>(null);
  const [copyMsg, setCopyMsg] = useState<string | null>(null);
  const [qrError, setQrError] = useState<string | null>(null);
  const memoNote = 'Donación TDF';
  const notifyCopy = (message: string) => {
    setCopyMsg(message);
    window.setTimeout(() => setCopyMsg(null), 2000);
  };

  useEffect(() => {
    try {
      const url = `https://api.qrserver.com/v1/create-qr-code/?size=320x320&data=${encodeURIComponent(CARDANO_ADDRESS)}`;
      setQrDataUrl(url);
    } catch (err) {
      const message = friendlyErrorMessage(err, 'No pudimos generar el QR.');
      setQrError(message);
    }
  }, []);

  const handleCopy = async () => {
    try {
      await navigator.clipboard.writeText(CARDANO_ADDRESS);
      notifyCopy('Dirección copiada');
    } catch {
      notifyCopy('No se pudo copiar, copia manualmente.');
    }
  };

  return (
    <Box sx={{ minHeight: '80vh', display: 'flex', alignItems: 'center', justifyContent: 'center', py: 4 }}>
      <Card sx={{ maxWidth: 720, width: '100%', borderRadius: 3, boxShadow: '0 16px 64px rgba(15,17,24,0.25)' }}>
        <CardContent sx={{ p: { xs: 3, md: 4 } }}>
          <Stack spacing={2.5}>
            <Stack spacing={0.5}>
              <Typography variant="overline" color="text.secondary">
                Donaciones cripto
              </Typography>
              <Typography component="h1" variant="h4" fontWeight={800}>
                Apoya con Cardano (ADA)
              </Typography>
              <Typography variant="body1" color="text.secondary">
                Usamos una dirección de Cardano para contribuciones anónimas. Envía ADA a la dirección única indicada abajo. Si necesitas un comprobante, envíanos el identificador de la transacción que te muestra tu billetera.
              </Typography>
            </Stack>

            <Divider />

            <Stack direction={{ xs: 'column', md: 'row' }} spacing={3} alignItems="stretch">
              <Stack spacing={1} flex={1}>
                <Typography variant="subtitle2" color="text.secondary">
                  Dirección
                </Typography>
                <TextField label="Dirección de Cardano" value={CARDANO_ADDRESS} multiline minRows={2} fullWidth InputProps={{ readOnly: true }} />
                <Stack direction="row" spacing={1} alignItems="center">
                  <Button
                    variant="contained"
                    startIcon={<ContentCopyIcon />}
                    onClick={() => {
                      void handleCopy();
                    }}
                  >
                    Copiar dirección
                  </Button>
                  {copyMsg && (
                    <Typography variant="body2" color="text.secondary" component="span" role="status" aria-live="polite">
                      {copyMsg}
                    </Typography>
                  )}
                </Stack>
                <Button
                  variant="outlined"
                  size="small"
                  href={`web+cardano:${CARDANO_ADDRESS}`}
                  sx={{ alignSelf: 'flex-start' }}
                >
                  Abrir en mi billetera
                </Button>
                <Alert severity="info" variant="outlined">
                  Usa la red Cardano. No envíes otros activos o monedas. Las donaciones no son reembolsables. Revisa la comisión de la red antes de enviar.
                </Alert>
                <Stack direction="row" spacing={1} alignItems="center">
                  <Typography variant="body2" color="text.secondary">
                    Nota sugerida:
                  </Typography>
                  <TextField label="Nota sugerida" value={memoNote} size="small" InputProps={{ readOnly: true }} sx={{ maxWidth: 220 }} />
                  <Button
                    size="small"
                    variant="outlined"
                    onClick={() => {
                      void navigator.clipboard.writeText(memoNote).then(
                        () => notifyCopy('Nota copiada'),
                        () => notifyCopy('No se pudo copiar la nota'),
                      );
                    }}
                  >
                    Copiar nota
                  </Button>
                </Stack>
              </Stack>

              <Stack
                spacing={1}
                alignItems="center"
                justifyContent="center"
                sx={{
                  flexBasis: 320,
                  flexShrink: 0,
                  bgcolor: 'rgba(148,163,184,0.12)',
                  borderRadius: 2,
                  p: 2,
                  border: '1px solid rgba(148,163,184,0.35)',
                }}
              >
                <Typography variant="subtitle2" color="text.secondary">
                  Escanea el QR
                </Typography>
                {qrError && <Alert severity="warning">{qrError}</Alert>}
                {qrDataUrl ? (
                  <Box
                    component="img"
                    src={qrDataUrl}
                    alt="QR de donación Cardano"
                    sx={{ width: '100%', maxWidth: 280, borderRadius: 2, border: '1px solid rgba(15,17,24,0.12)' }}
                  />
                ) : (
                  <Box
                    sx={{
                      width: 180,
                      height: 180,
                      display: 'flex',
                      alignItems: 'center',
                      justifyContent: 'center',
                      bgcolor: 'rgba(255,255,255,0.5)',
                      borderRadius: 2,
                      border: '1px dashed rgba(148,163,184,0.7)',
                    }}
                  >
                    <QrCode2Icon fontSize="large" color="disabled" />
                  </Box>
                )}
              </Stack>
            </Stack>
          </Stack>
        </CardContent>
      </Card>
    </Box>
  );
}
