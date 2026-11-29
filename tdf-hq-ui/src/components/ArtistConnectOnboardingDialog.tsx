import { useState } from 'react';
import { useMutation } from '@tanstack/react-query';
import {
  Alert,
  Button,
  Chip,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import ContentCopyIcon from '@mui/icons-material/ContentCopy';
import OpenInNewIcon from '@mui/icons-material/OpenInNew';
import { Admin } from '../api/admin';

interface ArtistConnectOnboardingDialogProps {
  // The artist's party id and name; null keeps the dialog closed.
  artist: { artistId: number; displayName: string } | null;
  onClose: () => void;
}

const DEFAULT_COUNTRY = 'EC';
const COUNTRY_PATTERN = /^[A-Z]{2}$/;

// Stripe sends the artist back to the page the admin started from.
const currentPageUrl = () => `${window.location.origin}${window.location.pathname}`;

export default function ArtistConnectOnboardingDialog({ artist, onClose }: ArtistConnectOnboardingDialogProps) {
  const [country, setCountry] = useState(DEFAULT_COUNTRY);
  const [copied, setCopied] = useState(false);
  const normalizedCountry = country.trim().toUpperCase();
  const countryValid = COUNTRY_PATTERN.test(normalizedCountry);

  const linkMutation = useMutation({
    mutationFn: (artistId: number) => {
      const pageUrl = currentPageUrl();
      return Admin.createArtistConnectOnboardingLink(artistId, {
        colRefreshUrl: pageUrl,
        colReturnUrl: pageUrl,
        colCountry: normalizedCountry,
      });
    },
    onMutate: () => setCopied(false),
  });
  const link = linkMutation.data ?? null;

  const handleClose = () => {
    linkMutation.reset();
    setCountry(DEFAULT_COUNTRY);
    setCopied(false);
    onClose();
  };

  const copyLink = async () => {
    if (!link) return;
    try {
      await navigator.clipboard.writeText(link.colOnboardingUrl);
      setCopied(true);
    } catch {
      setCopied(false);
    }
  };

  return (
    <Dialog open={artist !== null} onClose={handleClose} maxWidth="sm" fullWidth>
      <DialogTitle>Conectar pagos{artist ? ` de ${artist.displayName}` : ''}</DialogTitle>
      <DialogContent dividers>
        <Stack spacing={2}>
          <Typography variant="body2" color="text.secondary">
            Genera el enlace de Stripe para que el artista registre sus datos de cobro. Compártelo solo con el
            artista: el enlace caduca y puedes generar uno nuevo cuando haga falta.
          </Typography>
          <Stack direction="row" spacing={1} alignItems="flex-start" flexWrap="wrap" useFlexGap>
            <TextField
              label="País de la cuenta (ISO de 2 letras)"
              value={country}
              onChange={(event) => setCountry(event.target.value)}
              size="small"
              disabled={linkMutation.isPending}
              error={!countryValid}
              helperText={
                countryValid
                  ? 'Solo se usa si el artista todavía no tiene cuenta de Stripe.'
                  : 'Escribe un código de país de 2 letras, por ejemplo EC o US.'
              }
              inputProps={{ maxLength: 2, 'aria-label': 'País de la cuenta' }}
            />
            <Chip
              label="Ecuador (EC)"
              onClick={() => setCountry(DEFAULT_COUNTRY)}
              disabled={linkMutation.isPending}
              variant={normalizedCountry === DEFAULT_COUNTRY ? 'filled' : 'outlined'}
              sx={{ mt: 0.5 }}
            />
            <Chip
              label="Estados Unidos (US)"
              onClick={() => setCountry('US')}
              disabled={linkMutation.isPending}
              variant={normalizedCountry === 'US' ? 'filled' : 'outlined'}
              sx={{ mt: 0.5 }}
            />
          </Stack>
          {linkMutation.isError && (
            <Alert severity="error">
              {linkMutation.error instanceof Error && linkMutation.error.message
                ? linkMutation.error.message
                : 'No pudimos generar el enlace de Stripe.'}
            </Alert>
          )}
          {link && (
            <Stack spacing={1.5}>
              <Alert severity="success">
                {link.colAccountCreated
                  ? `Se creó una cuenta de Stripe nueva (${link.colAccountId}).`
                  : `Se reutilizó la cuenta de Stripe existente (${link.colAccountId}).`}
              </Alert>
              <TextField
                label="Enlace de registro de Stripe"
                value={link.colOnboardingUrl}
                size="small"
                fullWidth
                InputProps={{ readOnly: true }}
              />
              <Stack direction="row" spacing={1} alignItems="center" flexWrap="wrap">
                <Button
                  variant="outlined"
                  component="a"
                  href={link.colOnboardingUrl}
                  target="_blank"
                  rel="noopener noreferrer"
                  startIcon={<OpenInNewIcon />}
                >
                  Abrir enlace
                </Button>
                <Button variant="outlined" startIcon={<ContentCopyIcon />} onClick={() => void copyLink()}>
                  Copiar enlace
                </Button>
                {copied && (
                  <Typography variant="body2" color="success.main" role="status">
                    Enlace copiado.
                  </Typography>
                )}
              </Stack>
            </Stack>
          )}
        </Stack>
      </DialogContent>
      <DialogActions>
        <Button onClick={handleClose}>Cerrar</Button>
        <Button
          variant="contained"
          disabled={!artist || !countryValid || linkMutation.isPending}
          onClick={() => {
            if (artist) linkMutation.mutate(artist.artistId);
          }}
        >
          {linkMutation.isPending ? 'Generando…' : link ? 'Generar otro enlace' : 'Generar enlace'}
        </Button>
      </DialogActions>
    </Dialog>
  );
}
