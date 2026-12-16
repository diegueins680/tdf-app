import { useRef, useState, type FocusEvent } from 'react';
import { Alert, Button, Stack, TextField } from '@mui/material';
import ShareIcon from '@mui/icons-material/Share';
import { getAnalyticsClient } from '../analytics/posthog';
import { artistShareUrl, type ArtistShareMethod } from '../utils/artistSharing';

interface Props {
  artistId: number;
  slug?: string | null;
  name: string;
  locale?: string;
}

// Parent keys this component by artist ID so old asynchronous results cannot
// display a success message or private URL on another artist's page.
export default function ArtistProfileShare({ artistId, slug, name, locale }: Props) {
  const english = locale?.toLowerCase().startsWith('en') ?? false;
  const [feedback, setFeedback] = useState<'copied' | 'failed' | 'cancelled' | null>(null);
  const [busy, setBusy] = useState(false);
  const lock = useRef(false);
  const [manual, setManual] = useState(false);
  const native = typeof navigator !== 'undefined' && typeof navigator.share === 'function';
  const url = typeof window === 'undefined' ? null : artistShareUrl(window.location.origin, artistId, slug, 'copy');
  const emit = (event: string, method: ArtistShareMethod) =>
    getAnalyticsClient().capture(event, { artist_id: artistId, platform: 'web', method });
  const share = async (method: ArtistShareMethod) => {
    if (lock.current || !url) return;
    const target = artistShareUrl(window.location.origin, artistId, slug, method);
    if (!target) return;
    lock.current = true;
    setBusy(true);
    setFeedback(null);
    emit('artist_share_started', method);
    try {
      if (method === 'native') {
        await navigator.share({ title: name, text: english ? 'Discover this artist on TDF.' : 'Descubre este artista en TDF.', url: target });
        emit('artist_share_completed', method);
      } else {
        if (!navigator.clipboard?.writeText) throw new Error('Clipboard unavailable');
        await navigator.clipboard.writeText(target);
        setFeedback('copied');
        emit('artist_share_completed', method);
      }
    } catch (error) {
      if (method === 'native' && error instanceof DOMException && error.name === 'AbortError') {
        setFeedback('cancelled');
        emit('artist_share_cancelled', method);
      } else {
        setFeedback('failed');
        setManual(true);
        emit('artist_share_failed', method);
      }
    } finally {
      lock.current = false;
      setBusy(false);
    }
  };
  if (!url) return null;
  return <Stack spacing={1} alignItems="flex-start">
    <Button variant="outlined" color="inherit" startIcon={<ShareIcon />} disabled={busy}
      onClick={() => void share(native && !manual ? 'native' : 'copy')}>
      {native && !manual ? (english ? 'Share artist' : 'Compartir artista') : (english ? 'Copy artist link' : 'Copiar enlace del artista')}
    </Button>
    {manual && <TextField size="small" label={english ? 'Public artist link' : 'Enlace público del artista'}
      value={url} slotProps={{ htmlInput: { readOnly: true, onFocus: (event: FocusEvent<HTMLInputElement>) => event.currentTarget.select() } }} />}
    {feedback && <Alert severity={feedback === 'failed' ? 'warning' : feedback === 'copied' ? 'success' : 'info'} role="status"
      onClose={() => setFeedback(null)}>
      {feedback === 'copied' ? (english ? 'Link copied.' : 'Enlace copiado.')
        : feedback === 'cancelled' ? (english ? 'Sharing cancelled.' : 'Cancelaste la acción de compartir.')
        : (english ? 'Sharing unavailable. You can copy the public link manually.' : 'No pudimos compartir. Puedes copiar el enlace público manualmente.')}
    </Alert>}
  </Stack>;
}
