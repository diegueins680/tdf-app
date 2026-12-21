import { useEffect, useState } from 'react';
import { Box, IconButton, useMediaQuery } from '@mui/material';
import PauseIcon from '@mui/icons-material/Pause';
import PlayArrowIcon from '@mui/icons-material/PlayArrow';
import { useTranslation } from 'react-i18next';
import { useCmsContent } from '../hooks/useCmsContent';
import { parseStudioGallery, STUDIO_GALLERY_SLUG } from '../utils/studioGallery';

const dwellMs = 5000;
const fadeMs = 800;
interface Photo { imageUrl: string; alt: string }

function shuffledPhotos(payload: unknown) {
  if (!payload) return [];
  try {
    const visible = parseStudioGallery(payload).photos.filter(photo => photo.visible);
    const photos = [...new Map(visible.map(photo => [photo.imageUrl, photo])).values()];
    for (let i = photos.length - 1; i > 0; i--) {
      const j = Math.floor(Math.random() * (i + 1));
      [photos[i], photos[j]] = [photos[j]!, photos[i]!];
    }
    return photos;
  } catch {
    return [];
  }
}

export default function WelcomeGallery() {
  const { data } = useCmsContent(STUDIO_GALLERY_SLUG, 'es');
  const published = data?.ccdStatus === 'published' ? data : undefined;
  return <GalleryRotation key={published ? JSON.stringify([published.ccdId, published.ccdVersion]) : 'fallback'} payload={published?.ccdPayload} />;
}

export function GalleryRotation({ payload }: { payload?: unknown }) {
  const { t } = useTranslation();
  const reducedMotion = useMediaQuery('(prefers-reduced-motion: reduce)');
  const [photos, setPhotos] = useState(() => shuffledPhotos(payload));
  const [current, setCurrent] = useState<Photo>();
  const [ready, setReady] = useState(false);
  const [elapsed, setElapsed] = useState(false);
  const [paused, setPaused] = useState(false);
  const [fading, setFading] = useState(false);
  const next = photos[0];
  const rotating = !paused && !reducedMotion;
  const hasNext = next !== undefined && next.imageUrl !== current?.imageUrl;

  useEffect(() => {
    if (!current || !rotating || !hasNext) return;
    const timer = window.setTimeout(() => setElapsed(true), dwellMs);
    return () => window.clearTimeout(timer);
  }, [current, rotating, hasNext]);

  useEffect(() => {
    if (ready && (!current || (rotating && elapsed))) setFading(true);
  }, [ready, current, rotating, elapsed]);

  useEffect(() => {
    if (!fading || !next) return;
    const timer = window.setTimeout(() => {
      setCurrent(next);
      setPhotos(queue => [...queue.slice(1), next]);
      setReady(false);
      setFading(false);
      setElapsed(false);
    }, reducedMotion ? 0 : fadeMs);
    return () => window.clearTimeout(timer);
  }, [fading, next, reducedMotion]);

  const imageStyle = { position: 'absolute', inset: 0, width: '100%', height: '100%', objectFit: 'cover' } as const;
  return (
    <Box sx={{ position: 'relative', width: '100%', aspectRatio: '1', borderRadius: 3, overflow: 'hidden' }}>
      <Box component="img" src={current?.imageUrl ?? '/assets/tdf-ui/esteban-munoz.jpg'}
        alt={current?.alt ?? t('directorySearch.welcomeImageAlt')} referrerPolicy="no-referrer" sx={imageStyle} />
      {hasNext && next && (!current || rotating || fading) && (
        <Box component="img" key={next.imageUrl} src={next.imageUrl} alt="" referrerPolicy="no-referrer"
          onLoad={() => setReady(true)}
          onError={() => { setReady(false); setFading(false); setPhotos(queue => queue.filter(photo => photo.imageUrl !== next.imageUrl)); }}
          sx={{ ...imageStyle, opacity: fading ? 1 : 0, transition: reducedMotion ? 'none' : `opacity ${fadeMs}ms ease-in-out` }} />
      )}
      {photos.length > 1 && !reducedMotion && (
        <IconButton aria-label={t(paused ? 'directorySearch.playGallery' : 'directorySearch.pauseGallery')}
          onClick={() => { setPaused(value => !value); setElapsed(false); setReady(false); }}
          sx={{ position: 'absolute', bottom: 10, right: 10, color: 'white', bgcolor: 'rgba(0,0,0,.65)', '&:hover': { bgcolor: 'rgba(0,0,0,.85)' } }}>
          {paused ? <PlayArrowIcon /> : <PauseIcon />}
        </IconButton>
      )}
    </Box>
  );
}
