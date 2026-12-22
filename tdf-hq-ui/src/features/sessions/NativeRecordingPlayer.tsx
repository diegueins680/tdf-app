import { useEffect, useRef, useState } from 'react';
import { Alert, Box, Button, Stack } from '@mui/material';
import type { NativeSessionMedia } from '../../api/records';

const formatOffset = (ms: number): string => {
  const seconds = Math.floor(ms / 1000);
  return `${Math.floor(seconds / 60)}:${String(seconds % 60).padStart(2, '0')}`;
};

/**
 * Plays a TDF-hosted recording. Songs of one session share its file, so a song
 * starts at its own offset and stops before the next one begins.
 */
export function NativeRecordingPlayer({ media, title, poster }: { media: NativeSessionMedia; title: string; poster?: string | null }) {
  const start = (media.range?.startMs ?? 0) / 1000;
  const end = media.range ? media.range.endMs / 1000 : Infinity;
  const element = useRef<HTMLVideoElement>(null);
  // Position to apply once the file reports its metadata; seeking earlier is ignored.
  const pending = useRef<number | null>(start);
  const resume = useRef(false);
  const [mode, setMode] = useState<'video' | 'audio'>('video');
  const [failed, setFailed] = useState(false);

  const play = () => { void element.current?.play().catch(() => undefined); };
  // The new file loads only when asked to play, so a switch while playing asks again.
  useEffect(() => {
    if (!resume.current) return;
    resume.current = false;
    play();
  }, [mode]);
  const playFrom = (seconds: number) => {
    const player = element.current;
    if (!player) return;
    if (player.readyState >= 1) player.currentTime = seconds;
    else pending.current = seconds;
    play();
  };
  const switchMode = () => {
    const player = element.current;
    if (player) {
      pending.current ??= player.currentTime;
      resume.current = !player.paused;
    }
    setFailed(false);
    setMode(current => current === 'video' ? 'audio' : 'video');
  };

  return (
    <Stack spacing={1}>
      <Box component="video" ref={element} controls playsInline preload="none" poster={poster ?? undefined}
        src={mode === 'video' ? media.video : media.audio} aria-label={title}
        onLoadedMetadata={event => {
          if (pending.current !== null) event.currentTarget.currentTime = pending.current;
          pending.current = null;
        }}
        onPlay={event => {
          const player = event.currentTarget;
          if (pending.current === null && (player.currentTime < start || player.currentTime >= end)) player.currentTime = start;
        }}
        onSeeking={event => {
          const player = event.currentTarget;
          if (player.currentTime < start) player.currentTime = start;
          else if (player.currentTime > end) player.currentTime = end;
        }}
        onTimeUpdate={event => { if (event.currentTarget.currentTime >= end) event.currentTarget.pause(); }}
        onError={() => setFailed(true)}
        sx={{ display: 'block', width: '100%', aspectRatio: '16/9', bgcolor: '#0f1117' }} />
      {failed && <Alert severity="warning">No pudimos reproducir esta grabación. Inténtalo de nuevo más tarde.</Alert>}
      <Button size="small" sx={{ alignSelf: 'flex-start', mx: 1.25 }} onClick={switchMode}>{mode === 'video' ? 'Solo audio' : 'Ver video'}</Button>
      {media.chapters && (
        <Stack component="ul" aria-label={`Canciones de ${title}`} sx={{ listStyle: 'none', m: 0, p: 0, px: 1.25 }}>
          {media.chapters.map(chapter => (
            <li key={chapter.id}>
              <Button size="small" sx={{ textTransform: 'none' }} onClick={() => playFrom(chapter.startMs / 1000)}>
                {formatOffset(chapter.startMs)} · {chapter.title}
              </Button>
            </li>
          ))}
        </Stack>
      )}
    </Stack>
  );
}
