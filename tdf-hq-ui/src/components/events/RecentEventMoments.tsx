import { useQuery } from '@tanstack/react-query';
import { useEffect, useState } from 'react';
import { Box, Card, Chip, Stack, Typography } from '@mui/material';
import { Link } from 'react-router-dom';
import { SocialEventsAPI } from '../../api/socialEvents';
import { resolveApiBase } from '../../config/apiBase';

const hour = 3_600_000;
const day = 24 * hour;
const fallback = '/event-fallback.svg';

function relativeTime(age: number) {
  if (age < 60_000) return 'Ahora';
  if (age < hour) return `Hace ${Math.floor(age / 60_000)} min`;
  if (age < day) return `Hace ${Math.floor(age / hour)} h`;
  const days = Math.floor(age / day);
  return `Hace ${days} ${days === 1 ? 'día' : 'días'}`;
}

function previewUrl(value: string | null) {
  if (!value) return fallback;
  try {
    // The API base may be a same-origin prefix such as /api: anchor it to the page first.
    const url = new URL(value, new URL(resolveApiBase() || '/', window.location.origin));
    return ['http:', 'https:'].includes(url.protocol) ? url.href : fallback;
  } catch { return fallback; }
}

export default function RecentEventMoments({ account }: { account?: string }) {
  const feed = useQuery({
    queryKey: ['recent-event-moments', account ?? null],
    queryFn: ({ signal }) => SocialEventsAPI.listRecentMoments(account !== undefined, signal),
    staleTime: 60_000,
    refetchInterval: 60_000,
    gcTime: 0,
  });
  // An unchanged poll result does not re-render (structural sharing), so the
  // relative times and the "Nuevo" badge age on their own clock.
  const [clock, setClock] = useState(() => Date.now());
  useEffect(() => {
    const timer = window.setInterval(() => setClock(Date.now()), 60_000);
    return () => window.clearInterval(timer);
  }, []);
  // A moment published after mount must not look like it is in the future.
  const now = Math.max(clock, feed.dataUpdatedAt);
  const moments = feed.data?.filter(({ recentPublishedAt }) => {
    const age = now - Date.parse(recentPublishedAt);
    return age >= 0 && age < 7 * day;
  });
  if (!moments?.length || feed.isError) return null;
  return (
    <Box component="section" aria-labelledby="recent-moments-title" sx={{ mb: 3, minWidth: 0 }}>
      <Typography id="recent-moments-title" component="h2" variant="h5" fontWeight={750} mb={1}>
        Momentos recientes
      </Typography>
      <Stack direction="row" spacing={1.5} sx={{ overflowX: 'auto', scrollSnapType: 'x proximity', p: 0.5 }}>
        {moments.map((moment) => {
          const age = now - Date.parse(moment.recentPublishedAt);
          const src = previewUrl(moment.recentPreviewUrl);
          const mediaStyle = { display: 'block', width: '100%', height: 112, objectFit: 'cover' } as const;
          return (
            <Card component={Link} key={moment.recentEventId}
              to={`/social/eventos/${encodeURIComponent(moment.recentEventId)}?moment=${encodeURIComponent(moment.recentMomentId)}`}
              sx={{ flex: { xs: '0 0 82%', sm: '0 0 240px' }, maxWidth: 300, position: 'relative',
                color: 'inherit', textDecoration: 'none', scrollSnapAlign: 'start',
                '&:focus-visible': { outline: '3px solid', outlineColor: 'primary.main' } }}>
              {moment.recentPreviewKind === 'video' && src !== fallback
                ? <Box component="video" muted playsInline preload="metadata" aria-hidden="true" src={src}
                    onError={(event) => { event.currentTarget.poster = fallback; }} sx={mediaStyle} />
                : <Box component="img" alt="" loading="lazy" src={src} sx={mediaStyle}
                    onError={(event) => { if (event.currentTarget.getAttribute('src') !== fallback) event.currentTarget.src = fallback; }} />}
              {age < day && <Chip label="Nuevo" size="small" color="primary" sx={{ position: 'absolute', top: 8, left: 8 }} />}
              <Box sx={{ p: 1.5 }}>
                <Typography fontWeight={700}>{moment.recentEventTitle}</Typography>
                <Typography variant="body2" color="text.secondary">
                  <time dateTime={moment.recentPublishedAt}>{relativeTime(age)}</time>
                  {' · '}{moment.recentMomentCount} {moment.recentMomentCount === 1 ? 'momento' : 'momentos'}
                </Typography>
              </Box>
            </Card>
          );
        })}
      </Stack>
    </Box>
  );
}
