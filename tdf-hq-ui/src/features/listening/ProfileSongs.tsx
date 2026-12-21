import { Alert, Box, Button, Stack, Typography } from '@mui/material';
import { RadioLink } from '../../player/RadioLink';
import PlayArrow from '@mui/icons-material/PlayArrow';
import { useInfiniteQuery, useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Link, useParams } from 'react-router-dom';
import { get, put } from '../../api/client';
import type { MusicPublicTrackSearchHit } from '../../api/musicReleases';
import { usePlayer } from '../../player/PlayerProvider';
import { publicMusicTrack } from '../../player/publicMusicTrack';
import { PLAYER_LOAD_TRACK_EVENT, type LoadPlayerTrackDetail } from '../../player/types';
import { useSession } from '../../session/SessionContext';
import { isNotFoundError } from '../../utils/notFoundError';

type Song = Omit<MusicPublicTrackSearchHit, 'releaseTitle' | 'releaseSlug'> & { playCount?: number };
interface Chart { published: boolean; songs: Song[] }

function SongList({ songs, artist }: { songs: Song[]; artist?: string }) {
  const player = usePlayer();
  const first = songs[0];
  if (!first) return null;
  const playSong = (song: Song) => {
    const queue = songs.map(publicMusicTrack);
    const track = queue.find(item => item.id === song.trackId);
    if (!track) return;
    window.dispatchEvent(new CustomEvent(PLAYER_LOAD_TRACK_EVENT, {
      detail: { track, queue, autoplay: true, startPositionMs: 0, stopAtEnd: true } satisfies LoadPlayerTrackDetail,
    }));
  };
  return <Stack spacing={1}>
    {artist && <Button variant="contained" startIcon={<PlayArrow />} sx={{ alignSelf: 'flex-start' }}
      onClick={() => playSong(first)} aria-label={`Reproducir a ${artist}, empezando por ${first.title}`}>
      Reproducir artista · {first.title}
    </Button>}
    <Box component="ol" sx={{ my: 0, pl: 3, maxHeight: 264, overflowY: 'auto' }}>
      {songs.map(song => {
        const active = player.currentTrack?.recordingId === song.recordingId && player.status === 'playing';
        return <li key={song.recordingId}>
          <Button color="inherit" startIcon={<PlayArrow />} sx={{ minHeight: 44, textTransform: 'none', textAlign: 'left' }}
            aria-current={active ? 'true' : undefined} onClick={() => playSong(song)}
            aria-label={`Reproducir ${song.title} de ${song.displayArtist}`}>
            {song.title} · {song.displayArtist}
          </Button>
          {active && <Typography component="span" variant="caption">Sonando</Typography>}
          {song.playCount !== undefined && <Typography component="span" variant="caption">
            {song.playCount} {song.playCount === 1 ? 'escucha' : 'escuchas'}
          </Typography>}
        </li>;
      })}
    </Box>
  </Stack>;
}

export function ArtistSongs({ artistId, name }: { artistId: number; name: string }) {
  const songs = useInfiniteQuery({
    queryKey: ['artist-profile-songs', artistId],
    initialPageParam: 0,
    queryFn: ({ pageParam, signal }) => get<Song[]>(`/music/artists/${artistId}/songs?offset=${pageParam}`, { signal }),
    getNextPageParam: (page, _pages, offset) => page.length === 50 ? offset + 50 : undefined,
    retry: false,
  });
  const items = [...new Map((songs.data?.pages.flat() ?? []).map(song => [song.recordingId, song])).values()];
  if (isNotFoundError(songs.error)) return null;
  return <Stack spacing={1}>
    {items.length > 0 && <SongList songs={items} artist={name} />}
    {songs.isPending && <Typography role="status">Cargando canciones…</Typography>}
    {!songs.isPending && !songs.isError && !items.length && <Stack alignItems="flex-start"><Typography>No hay canciones disponibles para escuchar en TDF.</Typography><RadioLink /></Stack>}
    {songs.isError && <Button onClick={() => void (songs.isFetchNextPageError ? songs.fetchNextPage() : songs.refetch())}>
      Reintentar carga de canciones</Button>}
    {songs.hasNextPage && !songs.isFetchNextPageError && <Button disabled={songs.isFetchingNextPage}
      onClick={() => void songs.fetchNextPage()}>Ver más canciones</Button>}
  </Stack>;
}

export function ListenerChart({ partyId, standalone = false }: { partyId: number; standalone?: boolean }) {
  const { session, loading } = useSession();
  const own = session?.partyId === partyId;
  const client = useQueryClient();
  const chart = useQuery({
    queryKey: ['listener-chart', partyId, own ? 'owner' : 'public'],
    queryFn: async ({ signal }) => {
      const result = await get<Chart>(own ? '/music/me/top-songs' : `/music/listeners/${partyId}/top-songs`, { signal });
      if (!result || typeof result.published !== 'boolean' || !Array.isArray(result.songs)) {
        throw new Error('Respuesta de lista de canciones inválida.');
      }
      return result;
    },
    enabled: !loading, retry: false, gcTime: 0, refetchInterval: 15_000,
  });
  const share = useMutation({
    mutationFn: (published: boolean) => put('/music/me/top-songs/published', published),
    onSuccess: () => client.invalidateQueries({ queryKey: ['listener-chart', partyId] }),
  });
  if (isNotFoundError(chart.error)) return standalone ? <Typography>Esta lista no está disponible.</Typography> : null;
  if (chart.isError) return <Button onClick={() => void chart.refetch()}>Reintentar carga de canciones más escuchadas</Button>;
  if (!chart.data || loading) return standalone ? <Typography role="status">Cargando lista…</Typography> : null;
  return <Stack component="section" spacing={1.5} sx={{ p: 2 }}>
    <Typography component={standalone ? 'h1' : 'h2'} variant="h6">Canciones más escuchadas</Typography>
    <Typography variant="body2">Últimos 30 días</Typography>
    {chart.data.songs.length ? <SongList songs={chart.data.songs} /> : <Typography>Todavía no hay escuchas en esta lista.</Typography>}
    {own && <Stack spacing={1} alignItems="flex-start">
      <Typography variant="body2">{chart.data.published ? 'Cualquiera con el enlace puede ver tu lista.' : 'Solo tú puedes ver tu lista.'}</Typography>
      <Button variant="outlined" disabled={share.isPending || chart.isFetching}
        onClick={() => share.mutate(!chart.data.published)}>{chart.data.published ? 'Hacer privada' : 'Publicar mi lista'}</Button>
      {share.isError && <Alert severity="error">No se pudo cambiar la visibilidad. Vuelve a intentarlo.</Alert>}
    </Stack>}
    {chart.data.published && !standalone && <Button component={Link} to={`/perfil/${partyId}/canciones`}>Abrir enlace público</Button>}
  </Stack>;
}

export default function SharedChartPage() {
  const { partyId } = useParams();
  const id = Number(partyId);
  if (!partyId || !/^[1-9]\d*$/.test(partyId) || !Number.isSafeInteger(id)) return <Typography>Esta lista no está disponible.</Typography>;
  return <ListenerChart key={id} partyId={id} standalone />;
}
