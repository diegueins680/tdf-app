import ArtistProfileLink from '../components/ArtistProfileLink';
import { invalidateArtistCatalog } from '../features/releases/catalogQueries';
import { loadArtistCatalogs } from '../api/artistCatalog';
import { PublishedReleaseCard } from '../features/releases/PublishedReleaseCard';
import MarkdownText from '../components/MarkdownText';
import { logger } from '../utils/logger';
import { useMemo, useState } from 'react';
import {
  Alert,
  Autocomplete,
  Box,
  Button,
  Card,
  CardContent,
  Chip,
  Grid,
  IconButton,
  MenuItem,
  Stack,
  TextField,
  Tooltip,
  Typography,
  Tabs,
  Tab,
} from '@mui/material';
import AddIcon from '@mui/icons-material/Add';
import CloudUploadIcon from '@mui/icons-material/CloudUpload';
import RefreshIcon from '@mui/icons-material/Refresh';
import YouTubeIcon from '@mui/icons-material/YouTube';
import PlayArrowIcon from '@mui/icons-material/PlayArrow';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Link as RouterLink } from 'react-router-dom';
import { Admin } from '../api/admin';
import { Fans } from '../api/fans';
import { Records } from '../api/records';
import { musicReleases } from '../api/musicReleases';
import { ApiError } from '../api/client';
import { useSession } from '../session/SessionContext';
import ReleaseArtwork from '../features/releases/ReleaseArtwork';
import { getReleaseArtworkSources } from '../features/releases/resolveReleaseArtwork';
import { useDocumentTitle } from '../hooks/useDocumentTitle';
import type { ArtistProfileDTO, ArtistReleaseDTO, ArtistReleaseUpsert } from '../api/types';
import StreamingPlayer from '../components/StreamingPlayer';
import { SessionGate } from '../components/SessionGate';
import LazyPaginatedList from '../components/LazyPaginatedList';
import { buildReleaseStreamingSources } from '../utils/media';
import { compareReleaseDateValues, formatReleaseDateLabel, parseReleaseTimestamp } from '../utils/releaseDate';
import { friendlyErrorMessage } from '../api/errorMessage';

type ReleaseRow = ArtistReleaseDTO & {
  artistName: string;
  artistCity?: string | null;
  artistHeroImageUrl?: string | null;
};
type SortOrder = 'newest' | 'oldest' | 'artist';
const SORT_ORDER_OPTIONS: readonly SortOrder[] = ['newest', 'oldest', 'artist'];
const isSortOrder = (value: string): value is SortOrder =>
  SORT_ORDER_OPTIONS.some((order) => order === value);

const emptyForm = {
  artistId: null as number | null,
  title: '',
  releaseDate: '',
  description: '',
  coverImageUrl: '',
  spotifyUrl: '',
  youtubeUrl: '',
};

const toNullable = (value: string | null | undefined) => {
  const trimmed = (value ?? '').trim();
  return trimmed.length > 0 ? trimmed : null;
};

const isValidSpotify = (url?: string | null) => {
  if (!url) return false;
  return /spotify\.com\/(track|album|artist|playlist)\//i.test(url);
};
const isValidYoutube = (url?: string | null) => {
  if (!url) return false;
  return /youtube\.com|youtu\.be/i.test(url);
};

export default function LabelReleasesPage() {
  useDocumentTitle('Label / Lanzamientos');
  const qc = useQueryClient();
  const { session } = useSession();
  const partyId = session?.partyId ?? 0;
  const [form, setForm] = useState(emptyForm);
  const [coverFileName, setCoverFileName] = useState('');
  const [search, setSearch] = useState('');
  const [banner, setBanner] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  const [usedFanFallback, setUsedFanFallback] = useState(false);
  const [filterArtistId, setFilterArtistId] = useState<number | null>(null);
  const [filterWindow, setFilterWindow] = useState<'all' | 'upcoming' | 'past'>('all');
  const [sortOrder, setSortOrder] = useState<SortOrder>('newest');

  const artistsQuery = useQuery({
    queryKey: ['admin', 'artists'],
    queryFn: async () => {
      try {
        const adminArtists = await Admin.listArtistProfiles();
        if (adminArtists.length > 0) {
          setUsedFanFallback(false);
          return adminArtists;
        }
        logger.warn('Lista de artistas de admin vacía, usando fallback público.');
      } catch (err) {
        logger.warn('Admin artists fetch failed, falling back to fan list', err);
      }
      setUsedFanFallback(true);
      try {
        return await Fans.listArtists();
      } catch (fanErr) {
        logger.warn('No se pudo cargar artistas de fans', fanErr);
        throw fanErr;
      }
    },
  });

  const releasesQuery = useQuery({
    queryKey: ['admin', 'artist-releases'],
    enabled: artistsQuery.isSuccess,
    retry: false,
    queryFn: async ({ signal }) => {
      const artists = artistsQuery.data ?? [];
      const artistMap = new Map(artists.map((artist) => [artist.apArtistId, artist]));
      const catalogs = await loadArtistCatalogs(artists.map((artist) => artist.apArtistId), signal);
      const legacy: ReleaseRow[] = catalogs.flatMap((catalog) => catalog.entries.flatMap((entry) => {
        if (entry.source !== 'legacy') return [];
        const artist = artistMap.get(catalog.artistId)!;
        return [{ ...entry.release, artistName: artist.apDisplayName,
          artistCity: artist.apCity, artistHeroImageUrl: artist.apHeroImageUrl }];
      }));
      const canonical = catalogs.flatMap((catalog) => catalog.entries.flatMap((entry) => entry.source === 'canonical' ? [entry.release] : []));
      return { legacy, canonical, partial: catalogs.some((catalog) => catalog.unavailableSources.length > 0) };
    },
  });

  // New releases belong in the studio. Until this account can use it (the server keeps
  // it switched off per environment), the form on this page is the only way to add one.
  const studioQuery = useQuery({
    queryKey: ['music-releases', 'mine', partyId],
    queryFn: () => musicReleases.listMine(partyId),
    enabled: partyId > 0,
    retry: false,
    staleTime: 5 * 60 * 1000,
  });
  const studioReady = studioQuery.isSuccess;
  const showLegacyForm = partyId <= 0 || studioQuery.isError;
  // A 403 means the studio is on but this account has no releases of its own to list. It may
  // still manage another artist there, so it keeps the studio link next to the form.
  const showStudioLink = studioReady || (studioQuery.error instanceof ApiError && studioQuery.error.status === 403);

  const recordsQuery = useQuery({
    queryKey: ['records-feed', 'es'],
    queryFn: () => Records.getFeed('es'),
    staleTime: 5 * 60 * 1000,
  });

  const createMutation = useMutation({
    mutationFn: (payload: ArtistReleaseUpsert) => Admin.createArtistRelease(payload),
    onSuccess: async (_result, payload) => {
      setBanner('Release guardado.');
      setError(null);
      setForm(emptyForm);
      setCoverFileName('');
      await invalidateArtistCatalog(qc, payload.aruArtistId);
    },
    onError: (err: unknown) => {
      setBanner(null);
      setError(friendlyErrorMessage(err, 'No se pudo guardar el release.'));
    },
  });

  const artists = useMemo(() => artistsQuery.data ?? [], [artistsQuery.data]);
  const releases = useMemo(() => releasesQuery.data?.legacy ?? [], [releasesQuery.data]);
  const artistsError = useMemo(() => {
    if (!artistsQuery.isError) return null;
    return friendlyErrorMessage(artistsQuery.error, 'No pudimos cargar los artistas.');
  }, [artistsQuery.error, artistsQuery.isError]);

  const filteredReleases = useMemo(() => {
    const term = search.trim().toLowerCase();
    const now = Date.now();
    const filtered = releases.filter((release) => {
      if (filterArtistId && release.arArtistId !== filterArtistId) return false;
      if (filterWindow !== 'all') {
        const ts = parseReleaseTimestamp(release.arReleaseDate);
        if (ts === null) return false;
        if (filterWindow === 'upcoming' && ts < now) return false;
        if (filterWindow === 'past' && ts >= now) return false;
      }
      if (!term) return true;
      const haystack = [
        release.artistName,
        release.arTitle,
        release.arDescription ?? '',
        release.arSpotifyUrl ?? '',
        release.arYoutubeUrl ?? '',
      ]
        .join(' ')
        .toLowerCase();
      return haystack.includes(term);
    });
    return filtered;
  }, [filterArtistId, filterWindow, releases, search]);

  const canonicalReleases = useMemo(() => (releasesQuery.data?.canonical ?? []).filter((release) => {
    if (filterArtistId && release.artistPartyId !== filterArtistId) return false;
    const timestamp = parseReleaseTimestamp(release.releaseAtUtc ?? release.publishedAt);
    if (filterWindow !== 'all' && (timestamp === null
      || (filterWindow === 'upcoming' ? timestamp < Date.now() : timestamp >= Date.now()))) return false;
    return `${release.title} ${release.displayArtist}`.toLowerCase().includes(search.trim().toLowerCase());
  }), [filterArtistId, filterWindow, releasesQuery.data, search]);

  const unifiedReleases = useMemo(() => {
    const rows = [
      ...filteredReleases.map((release) => ({ source: 'legacy' as const, release,
        artist: release.artistName, date: release.arReleaseDate })),
      ...canonicalReleases.map((release) => ({ source: 'canonical' as const, release,
        artist: release.displayArtist, date: release.releaseAtUtc ?? release.publishedAt })),
    ];
    return rows.sort((a, b) => sortOrder === 'artist' ? a.artist.localeCompare(b.artist)
      : compareReleaseDateValues(a.date, b.date, sortOrder === 'oldest' ? 'asc' : 'desc'));
  }, [canonicalReleases, filteredReleases, sortOrder]);

  const handleCoverFileChange = (file: File | null) => {
    if (!file) {
      setForm((prev) => ({ ...prev, coverImageUrl: '' }));
      setCoverFileName('');
      return;
    }
    const maxBytes = 6 * 1024 * 1024;
    if (file.size > maxBytes) {
      setError('El archivo supera 6 MB. Usa una imagen más liviana.');
      return;
    }
    const reader = new FileReader();
    reader.onload = () => {
      if (typeof reader.result === 'string') {
        setForm((prev) => ({ ...prev, coverImageUrl: reader.result as string }));
        setCoverFileName(file.name);
        setError(null);
      } else {
        setError('No pudimos leer la imagen seleccionada.');
        setForm((prev) => ({ ...prev, coverImageUrl: '' }));
      }
    };
    reader.onerror = () => setError('No pudimos leer la imagen seleccionada.');
    reader.readAsDataURL(file);
  };

  const handleCreate = () => {
    setBanner(null);
    setError(null);
    if (!form.artistId) {
      setError('Selecciona un artista.');
      return;
    }
    const title = form.title.trim();
    if (!title) {
      setError('Agrega un título para el release.');
      return;
    }
    const payload: ArtistReleaseUpsert = {
      aruArtistId: form.artistId,
      aruTitle: title,
      aruReleaseDate: toNullable(form.releaseDate),
      aruDescription: toNullable(form.description),
      aruCoverImageUrl: toNullable(form.coverImageUrl),
      aruSpotifyUrl: toNullable(form.spotifyUrl),
      aruYoutubeUrl: toNullable(form.youtubeUrl),
    };
    createMutation.mutate(payload);
  };

  const catalogSummaryRows = [
    ...releases.map((release) => ({ artistId: release.arArtistId, date: release.arReleaseDate })),
    ...(releasesQuery.data?.canonical ?? []).map((release) => ({ artistId: release.artistPartyId,
      date: release.releaseAtUtc ?? release.publishedAt })),
  ];
  const totalReleases = catalogSummaryRows.length;
  const totalArtistsWithReleases = new Set(catalogSummaryRows.map((release) => release.artistId)).size;
  const recentThreshold = Date.now() - 30 * 24 * 60 * 60 * 1000;
  const upcomingOrRecent = catalogSummaryRows.filter((release) => {
    const ts = parseReleaseTimestamp(release.date);
    return ts !== null && ts >= recentThreshold;
  }).length;

  const alertMessage = error ?? banner;
  const reloadButton = (
    <Button
      size="small"
      startIcon={<RefreshIcon />}
      onClick={() => {
        void qc.invalidateQueries({ queryKey: ['admin', 'artists'] });
        void qc.invalidateQueries({ queryKey: ['admin', 'artist-releases'] });
      }}
    >
      Recargar
    </Button>
  );
  const artistsErrorAlert = artistsError && (
    <Alert
      severity="error"
      action={<Button size="small" color="inherit" onClick={() => { void artistsQuery.refetch(); }}>Reintentar</Button>}
    >
      No pudimos cargar los artistas. {artistsError}
    </Alert>
  );

  return (
    <SessionGate message="Inicia sesión como admin para gestionar releases.">
    <Stack spacing={3}>
      <Stack spacing={0.5}>
        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ sm: 'center' }}>
          <Typography variant="h4" fontWeight={700} flex={1}>Label / Releases</Typography>
          {showStudioLink && <Button component={RouterLink} to="/label/releases/nuevo" variant="contained" startIcon={<AddIcon />}>Crear en el estudio</Button>}
        </Stack>
        <Typography variant="body1" color="text.secondary">
          {studioReady
            ? 'Consulta los lanzamientos del catálogo por artista, con sus enlaces para el hub de fans.'
            : 'Gestiona lanzamientos del catálogo, vincúlalos a artistas y agrega links de streaming para el hub de fans.'}
        </Typography>
      </Stack>

      {usedFanFallback && (
        <Alert severity="warning">
          No pudimos cargar artistas con credenciales de admin; mostrando la lista pública como referencia.
          Algunos campos internos pueden no estar disponibles.
        </Alert>
      )}

      {studioReady && (
        <Alert severity="info" action={reloadButton}>
          Los lanzamientos nuevos se crean en el estudio. Los que ya estaban en esta lista quedan solo para consulta.
        </Alert>
      )}
      {!showLegacyForm && artistsErrorAlert}

      {alertMessage && (
        <Alert severity={error ? 'error' : 'success'} onClose={() => (error ? setError(null) : setBanner(null))}>
          {alertMessage}
        </Alert>
      )}

      <Stack spacing={1.5}>
        <Tabs
          value={filterWindow}
          onChange={(_, val: typeof filterWindow) => setFilterWindow(val)}
          variant="scrollable"
          scrollButtons="auto"
        >
          <Tab value="all" label="Todos" />
          <Tab value="upcoming" label="Próximos" />
          <Tab value="past" label="Publicados" />
        </Tabs>
        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ xs: 'flex-start', sm: 'center' }} flexWrap="wrap">
          <Autocomplete
            options={artists}
            value={artists.find((a) => a.apArtistId === filterArtistId) ?? null}
            onChange={(_, value) => setFilterArtistId(value?.apArtistId ?? null)}
            getOptionLabel={(option) => option.apDisplayName}
            renderInput={(params) => <TextField {...params} label="Filtrar por artista" size="small" sx={{ minWidth: 240 }} />}
            sx={{ minWidth: 240 }}
          />
          <TextField
            size="small"
            label="Buscar"
            value={search}
            onChange={(e) => setSearch(e.target.value)}
            placeholder="Busca por título/nota/links"
            sx={{ minWidth: 240 }}
          />
          <TextField
            select
            size="small"
            label="Ordenar"
            value={sortOrder}
            onChange={(e) => {
              const next = e.target.value.trim();
              setSortOrder(isSortOrder(next) ? next : 'newest');
            }}
            sx={{ minWidth: 180 }}
          >
            <MenuItem value="newest">Más recientes</MenuItem>
            <MenuItem value="oldest">Más antiguos</MenuItem>
            <MenuItem value="artist">Por artista</MenuItem>
          </TextField>
          <Button size="small" onClick={() => { setFilterArtistId(null); setFilterWindow('all'); setSearch(''); }}>
            Limpiar filtros
          </Button>
        </Stack>
        <Stack direction="row" spacing={1} flexWrap="wrap">
          {filterArtistId && (
            <Chip
              label={`Artista: ${artists.find((a) => a.apArtistId === filterArtistId)?.apDisplayName ?? ''}`}
              onDelete={() => setFilterArtistId(null)}
            />
          )}
          {filterWindow !== 'all' && (
            <Chip
              label={filterWindow === 'upcoming' ? 'Próximos' : 'Publicados'}
              onDelete={() => setFilterWindow('all')}
            />
          )}
          {search && <Chip label={`Buscar: ${search}`} onDelete={() => setSearch('')} />}
          {sortOrder !== 'newest' && (
            <Chip
              label={
                sortOrder === 'artist'
                  ? 'Orden: artista'
                  : sortOrder === 'oldest'
                    ? 'Orden: antiguos'
                    : 'Orden: recientes'
              }
              onDelete={() => setSortOrder('newest')}
            />
          )}
        </Stack>
      </Stack>
      <Grid container spacing={2}>
        {showLegacyForm && <Grid item xs={12} md={7}>
          <Card>
            <CardContent>
              <Stack spacing={2}>
                <Stack direction="row" justifyContent="space-between" alignItems="center">
                  <Typography variant="h6">Nuevo release</Typography>
                  {reloadButton}
                </Stack>

                {artistsErrorAlert}

                <Autocomplete
                  options={artists}
                  getOptionLabel={(option: ArtistProfileDTO) => option.apDisplayName}
                  loading={artistsQuery.isFetching}
                  noOptionsText={artistsQuery.isFetching ? 'Cargando...' : 'Sin artistas disponibles'}
                  filterOptions={(options, state) => {
                    const term = state.inputValue.trim().toLowerCase();
                    if (!term) return options;
                    return options.filter((opt) => {
                      const haystack = [opt.apDisplayName, opt.apCity ?? '', opt.apSlug ?? '']
                        .join(' ')
                        .toLowerCase();
                      return haystack.includes(term);
                    });
                  }}
                  isOptionEqualToValue={(option, value) => option.apArtistId === value.apArtistId}
                  value={artists.find((a) => a.apArtistId === form.artistId) ?? null}
                  onChange={(_, value) => setForm((prev) => ({ ...prev, artistId: value?.apArtistId ?? null }))}
                  renderInput={(params) => <TextField {...params} label="Artista" placeholder="Busca por nombre" />}
                />
                {!artistsQuery.isFetching && artists.length === 0 && (
                  <Alert severity="info">
                    No encontramos artistas aún. Usa &quot;Recargar&quot; o verifica que existan perfiles en el módulo de artistas.
                  </Alert>
                )}

                <TextField
                  label="Título del release"
                  value={form.title}
                  onChange={(event) => setForm((prev) => ({ ...prev, title: event.target.value }))}
                  required
                  fullWidth
                />

                <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
                  <TextField
                    label="Fecha de lanzamiento"
                    type="date"
                    InputLabelProps={{ shrink: true }}
                    value={form.releaseDate}
                    onChange={(event) => setForm((prev) => ({ ...prev, releaseDate: event.target.value }))}
                    fullWidth
                  />
                  <TextField
                    label="Portada (URL o subir)"
                    value={form.coverImageUrl}
                    onChange={(event) => setForm((prev) => ({ ...prev, coverImageUrl: event.target.value }))}
                    fullWidth
                    InputProps={{
                      endAdornment: (
                        <Tooltip title="Subir archivo">
                          <IconButton component="label" size="small" aria-label="Subir portada del release">
                            <CloudUploadIcon fontSize="small" />
                            <input
                              type="file"
                              accept="image/*"
                              hidden
                              onChange={(event) => handleCoverFileChange(event.target.files?.[0] ?? null)}
                            />
                          </IconButton>
                        </Tooltip>
                      ),
                    }}
                    helperText={
                      coverFileName
                        ? `${coverFileName} · ideal 1:1 y menor a 6MB`
                        : 'Pega una URL o sube una portada JPG/PNG (ideal 1:1, <6MB)'
                    }
                  />
                </Stack>

                <TextField
                  label="Descripción / notas"
                  multiline
                  minRows={3}
                  value={form.description}
                  onChange={(event) => setForm((prev) => ({ ...prev, description: event.target.value }))}
                  fullWidth
                />

                <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
                  <TextField
                    label="Link de Spotify"
                    value={form.spotifyUrl}
                    onChange={(event) => setForm((prev) => ({ ...prev, spotifyUrl: event.target.value }))}
                    fullWidth
                    placeholder="https://open.spotify.com/album/..."
                    error={Boolean(form.spotifyUrl && !isValidSpotify(form.spotifyUrl))}
                    helperText={
                      form.spotifyUrl && !isValidSpotify(form.spotifyUrl)
                        ? 'Usa un enlace válido de Spotify (track/album/artist/playlist).'
                        : undefined
                    }
                  />
                  <TextField
                    label="Link de YouTube"
                    value={form.youtubeUrl}
                    onChange={(event) => setForm((prev) => ({ ...prev, youtubeUrl: event.target.value }))}
                    fullWidth
                    placeholder="https://youtu.be/..."
                    error={Boolean(form.youtubeUrl && !isValidYoutube(form.youtubeUrl))}
                    helperText={
                      form.youtubeUrl && !isValidYoutube(form.youtubeUrl)
                        ? 'Pega un enlace válido de YouTube.'
                        : undefined
                    }
                  />
                </Stack>
                <Stack direction="row" spacing={1} flexWrap="wrap">
                  {form.spotifyUrl && isValidSpotify(form.spotifyUrl) && (
                    <Chip label="Spotify listo" color="success" size="small" icon={<PlayArrowIcon fontSize="small" />} />
                  )}
                  {form.youtubeUrl && isValidYoutube(form.youtubeUrl) && (
                    <Chip label="YouTube listo" color="success" size="small" icon={<YouTubeIcon fontSize="small" />} />
                  )}
                </Stack>

                <Box display="flex" justifyContent="flex-end">
                  <Button
                    variant="contained"
                    startIcon={<AddIcon />}
                    onClick={handleCreate}
                    disabled={createMutation.isPending}
                  >
                    {createMutation.isPending ? 'Guardando...' : 'Agregar release'}
                  </Button>
                </Box>
              </Stack>
            </CardContent>
          </Card>
        </Grid>}

        <Grid item xs={12} md={showLegacyForm ? 5 : 12}>
          <Card>
            <CardContent>
              <Stack spacing={2}>
                <Typography variant="h6">Resumen rápido</Typography>
                <Stack direction="row" spacing={1} flexWrap="wrap">
                  <Chip label={`Releases: ${totalReleases}`} color="primary" />
                  <Chip label={`Artistas: ${totalArtistsWithReleases}`} />
                  <Chip label={`Últimos 30 días: ${upcomingOrRecent}`} />
                </Stack>
                <Typography variant="body2" color="text.secondary">
                  Los releases se muestran automáticamente en el hub de fans y en la vista pública de Records.
                  Completa al menos un link de Spotify o YouTube para habilitar el reproductor embebido.
                </Typography>
              </Stack>
            </CardContent>
          </Card>
        </Grid>
      </Grid>

      <Card>
        <CardContent>
          <Stack spacing={2}>
            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2} alignItems={{ sm: 'center' }}>
              <Typography variant="h6" sx={{ flexGrow: 1 }}>
                Lanzamientos del catálogo
              </Typography>
              <TextField
                size="small"
                label="Buscar"
                placeholder="Filtra por artista, título o plataforma"
                value={search}
                onChange={(event) => setSearch(event.target.value)}
              />
            </Stack>

            {releasesQuery.isLoading && <Typography color="text.secondary">Cargando releases...</Typography>}
            {releasesQuery.isError && (
              <Alert severity="error">No pudimos cargar los releases. Intenta nuevamente.</Alert>
            )}
            {!releasesQuery.isLoading && !releasesQuery.isError && !releasesQuery.data?.partial && filteredReleases.length === 0 && canonicalReleases.length === 0 && (
              <Typography color="text.secondary">No hay releases registrados aún.</Typography>
            )}

            {releasesQuery.data?.partial && <Alert severity="warning" action={<Button onClick={() => { void releasesQuery.refetch(); }}>Reintentar</Button>}>No pudimos cargar todas las fuentes del catálogo.</Alert>}
            <LazyPaginatedList
              items={unifiedReleases}
              pagination={{
                itemLabel: 'lanzamientos',
                initialRowsPerPage: 12,
                resetKey: [search.trim(), filterArtistId ?? 'all', filterWindow, sortOrder].join('|'),
              }}
              renderItems={(visibleReleases) => (
                <Grid container spacing={2}>
                  {visibleReleases.map((entry) => {
                    if (entry.source === 'canonical') return <Grid item key={`canonical:${entry.release.id}`} xs={12} md={6}>
                      <PublishedReleaseCard compact release={entry.release} />
                    </Grid>;
                    const release = entry.release;
                    const artworkSources = getReleaseArtworkSources(release, recordsQuery.data?.releases ?? []);
                    const sources = buildReleaseStreamingSources({
                      arReleaseId: release.arReleaseId,
                      arArtistId: release.arArtistId,
                      arTitle: release.arTitle,
                      arReleaseDate: release.arReleaseDate,
                      arDescription: release.arDescription,
                      arCoverImageUrl: release.arCoverImageUrl,
                      arSpotifyUrl: release.arSpotifyUrl,
                      arYoutubeUrl: release.arYoutubeUrl,
                    });
                    return (
                      <Grid item xs={12} md={6} key={`${release.arArtistId}-${release.arReleaseId}`}>
                    <Card sx={{ height: '100%', display: 'flex', flexDirection: 'column' }}>
                      <CardContent sx={{ flex: 1, display: 'flex', flexDirection: 'column', gap: 1.5 }}>
                        <Stack direction="row" spacing={2}>
                          <ReleaseArtwork sources={artworkSources} title={release.arTitle} artistName={release.artistName} />
                          <Stack spacing={0.5} flex={1} minWidth={0}>
                            <Stack direction="row" alignItems="center" spacing={1} justifyContent="space-between">
                              <Typography variant="h6" noWrap>
                                {release.arTitle}
                              </Typography>
                              <Chip
                                label={formatReleaseDateLabel(release.arReleaseDate, {
                                  day: 'numeric',
                                  month: 'short',
                                  year: 'numeric',
                                })}
                                size="small"
                              />
                            </Stack>
                            <Typography variant="body2" color="text.secondary">
                              <ArtistProfileLink partyId={release.arArtistId}>{release.artistName}</ArtistProfileLink>
                              {release.artistCity ? ` · ${release.artistCity}` : ''}
                            </Typography>
                            {release.arDescription && (
                              <MarkdownText inline variant="body2" color="text.secondary" noWrap>
                                {release.arDescription}
                              </MarkdownText>
                            )}
                            <Stack direction="row" spacing={1} flexWrap="wrap">
                              {(() => {
                                const spotifyProps = release.arSpotifyUrl
                                  ? { component: 'a' as const, href: release.arSpotifyUrl, target: '_blank', rel: 'noopener noreferrer' }
                                  : {};
                                const youtubeProps = release.arYoutubeUrl
                                  ? { component: 'a' as const, href: release.arYoutubeUrl, target: '_blank', rel: 'noopener noreferrer' }
                                  : {};
                                return (
                                  <>
                                    <Button
                                      {...spotifyProps}
                                      variant="contained"
                                      size="small"
                                      startIcon={<PlayArrowIcon />}
                                      disabled={!release.arSpotifyUrl}
                                    >
                                      Spotify
                                    </Button>
                                    <Button
                                      {...youtubeProps}
                                      variant="outlined"
                                      size="small"
                                      startIcon={<YouTubeIcon />}
                                      disabled={!release.arYoutubeUrl}
                                    >
                                      YouTube
                                    </Button>
                                    {showLegacyForm && <Button
                                      size="small"
                                      variant="text"
                                      onClick={() => {
                                        setForm({
                                          artistId: release.arArtistId,
                                          title: `${release.arTitle} (copia)`,
                                          releaseDate: release.arReleaseDate ?? '',
                                          description: release.arDescription ?? '',
                                          coverImageUrl: release.arCoverImageUrl ?? '',
                                          spotifyUrl: release.arSpotifyUrl ?? '',
                                          youtubeUrl: release.arYoutubeUrl ?? '',
                                        });
                                        setCoverFileName('');
                                        setBanner('Formulario rellenado a partir de este release.');
                                        window.scrollTo({ top: 0, behavior: 'smooth' });
                                      }}
                                    >
                                      Duplicar
                                    </Button>}
                                  </>
                                );
                              })()}
                            </Stack>
                          </Stack>
                        </Stack>

                        {sources.length > 0 && (
                          <StreamingPlayer
                            title={release.arTitle}
                            artist={release.artistName}
                            posterUrl={artworkSources[0]}
                            sources={sources}
                            variant="compact"
                          />
                        )}
                      </CardContent>
                    </Card>
                  </Grid>
                    );
                  })}
                </Grid>
              )}
            />
          </Stack>
        </CardContent>
      </Card>
    </Stack>
    </SessionGate>
  );
}
