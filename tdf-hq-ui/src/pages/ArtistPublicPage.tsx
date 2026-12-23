import MediaFrame from '../components/MediaFrame';
import { ArtistSongs } from '../features/listening/ProfileSongs';
import { buildArtistPublicPath } from '../utils/artistIdentity';
import { invalidateArtistAudience, setArtistFollowing } from '../features/fans/artistAudience';
import { PublishedReleaseCard } from '../features/releases/PublishedReleaseCard';
import { loadArtistCatalog } from '../api/artistCatalog';
import MarkdownText from '../components/MarkdownText';
import ArtistVideoLibrary from '../components/ArtistVideoLibrary';
import { PublicationAnchor, usePublicationSelection } from '../features/interactions/PublicationSelection';
import { InteractionPanel } from '../features/interactions/InteractionPanel';
import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { useMetaTags } from '../hooks/useMetaTags';
import { artistProfilePath } from '../utils/artistProfilePath';
import {
  Alert,
  Box,
  Button,
  Card,
  CardContent,
  CardMedia,
  Chip,
  CircularProgress,
  Divider,
  Grid,
  Link,
  Skeleton,
  Stack,
  Typography,
} from '@mui/material';
import FavoriteIcon from '@mui/icons-material/Favorite';
import FavoriteBorderIcon from '@mui/icons-material/FavoriteBorder';
import GroupsIcon from '@mui/icons-material/Groups';
import LaunchIcon from '@mui/icons-material/Launch';
import { Link as RouterLink, useLocation, useNavigate, useParams } from 'react-router-dom';
import { Fans } from '../api/fans';
import { reconcileFollowState } from '../features/fans/reconcileFollowState';
import type { ArtistReleaseDTO } from '../api/types';
import { getActiveSession, useSession } from '../session/SessionContext';
import { getArtistHeroImage } from '../utils/artistFallbacks';
import ArtistProfileImage from '../components/ArtistProfileImage';
import ArtistProfileShare from '../components/ArtistProfileShare';
import { isArtistShareVisit } from '../utils/artistSharing';
import { parseArtistJson, parseArtistTextItems } from '../utils/artistProfileContent';
import ArtistSocialPosts from '../components/ArtistSocialPosts';
import ArtistFansList from '../components/ArtistFansList';
import ArtistPhotoGallery from '../components/ArtistPhotoGallery';
import LazyPaginatedList from '../components/LazyPaginatedList';
import { formatDateForUser } from '../utils/formatters';
import { getAnalyticsClient } from '../analytics/posthog';
import { captureFirstValueOnce } from '../analytics/onboardingProgress';
import { ArtistMerchStores } from '../components/merch/MerchReputationSummary';
import ArtistTipCard from '../features/fans/ArtistTipCard';
import { recordVideoConversion, videoAttribution } from '../services/videoAttribution';
import { VideoCampaigns } from '../api/videoCampaigns';
import { safeArtistId, buildArtistFollowAuthPath, isArtistFollowResume } from '../utils/artistFollowIntent';
export { buildArtistFollowAuthPath, isArtistFollowResume } from '../utils/artistFollowIntent';
import { useTranslation } from 'react-i18next';
import { useQuietPublicShell } from '../utils/publicShellQuiet';

interface ReleaseCardProps {
  release: ArtistReleaseDTO;
}

interface FollowCommand {
  attributionSearch: string;
  artistId: number;
  viewerId: number;
  segment: string;
  wasFollowing: boolean;
  resume: boolean;
  isCurrent: () => boolean;
  ownsProfile: () => boolean;
  ownsSession: () => boolean;
}

type ArtistPublicPageDisplayContract = Readonly<{
  releaseDescriptionPreviewChars: number;
}>;

// Invariant: public release cards show a bounded description preview so the
// card grid remains comparable while preserving the original release content.
const ARTIST_PUBLIC_PAGE_DISPLAY_CONTRACTS = {
  releaseDescriptionPreviewChars: 100 + 4 * 10,
} as const satisfies ArtistPublicPageDisplayContract;

const parseJsonObject = (raw?: string | null): Record<string, unknown> => {
  if (!raw) return {};
  const parsed = parseArtistJson(raw);
  return parsed && typeof parsed === 'object' && !Array.isArray(parsed)
    ? parsed as Record<string, unknown>
    : {};
};

const parseOfficialLinks = (raw?: string | null) => Object.entries(parseJsonObject(raw))
  .filter((entry): entry is [string, string] => typeof entry[1] === 'string' && /^https?:\/\//i.test(entry[1]));

const parseDiscography = (raw?: string | null) => {
  if (!raw) return [];
  const parsedDiscography = parseArtistJson(raw);
  if (Array.isArray(parsedDiscography)) {
    return parsedDiscography.flatMap((item) => {
      if (typeof item === 'string') return [{ title: item, detail: '' }];
      if (!item || typeof item !== 'object') return [];
      const releaseRecord = item as Record<string, unknown>;
      if (typeof releaseRecord['title'] !== 'string') return [];
      const detail = [releaseRecord['type'], releaseRecord['firstReleaseDate']]
        .filter((part) => typeof part === 'string')
        .join(' · ');
      return [{ title: releaseRecord['title'], detail }];
    });
  }
  // Legacy profiles may contain plain text rather than structured releases.
  return [{ title: raw, detail: '' }];
};

const responsiveSourceSet = (raw: string | null | undefined, format: 'avif' | 'webp') => {
  const values = parseJsonObject(raw)[format];
  if (!Array.isArray(values)) return null;
  const sourceSet = values.flatMap((sourceCandidate) => {
    if (!sourceCandidate || typeof sourceCandidate !== 'object') return [];
    const sourceRecord = sourceCandidate as Record<string, unknown>;
    return typeof sourceRecord['url'] === 'string' && typeof sourceRecord['width'] === 'number'
      ? [`${sourceRecord['url']} ${sourceRecord['width']}w`]
      : [];
  }).join(', ');
  return sourceSet || null;
};

function ReleaseCard({ release }: ReleaseCardProps) {
  const releaseDate = release.arReleaseDate
    ? formatDateForUser(release.arReleaseDate, {
        year: 'numeric',
        month: 'short',
        day: 'numeric',
      })
    : null;
  const descriptionMaxLength = ARTIST_PUBLIC_PAGE_DISPLAY_CONTRACTS.releaseDescriptionPreviewChars;
  const description = release.arDescription && release.arDescription.length > descriptionMaxLength
    ? `${release.arDescription.slice(0, descriptionMaxLength)}…`
    : release.arDescription;

  return (
    <Card variant="outlined" sx={{ borderRadius: 3, height: '100%' }}>
      {release.arCoverImageUrl && (
        <CardMedia component="img" height="180" image={release.arCoverImageUrl} alt={release.arTitle} loading="lazy" />
      )}
      <CardContent>
        <Stack spacing={1}>
          <Typography component="h3" fontWeight={800}>{release.arTitle}</Typography>
          {releaseDate && (
            <Typography variant="caption" color="text.secondary">
              {releaseDate}
            </Typography>
          )}
          {description && (
            <MarkdownText variant="body2" color="text.secondary">
              {description}
            </MarkdownText>
          )}
          <Stack direction="row" spacing={1} flexWrap="wrap">
            {release.arSpotifyUrl && (
              <Button size="small" component="a" href={release.arSpotifyUrl} target="_blank" rel="noopener noreferrer" aria-label={`Escuchar ${release.arTitle} en Spotify (abre en nueva pestaña)`}>
                Spotify
              </Button>
            )}
            {release.arYoutubeUrl && (
              <Button size="small" component="a" href={release.arYoutubeUrl} target="_blank" rel="noopener noreferrer" aria-label={`Ver ${release.arTitle} en YouTube (abre en nueva pestaña)`}>
                YouTube
              </Button>
            )}
          </Stack>
        </Stack>
      </CardContent>
    </Card>
  );
}

export default function ArtistPublicPage() {
  const { t, i18n } = useTranslation();
  const { slugOrId } = useParams();
  const location = useLocation();
  const navigate = useNavigate();
  const qc = useQueryClient();
  const { session, loading: sessionLoading } = useSession();
  const viewerId = session?.partyId ?? null;
  const hasToken = Boolean(session && safeArtistId(viewerId) && !sessionLoading);
  const mountedRef = useRef(true);
  const pendingRef = useRef(false);
  const consumedResumeKeyRef = useRef<string | null>(null);
  const sharedViewRef = useRef<string | null>(null);
  const sharedFollowsRef = useRef(new Set<string>());
  const [recoveredCommand, setRecoveredCommand] = useState<FollowCommand | null>(null);
  useEffect(() => {
    mountedRef.current = true;
    return () => { mountedRef.current = false; };
  }, []);

  const segment = (slugOrId ?? '').trim();

  const artistQuery = useQuery({
    queryKey: ['public-artist', segment],
    queryFn: () => Fans.getPublicArtist(segment),
    enabled: Boolean(segment),
    retry: false,
  });

  const artistId = artistQuery.data?.apArtistId ?? null;
  const campaignAccess = useQuery({
    queryKey: ['artist-launch-access', viewerId, artistId],
    queryFn: () => VideoCampaigns.list(artistId!),
    enabled: Boolean(hasToken && artistId), retry: false,
  });
  // Most artists have no fan club, and the club page answers "not found" for
  // them whether or not the visitor signs in. Offer the link only once the
  // public club is known to exist (the club page reuses this cached answer).
  const clubQuery = useQuery({
    queryKey: ['fan-club', artistId, 'public'],
    queryFn: () => Fans.getClub(artistId!),
    enabled: Boolean(artistId),
    retry: false,
    staleTime: 5 * 60_000,
  });
  const profileLink = useMemo(() => {
    const artist = artistQuery.data;
    if (!artist) return null;
    return buildArtistPublicPath(artist.apArtistId, artist.apSlug);
  }, [artistQuery.data]);
  const viewRef = useRef({ session, artistId, pathname: location.pathname, key: location.key, generation: 0 });
  const previousView = viewRef.current;
  const generation = previousView.generation + Number(previousView.session !== session
    || previousView.artistId !== artistId || previousView.pathname !== location.pathname);
  // A -> B -> A must not revive a receipt from the first profile/session lifetime.
  viewRef.current = { session, artistId, pathname: location.pathname, key: location.key, generation };
  const resumeFollow = hasToken && isArtistFollowResume(location.search, artistId);
  const clearResume = useCallback(() => {
    // The receipt and settled-query effect can run before navigation commits.
    // Consume this location once so a second replacement cannot invalidate
    // the next explicit follow command after the first replacement commits.
    if (consumedResumeKeyRef.current === location.key) return;
    consumedResumeKeyRef.current = location.key;
    const params = new URLSearchParams(location.search);
    params.delete('resume');
    params.delete('artistId');
    const search = params.toString();
    void navigate({ pathname: location.pathname, search: search ? `?${search}` : '', hash: location.hash }, { replace: true });
  }, [location.hash, location.key, location.pathname, location.search, navigate]);

  const catalogQuery = useQuery({
    queryKey: ['artist-release-catalog', artistId],
    queryFn: ({ signal }) => loadArtistCatalog(artistId!, signal),
    enabled: Boolean(artistId),
    retry: false,
  });

  const followsQuery = useQuery({
    queryKey: ['fan-follows', viewerId],
    queryFn: Fans.listFollows,
    enabled: Boolean(viewerId && hasToken),
    retry: false,
  });

  const isFollowing = useMemo(() => {
    if (!artistId) return false;
    return followsQuery.data?.some((follow) => follow.ffArtistId === artistId) ?? false;
  }, [artistId, followsQuery.data]);

  useEffect(() => {
    if (!artistId || !videoAttribution(location.search)) return;
    getAnalyticsClient().capture('video_campaign_profile_view', { ...videoAttribution(location.search), artistId });
    if (session?.partyId) void recordVideoConversion(location.search, artistId, 'registration').catch(() => undefined);
  }, [artistId, location.search, session?.partyId]);
  useEffect(() => {
    if (!artistId || !isArtistShareVisit(location.search)) return;
    const key = String(artistId);
    if (sharedViewRef.current === key) return;
    sharedViewRef.current = key;
    getAnalyticsClient().capture('artist_shared_viewed', { artist_id: artistId, platform: 'web' });
  }, [artistId, location.search]);

  const acceptConfirmedState = (command: FollowCommand) => {
    if (!command.ownsProfile()) return;
    if (!command.wasFollowing) {
      const key = `${command.viewerId}:${command.artistId}`;
      if (isArtistShareVisit(command.attributionSearch) && !sharedFollowsRef.current.has(key)) {
        sharedFollowsRef.current.add(key);
        getAnalyticsClient().capture('artist_shared_visit_to_follow', { artist_id: command.artistId, platform: 'web' });
      }
      void recordVideoConversion(command.attributionSearch, command.artistId, 'follow').catch(() => undefined);
      // The completion endpoint checks actual server event evidence and only
      // its newlyCompleted receipt can emit first-value analytics.
      void captureFirstValueOnce(getAnalyticsClient(), command.viewerId, 'artist_followed', undefined, command.ownsProfile)
        .catch(() => undefined);
    }
    // A delayed receipt must not restore an earlier search or hash.
    if (command.resume && !command.wasFollowing && command.isCurrent()) clearResume();
  };

  const recoverFollow = async (command: FollowCommand) => {
    const following = await reconcileFollowState(qc, command);
    if (following === null) return;
    void qc.invalidateQueries({ queryKey: ['fan-artists'] });
    void qc.invalidateQueries({ queryKey: ['public-artist', command.segment] });
    if (following !== command.wasFollowing && command.ownsProfile()) {
      setRecoveredCommand(command);
      acceptConfirmedState(command);
    }
  };

  const followMutation = useMutation({
    mutationFn: async (command: FollowCommand) => {
      if (!command.isCurrent()) throw new Error('Follow context changed');
      await setArtistFollowing(command, !command.wasFollowing);
    },
    onSuccess: (_result, command) => {
      // The server write committed even if this profile or navigation lifetime ended.
      void invalidateArtistAudience(qc, command.viewerId, command.artistId);
      acceptConfirmedState(command);
    },
    onError: (_error, command) => recoverFollow(command),
    onSettled: () => { pendingRef.current = false; },
  });

  const toggleFollow = () => {
    if (pendingRef.current || !hasToken || !session || getActiveSession() !== session
      || !safeArtistId(artistId) || !safeArtistId(viewerId)
      || !followsQuery.isSuccess || followsQuery.isFetching) return;
    const pathname = location.pathname;
    const key = location.key;
    const ownsProfile = () => mountedRef.current && getActiveSession() === session
      && viewRef.current.session === session && viewRef.current.artistId === artistId
      && viewRef.current.pathname === pathname && viewRef.current.generation === generation;
    pendingRef.current = true;
    followMutation.mutate({
      artistId, viewerId, segment, attributionSearch: location.search, wasFollowing: isFollowing, resume: resumeFollow,
      ownsProfile, ownsSession: () => getActiveSession() === session,
      isCurrent: () => ownsProfile() && viewRef.current.key === key,
    });
  };

  useEffect(() => {
    if (!resumeFollow || !isFollowing || !followsQuery.isSuccess || followsQuery.isFetching
      || getActiveSession() !== session || pendingRef.current) return;
    clearResume();
  }, [clearResume, followMutation.isPending, followsQuery.isFetching, followsQuery.isSuccess, isFollowing, resumeFollow, session]);

  const artist = artistQuery.data ?? null;
  const releases = catalogQuery.data?.entries.flatMap((entry) => entry.source === 'legacy' ? [entry.release] : []) ?? [];
  const canonicalReleases = catalogQuery.data?.entries.flatMap((entry) => entry.source === 'canonical' ? [entry.release] : []) ?? [];
  const catalogIncomplete = catalogQuery.isError || (catalogQuery.data?.unavailableSources.length ?? 0) > 0;

  const releaseSelection = usePublicationSelection('release', releases.map((release) => release.arReleaseId), catalogQuery.isLoading);

  // The shell stops promoting TDF Mobile beside "we could not find this artist".
  useQuietPublicShell(Boolean(segment) && artistQuery.isError);

  useMetaTags({
    pending: artistQuery.isLoading,
    title: artist?.apDisplayName ?? (artistQuery.isError ? 'Artista no encontrado' : 'Artista'),
    ...(artistQuery.isError ? { robots: 'noindex,follow' } : {}),
    description: artist ? (artist.apBio?.trim() ? artist.apBio.trim().slice(0, 160) : `Música, videos y eventos de ${artist.apDisplayName} en TDF Records.`) : undefined,
    // One address per artist: /artista/590, /a/590 and /artista/skanka are the same page.
    canonical: artist ? `${window.location.origin}${artistProfilePath(artist.apArtistId, artist.apSlug)}` : undefined,
    ogImage: artist?.apHeroImageUrl ?? undefined,
    ogType: 'profile',
  });

  if (!segment) {
    return (
      <Box py={4}>
        <Alert severity="warning">Link inválido.</Alert>
      </Box>
    );
  }

  if (artistQuery.isError) {
    return (
      <Box py={4}>
        <Alert
          severity="info"
          action={
            <Button component={RouterLink} to="/fans" color="inherit" size="small">
              Ver artistas
            </Button>
          }
        >
          No encontramos este artista.
        </Alert>
      </Box>
    );
  }

  if (artistQuery.isLoading && !artist) {
    return (
      // Shaped like the profile it becomes (cover, then text) and as tall as the
      // first screen, so nothing below is drawn here and then pushed away.
      <Box sx={{ maxWidth: 1040, mx: 'auto', minHeight: '100vh' }}>
        <Skeleton variant="rounded" aria-hidden sx={{ height: { xs: 220, md: 280 }, borderRadius: 4 }} />
        <Box py={3} display="flex" alignItems="center" gap={1.5}>
          <CircularProgress size={20} aria-label="Cargando perfil del artista" />
          <Typography>Cargando perfil...</Typography>
        </Box>
      </Box>
    );
  }

  if (!artist) {
    return (
      <Box py={4}>
        <Alert severity="warning">No pudimos cargar este perfil.</Alert>
      </Box>
    );
  }

  const heroImage = getArtistHeroImage(artist.apHeroLandscapeUrl ?? artist.apHeroImageUrl, artist.apSlug, artist.apDisplayName);
  const avatarImage = artist.apHeroSquareUrl ?? heroImage;
  const spotifyUrl =
    artist.apSpotifyUrl ?? (artist.apSpotifyArtistId ? `https://open.spotify.com/artist/${artist.apSpotifyArtistId}` : null);
  const youtubeUrl =
    artist.apYoutubeUrl ??
    (artist.apYoutubeChannelId ? `https://www.youtube.com/channel/${artist.apYoutubeChannelId}` : null);
  const officialLinks = parseOfficialLinks(artist.apSocialLinks);
  const discography = parseDiscography(artist.apDiscography);
  const highlights = parseArtistTextItems(artist.apHighlights);
  const achievements = parseArtistTextItems(artist.apAchievements);
  const avifSourceSet = responsiveSourceSet(artist.apHeroResponsiveUrls, 'avif');
  const webpSourceSet = responsiveSourceSet(artist.apHeroResponsiveUrls, 'webp');

  const canClaim = artist.apHasUserAccount === false;
  const isSelf = viewerId === artist.apArtistId;

  return (
    <Box sx={{ maxWidth: 1040, mx: 'auto' }}>
      <Card sx={{ borderRadius: 4, overflow: 'hidden' }} variant="outlined">
        <section aria-labelledby="artist-hero">
        <Box
          sx={{
            position: 'relative',
            minHeight: { xs: 220, md: 280 },
            bgcolor: '#0b1224',
          }}
        >
          <ArtistProfileImage
            artistName={artist.apDisplayName}
            imageUrl={heroImage}
            alt=""
            eager
            width={1040}
            height={280}
            avifSourceSet={avifSourceSet}
            webpSourceSet={webpSourceSet}
            sizes="(max-width: 1040px) 100vw, 1040px"
            objectPosition={artist.apHeroFocalPoint ?? 'center'}
            sx={{ position: 'absolute', inset: 0, width: '100%', height: '100%' }}
          />
          <Box
            sx={{
              position: 'absolute',
              inset: 0,
              background:
                'linear-gradient(135deg, rgba(2,6,23,0.78) 0%, rgba(2,6,23,0.45) 45%, rgba(2,6,23,0.78) 100%)',
            }}
          />
          <Stack
            spacing={1.5}
            sx={{
              position: 'relative',
              p: { xs: 2.5, md: 4 },
              height: '100%',
              justifyContent: 'flex-end',
              color: '#e2e8f0',
            }}
          >
            <Stack direction="row" spacing={2} alignItems="center" flexWrap="wrap">
              <ArtistProfileImage
                artistName={artist.apDisplayName}
                imageUrl={avatarImage}
                width={64}
                height={64}
                eager
                sx={{ borderRadius: '50%', border: '1px solid rgba(148,163,184,0.35)' }}
              />
              <Box sx={{ flex: 1, minWidth: 0 }}>
                <Typography component="h1" variant="h4" fontWeight={900} id="artist-hero" sx={{ lineHeight: 1.1 }}>
                  {artist.apDisplayName}
                </Typography>
                <Stack direction="row" spacing={1} flexWrap="wrap" sx={{ mt: 1 }}>
                  {[artist.apCity, artist.apCountry].some((value) => Boolean(value)) && (
                    <Chip
                      size="small"
                      label={[artist.apCity, artist.apCountry].filter(Boolean).join(', ')}
                      sx={{ bgcolor: 'rgba(148,163,184,0.16)', color: '#e2e8f0' }}
                    />
                  )}
                  <Chip size="small" label={`${artist.apFollowerCount ?? 0} fans`} sx={{ bgcolor: 'rgba(148,163,184,0.16)', color: '#e2e8f0' }} />
                  {artist.apGenres && (
                    <Chip
                      size="small"
                      label={artist.apGenres}
                      sx={{ bgcolor: 'rgba(148,163,184,0.16)', color: '#e2e8f0' }}
                    />
                  )}
                </Stack>
              </Box>
              <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ xs: 'stretch', sm: 'center' }}>
                {!hasToken ? (
                  <Button
                    variant="contained"
                    color="secondary"
                    component={RouterLink}
                    to={buildArtistFollowAuthPath(profileLink, artistId, { search: location.search, hash: location.hash })}
                    startIcon={<FavoriteBorderIcon />}
                    sx={{ textTransform: 'none' }}
                  >
                    {t('artistFollow.authCta')}
                  </Button>
                ) : (
                  <Button
                    variant={isFollowing ? 'outlined' : 'contained'}
                    color="secondary"
                    tabIndex={0}
                    onClick={(event) => {
                      event.currentTarget.focus();
                      toggleFollow();
                    }}
                    startIcon={isFollowing ? <FavoriteIcon /> : <FavoriteBorderIcon />}
                    disabled={followMutation.isPending || !followsQuery.isSuccess || followsQuery.isFetching}
                    aria-label={isFollowing ? `Dejar de seguir a ${artist.apDisplayName}` : resumeFollow ? t('artistFollow.resumeAction') : `Seguir a ${artist.apDisplayName}`}
                    sx={{ textTransform: 'none' }}
                  >
                    {isFollowing ? 'Dejar de seguir' : resumeFollow ? t('artistFollow.resumeAction') : 'Seguir'}
                  </Button>
                )}
                {profileLink && <ArtistProfileShare key={artist.apArtistId} artistId={artist.apArtistId} slug={artist.apSlug} name={artist.apDisplayName} locale={i18n?.language} />}
                {isSelf && (
                  <Button variant="outlined" component={RouterLink} to="/mi-artista" startIcon={<LaunchIcon />} sx={{ textTransform: 'none' }}>
                    Editar perfil
                  </Button>
                )}
                {hasToken && campaignAccess.isSuccess && Array.isArray(campaignAccess.data) && (
                  <Button component={RouterLink} to={`/mi-artista/campanas?artistId=${artist.apArtistId}`} variant="outlined">
                    Crear campaña
                  </Button>
                )}
                {clubQuery.isSuccess && (
                  <Button
                    variant="outlined"
                    color="primary"
                    component={RouterLink}
                    to={`/fans/clubs/${artist.apArtistId}`}
                    startIcon={<GroupsIcon />}
                    sx={{ textTransform: 'none' }}
                  >
                    Club de Fans
                  </Button>
                )}
              </Stack>
            </Stack>
            <ArtistSongs key={artist.apArtistId} artistId={artist.apArtistId} name={artist.apDisplayName} />
          </Stack>
        </Box>
        </section>

        <CardContent sx={{ p: { xs: 2.5, md: 4 } }}>
          <Stack spacing={2.5}>
            {!hasToken && (
              <Typography variant="body2" color="text.secondary">
                {t('artistFollow.benefit', { artist: artist.apDisplayName })}
              </Typography>
            )}
            {resumeFollow && !isFollowing && (
              <Alert severity="info">{t('artistFollow.resumeMessage', { artist: artist.apDisplayName })}</Alert>
            )}
            {hasToken && followsQuery.isError && (
              <Alert severity="warning" action={(
                <Button onClick={() => {
                  const command = followMutation.variables;
                  if (followMutation.isError && command?.ownsProfile()) {
                    if (pendingRef.current) return;
                    pendingRef.current = true;
                    void recoverFollow(command).finally(() => { pendingRef.current = false; });
                  } else void followsQuery.refetch();
                }} color="inherit" size="small" disabled={followMutation.isPending || followsQuery.isFetching}>
                  {t('artistFollow.retry')}
                </Button>
              )}>
                {t('artistFollow.stateError')}
              </Alert>
            )}
            {followMutation.isError && followMutation.variables !== recoveredCommand && followMutation.variables?.isCurrent() && (
              <Alert severity="error">{t('artistFollow.changeError')}</Alert>
            )}
            {canClaim && (
              <Alert
                severity="info"
                action={
                  <Button
                    component={RouterLink}
                    to={`/artista/crear?${new URLSearchParams({ claimArtistId: String(artist.apArtistId) }).toString()}`}
                    color="inherit"
                    size="small"
                  >
                    Reclamar este perfil
                  </Button>
                }
              >
                Este perfil aún no está reclamado. Si eres el artista, crea tu cuenta y reclámalo.
              </Alert>
            )}

            <ArtistVideoLibrary artistId={artist.apArtistId} featuredUrl={artist.apFeaturedVideoUrl} featuredPoster={artist.apHeroImageUrl} artistName={artist.apDisplayName} requestedVideo={new URLSearchParams(location.search).get('video')} />
            <Stack direction={{ xs: 'column', md: 'row' }} spacing={2.5} alignItems="flex-start">
              <Box sx={{ flex: 1, minWidth: 0 }}>
                <Typography component="h2" variant="h6" fontWeight={800}>
                  Bio
                </Typography>
                <MarkdownText variant="body2" color="text.secondary" sx={{ mt: 1 }}>
                  {artist.apBio ?? 'Este artista aún no ha agregado una bio.'}
                </MarkdownText>
              </Box>
              <Box sx={{ width: { xs: '100%', md: 340 } }}>
                <Typography component="h2" variant="h6" fontWeight={800}>
                  Links
                </Typography>
                <Stack spacing={1} sx={{ mt: 1 }}>
                  {spotifyUrl && (
                    <Link href={spotifyUrl} target="_blank" rel="noopener noreferrer" underline="hover" aria-label="Spotify (abre en nueva pestaña)">
                      Spotify <LaunchIcon fontSize="inherit" />
                    </Link>
                  )}
                  {youtubeUrl && (
                    <Link href={youtubeUrl} target="_blank" rel="noopener noreferrer" underline="hover" aria-label="YouTube (abre en nueva pestaña)">
                      YouTube <LaunchIcon fontSize="inherit" />
                    </Link>
                  )}
                  {artist.apWebsiteUrl && (
                    <Link href={artist.apWebsiteUrl} target="_blank" rel="noopener noreferrer" underline="hover" aria-label="Sitio web (abre en nueva pestaña)">
                      Sitio web <LaunchIcon fontSize="inherit" />
                    </Link>
                  )}
                  {artist.apInstagramUrl && (
                    <Link href={artist.apInstagramUrl} target="_blank" rel="noopener noreferrer" underline="hover" aria-label="Instagram (abre en nueva pestaña)">
                      Instagram <LaunchIcon fontSize="inherit" />
                    </Link>
                  )}
                  {officialLinks.map(([label, url]) => (
                    <Link key={`${label}:${url}`} href={url} target="_blank" rel="noopener noreferrer" underline="hover" aria-label={`${label === 'bandcamp' ? 'Bandcamp' : label} (abre en nueva pestaña)`}>
                      {label === 'bandcamp' ? 'Bandcamp' : label} <LaunchIcon fontSize="inherit" />
                    </Link>
                  ))}
                  {!spotifyUrl && !youtubeUrl && !artist.apWebsiteUrl && !artist.apInstagramUrl && officialLinks.length === 0 && (
                    <Typography variant="body2" color="text.secondary">
                      Sin links todavía.
                    </Typography>
                  )}
                </Stack>
              </Box>
            </Stack>

            {highlights.length + achievements.length > 0 && (
              <>
                <Divider />
                <Box sx={{ display: 'grid', gridTemplateColumns: { xs: '1fr', md: '1fr 1fr' }, gap: 2.5 }}>
                  {highlights.length > 0 && (
                    <Box>
                      <Typography component="h2" variant="h6" fontWeight={800}>Highlights</Typography>
                      <Stack component="ul" spacing={0.75} sx={{ pl: 2.5, mt: 1, mb: 0 }}>
                        {highlights.map((highlight, index) => (
                          <Typography component="li" variant="body2" color="text.secondary" key={`${highlight}:${index}`}>
                            {highlight}
                          </Typography>
                        ))}
                      </Stack>
                    </Box>
                  )}
                  {achievements.length > 0 && (
                    <Box>
                      <Typography component="h2" variant="h6" fontWeight={800}>Logros</Typography>
                      <Stack component="ul" spacing={0.75} sx={{ pl: 2.5, mt: 1, mb: 0 }}>
                        {achievements.map((achievement, index) => (
                          <Typography component="li" variant="body2" color="text.secondary" key={`${achievement}:${index}`}>
                            {achievement}
                          </Typography>
                        ))}
                      </Stack>
                    </Box>
                  )}
                </Box>
              </>
            )}

            {discography.length > 0 && (
              <>
                <Divider />
                <Box>
                  <Typography component="h2" variant="h6" fontWeight={800}>Discografía destacada</Typography>
                  <Stack component="ul" spacing={0.75} sx={{ pl: 2.5, mt: 1, mb: 0 }}>
                    {discography.map((release, index) => (
                      <Typography component="li" variant="body2" color="text.secondary" key={`${release.title}:${index}`}>
                        <Box component="span" sx={{ color: 'text.primary', fontWeight: 600 }}>{release.title}</Box>
                        {release.detail ? ` · ${release.detail}` : ''}
                      </Typography>
                    ))}
                  </Stack>
                </Box>
              </>
            )}

            <ArtistPhotoGallery artistId={artist.apArtistId} artistName={artist.apDisplayName} />
            <ArtistTipCard artistId={artist.apArtistId} artistName={artist.apDisplayName} />

            <Divider />
            <ArtistSocialPosts artistId={artist.apArtistId} />
            <ArtistMerchStores artistPartyId={artist.apArtistId} />

            {artist.apFollowerCount > 0 && (
              <>
                <Divider />
                <Box>
                  <Typography component="h2" variant="h6" fontWeight={800} gutterBottom>
                    Fans ({artist.apFollowerCount})
                  </Typography>
                  <ArtistFansList artistId={artist.apArtistId} />
                </Box>
              </>
            )}

            {artist.apSpotifyArtistId && (
              <>
                <Divider />
                <Box>
                  <Typography component="h2" variant="h6" fontWeight={800} gutterBottom>
                    Escucha en Spotify
                  </Typography>
                  <MediaFrame
                    src={`https://open.spotify.com/embed/artist/${artist.apSpotifyArtistId}?utm_source=generator`}
                    width="100%"
                    height="352"
                    frameBorder="0"
                    allowFullScreen
                    allow="autoplay; clipboard-write; encrypted-media; fullscreen; picture-in-picture"
                    loading="lazy"
                    title={`Escuchar a ${artist.apDisplayName} en Spotify`}
                    sx={{ borderRadius: 3, display: 'block' }}
                  />
                </Box>
              </>
            )}

            <Divider />

            <Box component="section" aria-labelledby="artist-releases">
              <Stack direction="row" justifyContent="space-between" alignItems="center" flexWrap="wrap" gap={1}>
                <Typography component="h2" variant="h6" id="artist-releases" fontWeight={800}>
                  Releases
                </Typography>
                {profileLink && (
                  <Button
                    size="small"
                    variant="text"
                    component={RouterLink}
                    to={profileLink}
                    startIcon={<LaunchIcon />}
                    sx={{ textTransform: 'none' }}
                  >
                    Link público
                  </Button>
                )}
              </Stack>

              {releaseSelection.notice}
              {catalogIncomplete && <Alert severity="warning" action={<Button aria-label="Reintentar catálogo del artista" onClick={() => { void catalogQuery.refetch(); }}>Reintentar</Button>}>
                No pudimos cargar todo el catálogo del artista. Los lanzamientos disponibles se muestran abajo.
              </Alert>}
              {catalogQuery.isLoading && (
                <Box display="flex" alignItems="center" gap={1.5} py={2}>
                  <CircularProgress size={18} aria-label="Cargando lanzamientos del artista" />
                  <Typography variant="body2" color="text.secondary">
                    Cargando releases...
                  </Typography>
                </Box>
              )}

              {!catalogQuery.isLoading && !catalogIncomplete && releases.length === 0 && canonicalReleases.length === 0 && (
                <Typography variant="body2" color="text.secondary" sx={{ mt: 1 }}>
                  No hay releases publicados todavía.
                </Typography>
              )}

              {canonicalReleases.length > 0 && <Grid container spacing={2} sx={{ mt: 0.5, mb: releases.length > 0 ? 2 : 0 }}>
                {canonicalReleases.map((release) => <Grid key={release.id} item xs={12} sm={6} md={4}><PublishedReleaseCard release={release} /></Grid>)}
              </Grid>}

              {releases.length > 0 && (
                <LazyPaginatedList
                  items={releases}
                  loading={catalogQuery.isFetching}
                  pagination={{ itemLabel: 'releases', initialRowsPerPage: 6, selectedIndex: releaseSelection.index, resetKey: releaseSelection.requested }}
                  renderItems={(visibleReleases) => (
                    <Grid container spacing={2} sx={{ mt: 0.5 }}>
                      {visibleReleases.map((release) => (
                        <Grid key={release.arReleaseId} item xs={12} sm={6} md={4} component={PublicationAnchor} selected={releaseSelection.requested === String(release.arReleaseId)}>
                          <ReleaseCard release={release} />
                          <InteractionPanel kind="artist_release" entityKey={String(release.arReleaseId)} />
                        </Grid>
                      ))}
                    </Grid>
                  )}
                />
              )}
            </Box>
          </Stack>
        </CardContent>
      </Card>
    </Box>
  );
}
