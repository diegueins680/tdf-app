import { getAuthSessionEpoch } from '../auth/authEvents';
import ArtistProfileLink from '../components/ArtistProfileLink';
import { invalidateArtistCatalog } from '../features/releases/catalogQueries';
import { buildArtistPublicPath } from '../utils/artistIdentity';
import { invalidateArtistAudience, setArtistFollowing } from '../features/fans/artistAudience';
import MarkdownText from '../components/MarkdownText';
import CommunityDiscovery from '../features/discovery/CommunityDiscovery';
import { GenreSuggestionDialog, PendingGenreSuggestions } from '../components/taxonomyFilters/GenreSuggestionDialog';
import RecordThumbnail from '../features/records/RecordThumbnail';
import { primaryRecordsResource } from '../features/records/resolveRecordThumbnail';
import { buildArtistFollowAuthPath, safeArtistId } from '../utils/artistFollowIntent';
import { reconcileFollowState, type FollowReadScope } from '../features/fans/reconcileFollowState';
import { logger } from '../utils/logger';
import { useEffect, useMemo, useRef, useState, type ChangeEvent } from 'react';
import {
  Alert,
  AlertTitle,
  Autocomplete,
  Box,
  Button,
  Card,
  CardContent,
  Chip,
  CircularProgress,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  Grid,
  Link,
  Skeleton,
  Snackbar,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import GroupsIcon from '@mui/icons-material/Groups';
import PlayArrowIcon from '@mui/icons-material/PlayArrow';
import YouTubeIcon from '@mui/icons-material/YouTube';
import EditIcon from '@mui/icons-material/Edit';
import VisibilityIcon from '@mui/icons-material/Visibility';
import EventAvailableIcon from '@mui/icons-material/EventAvailable';
import StorefrontIcon from '@mui/icons-material/Storefront';
import RadioIcon from '@mui/icons-material/Radio';
import WorkspacePremiumIcon from '@mui/icons-material/WorkspacePremium';
import LaunchIcon from '@mui/icons-material/Launch';
import ContentCopyIcon from '@mui/icons-material/ContentCopy';
import ArtistProfilePhotosEditor from '../components/ArtistProfilePhotosEditor';
import GoogleDriveUploadWidget from '../components/GoogleDriveUploadWidget';
import ArtistCoverPreview from '../components/ArtistCoverPreview';
import { artistImageUrlError } from '../utils/artistImage';
import LazyPaginatedList from '../components/LazyPaginatedList';
import type { ArtistProfileUpsert } from '../api/types';
import type { DriveFileInfo } from '../services/googleDrive';
import { Fans } from '../api/fans';
import { Admin } from '../api/admin';
import CommunityReferralPanel from '../components/CommunityReferralPanel';
import { getActiveSession, useSession } from '../session/SessionContext';
import { Link as RouterLink, useLocation, useNavigate } from 'react-router-dom';
import { useCmsContent } from '../hooks/useCmsContent';
import { useDocumentTitle } from '../hooks/useDocumentTitle';
import StreamingPlayer from '../components/StreamingPlayer';
import { parseReleaseTimestamp } from '../utils/releaseDate';
import { slugify } from '../utils/slug';
import { buildLoginRedirectPath } from '../utils/loginRouting';
import { canAccessPath } from '../utils/accessControl';
import { uploadToDrive as uploadToDriveApi } from '../api/drive';
import { getArtistHeroImage, hasArtistPicture, isUnnamedArtistProfile, picturedArtistsFirst } from '../utils/artistFallbacks';
import ArtistProfileImage from '../components/ArtistProfileImage';
import { Records, type RecordsResourceDTO } from '../api/records';
import {
  buildReleaseStreamUpdatePayload,
  dispatchReleaseToRadio,
  resolveReleasePlaybackAction,
  type ExternalReleasePlayback,
  type ReleaseFeedItem,
} from '../features/releases/ReleasePlayerActions';
import { useReleaseFeed, type ReleaseFeedArtist } from '../features/releases/useReleaseFeed';
import { ReleaseFeed } from '../features/releases/ReleaseFeed';
import { FanProfileEditor } from '../features/fans/FanProfileEditor';
import { FollowedArtists } from '../features/fans/FollowedArtists';
import { RecommendedArtists } from '../features/fans/RecommendedArtists';
import { ProfileSectionCard } from '../features/fans/ProfileSectionCard';
import { useFanProfile } from '../features/fans/useFanProfile';
import { useOwnedProfileDraft } from '../features/fans/useOwnedProfileDraft';
import { FanClubPreview } from '../features/fanclubs/FanClubPreview';
import { Catalogs, type CatalogItem } from '../api/catalogs';
import { getAnalyticsClient } from '../analytics/posthog';
import { captureFirstValueOnce } from '../analytics/onboardingProgress';
import { firstNonEmptyString } from '../utils/stringValues';
import { PublishedReleaseCard } from '../features/releases/PublishedReleaseCard';
import { useTranslation } from 'react-i18next';
import { friendlyErrorMessage } from '../api/errorMessage';
import { RADIO_TAKEOVER_EVENT } from '../player/types';
import { useFanHubOnboarding } from '../features/fans/useFanHubOnboarding';
import FirstFollowStarter, { pickStarterArtists } from '../features/fans/FirstFollowStarter';
import MyEventsPanel from '../components/events/MyEventsPanel';

const FAN_AVATAR_MAX_BYTES = 10 * 1024 * 1024; // 10 MB; keep in sync with UX copy below
const EMPTY_ARTIST_DRAFT: ArtistProfileUpsert = {
  apuArtistId: 0, apuDisplayName: '', apuSlug: '', apuBio: '', apuCity: '',
  apuHeroImageUrl: '', apuSpotifyArtistId: '', apuSpotifyUrl: '',
  apuYoutubeChannelId: '', apuYoutubeUrl: '', apuWebsiteUrl: '',
  apuFeaturedVideoUrl: '', apuGenreIds: [], apuHighlights: '',
};

function parseRecoverableArtistDraft(value: unknown, ownerId: number | null): ArtistProfileUpsert | undefined {
  if (!value || typeof value !== 'object' || ownerId === null) return undefined;
  const fields = value as Record<string, unknown>;
  if (fields['apuArtistId'] !== ownerId || Object.keys(fields).some((key) => !(key in EMPTY_ARTIST_DRAFT))) return undefined;
  if (!Array.isArray(fields['apuGenreIds']) || fields['apuGenreIds'].some((id: unknown) => typeof id !== 'string')) return undefined;
  for (const [key, initial] of Object.entries(EMPTY_ARTIST_DRAFT)) {
    if (typeof initial === 'string' && fields[key] != null && typeof fields[key] !== 'string') return undefined;
  }
  return fields as unknown as ArtistProfileUpsert;
}
const ARTIST_CATALOG_INITIAL_ROWS_PER_PAGE: number = 3 * 4;
function StatPill({ label, value }: { label: string; value: number }) {
  return (
    <Box
      sx={{
        px: 2,
        py: 1,
        borderRadius: 2,
        bgcolor: 'rgba(148,163,184,0.14)',
        border: '1px solid rgba(148,163,184,0.3)',
        minWidth: 140,
      }}
    >
      <Typography variant="caption" color="text.secondary">
        {label}
      </Typography>
      <Typography variant="h6" component="p" fontWeight={800}>
        {value}
      </Typography>
    </Box>
  );
}

interface CatalogRecoveryCard {
  eyebrow: string;
  title: string;
  description: string;
  resource: RecordsResourceDTO | undefined;
  fallbackResources: RecordsResourceDTO[];
  to: string;
  action: string;
}

export default function FanHubPage({ focusArtist }: { focusArtist?: boolean }) {
  const { session, loading: sessionLoading } = useSession();
  const { t, i18n } = useTranslation();
  const navigate = useNavigate();
  const location = useLocation();
  const qc = useQueryClient();
  const viewerId = session?.partyId ?? null;
  const followActionPending = useRef(false);
  const [recoveredFollowRequest, setRecoveredFollowRequest] = useState<FollowReadScope | null>(null);
  const activePartyRef = useRef(viewerId);
  activePartyRef.current = viewerId;
  const avatarInputRef = useRef<HTMLInputElement | null>(null);
  const recordsFeedQuery = useQuery({
    queryKey: ['records', 'feed', 'es'],
    queryFn: () => Records.getFeed('es'),
    staleTime: 5 * 60 * 1000,
  });

  const [genreSuggestionOpen, setGenreSuggestionOpen] = useState(false);
  const genresCatalogQuery = useQuery({
    queryKey: ['catalog', 'public', 'genres', 'es'],
    queryFn: () => Catalogs.listPublicItems('genres', { locale: 'es', page: 1, pageSize: 500 }),
    staleTime: 5 * 60 * 1000,
    retry: (failureCount, error) => {
      // Retry on network errors or 5xx, but not on 4xx (auth issues)
      if (error && typeof error === 'object' && 'status' in error) {
        const status = (error as { status: number }).status;
        if (status >= 400 && status < 500) return false;
      }
      return failureCount < 2;
    },
    retryDelay: 1000,
  });
  const fanHubRecoveryCards = useMemo<CatalogRecoveryCard[]>(() => {
    const feed = recordsFeedQuery.data;
    if (!feed) return [];
    const collectionFor = (kind: string) => feed.collections.find((collection) => collection.kind === kind);
    const contributorNames = (contributors: { name: string }[]) =>
      contributors.map((contributor) => contributor.name).join(', ');
    const release = feed.releases[0];
    const recording = feed.recordings[0];
    const sessionItem = feed.sessions[0];
    return [
      release && (() => {
        const collection = collectionFor('release');
        return {
          eyebrow: firstNonEmptyString(contributorNames(release.contributors), collection?.name, release.code),
          title: release.title,
          description: firstNonEmptyString(collection?.description, collection?.name, release.title),
          resource: primaryRecordsResource(release.resources),
          fallbackResources: release.resources,
          to: firstNonEmptyString(collection?.publicRoute, '/records'),
          action: firstNonEmptyString(collection?.name, 'Ver lanzamientos'),
        };
      })(),
      recording && (() => {
        const collection = collectionFor('recording');
        return {
          eyebrow: firstNonEmptyString(contributorNames(recording.contributors), collection?.name, recording.code),
          title: recording.title,
          description: firstNonEmptyString(
            recording.description,
            collection?.description,
            collection?.name,
            recording.title,
          ),
          resource: primaryRecordsResource(recording.resources),
          fallbackResources: recording.resources,
          to: firstNonEmptyString(collection?.publicRoute, '/records'),
          action: firstNonEmptyString(collection?.name, 'Ver grabaciones'),
        };
      })(),
      sessionItem && (() => {
        const collection = collectionFor('session');
        return {
          eyebrow: firstNonEmptyString(contributorNames(sessionItem.contributors), collection?.name, sessionItem.code),
          title: sessionItem.title,
          description: firstNonEmptyString(
            sessionItem.description,
            collection?.description,
            collection?.name,
            sessionItem.title,
          ),
          resource: primaryRecordsResource(sessionItem.resources),
          fallbackResources: sessionItem.resources,
          to: firstNonEmptyString(collection?.publicRoute, '/records'),
          action: firstNonEmptyString(collection?.name, 'Ver sesiones'),
        };
      })(),
    ].filter((card): card is CatalogRecoveryCard => Boolean(card));
  }, [recordsFeedQuery.data]);
  const isFan = useMemo(() => {
    const roles = session?.roles ?? [];
    return roles.some((role) => {
      const r = role.toLowerCase();
      return r === 'fan' || r === 'customer';
    });
  }, [session?.roles]);
  const canEditArtist = useMemo(
    () => Boolean(
      session?.partyId &&
        (session.roles?.some((r) => {
          const role = r.toLowerCase();
          return role === 'artist' || role === 'artista' || role === 'admin';
        }) ?? false),
    ),
    [session?.partyId, session?.roles],
  );
  interface FanCmsPayload {
    heroTitle?: string;
    heroSubtitle?: string;
  }
  const cmsQuery = useCmsContent('fan-hub', 'es');
  const cmsPayload = useMemo<FanCmsPayload>(() => {
    const payload = cmsQuery.data?.ccdPayload as FanCmsPayload | undefined;
    return payload ?? {};
  }, [cmsQuery.data]);
  const artistSectionRef = useRef<HTMLDivElement | null>(null);
  const artistSlugTouchedRef = useRef(false);
  const hasAuthToken = Boolean(session);
  const isAuthenticated = Boolean(session);
  const canManageReleases = useMemo(
    () => canAccessPath('/label/releases', session?.roles, session?.modules),
    [session?.modules, session?.roles],
  );
  const isHomeManagerView = location.pathname === '/inicio' && isAuthenticated && canManageReleases;
  const onboarding = useFanHubOnboarding(session, sessionLoading, isHomeManagerView);
  useDocumentTitle(focusArtist ? 'Mi perfil de artista' : isHomeManagerView ? 'Inicio' : 'Comunidad');
  const radioTargetPath = `${location.pathname}#radio`;
  const loginPath = useMemo(
    () => buildLoginRedirectPath(`${location.pathname}${location.search}${location.hash}`),
    [location.hash, location.pathname, location.search],
  );
  const GENRE_FILTER_KEY = 'fan-hub:genre-filter';
  const [genreFilter, setGenreFilter] = useState<string>(() => {
    if (typeof window === 'undefined') return '';
    try {
      return window.localStorage.getItem(GENRE_FILTER_KEY) ?? '';
    } catch {
      return '';
    }
  });
  const [genreSearch, setGenreSearch] = useState('');
  const [showAllGenres, setShowAllGenres] = useState(false);

  const artistsQuery = useQuery({
    queryKey: ['fan-artists'],
    queryFn: Fans.listArtists,
  });
  // Profiles nobody has named yet are left out of the catalog; their owner still sees their own.
  const artists = useMemo(
    () => (artistsQuery.data ?? []).filter((artist) => !isUnnamedArtistProfile(artist) || artist.apArtistId === viewerId),
    [artistsQuery.data, viewerId],
  );
  const genreOptions = useMemo<CatalogItem[]>(
    () => (genresCatalogQuery.data?.items ?? [])
      .filter((genre) => genre.active && genre.workflowState === 'published')
      .sort((a, b) => a.sortOrder - b.sortOrder || a.name.localeCompare(b.name)),
    [genresCatalogQuery.data?.items],
  );
  const filteredGenreOptions = useMemo(() => {
    if (!genreSearch.trim()) return genreOptions;
    const term = genreSearch.trim().toLowerCase();
    return genreOptions.filter((genre) => genre.name.toLowerCase().includes(term));
  }, [genreOptions, genreSearch]);
  const visibleGenreOptions = useMemo(() => {
    if (showAllGenres) return filteredGenreOptions;
    return filteredGenreOptions.slice(0, 14);
  }, [filteredGenreOptions, showAllGenres]);
  const filteredArtists = useMemo(() => {
    const matching = genreFilter ? artists.filter((artist) => artist.apGenreIds.includes(genreFilter)) : artists;
    return picturedArtistsFirst(matching);
  }, [artists, genreFilter]);
  const selectedGenreFilterName = genreOptions.find((genre) => genre.id === genreFilter)?.name;

  useEffect(() => {
    if (!genreFilter || !genresCatalogQuery.isSuccess) return;
    if (!genreOptions.some((genre) => genre.id === genreFilter)) setGenreFilter('');
  }, [genreFilter, genreOptions, genresCatalogQuery.isSuccess]);

  useEffect(() => {
    if (typeof window === 'undefined') return;
    try {
      window.localStorage.setItem(GENRE_FILTER_KEY, genreFilter);
    } catch {
      // ignore
    }
  }, [GENRE_FILTER_KEY, genreFilter]);

  const {
    profileDraft,
    profileQuery,
    profileReady,
    saveProfile: handleSaveProfile,
    setProfileDraft,
    updateProfileMutation,
  } = useFanProfile({
    enabled: Boolean(viewerId && isFan && hasAuthToken && !sessionLoading && !isHomeManagerView),
    viewerId,
  });

  const followsQuery = useQuery({
    queryKey: ['fan-follows', viewerId],
    queryFn: Fans.listFollows,
    enabled: Boolean(viewerId && isFan && hasAuthToken && !sessionLoading && !isHomeManagerView),
  });

  const myClubsQuery = useQuery({
    queryKey: ['fan-my-clubs', viewerId],
    queryFn: Fans.listMyClubs,
    enabled: Boolean(viewerId && isFan && hasAuthToken && !isHomeManagerView),
  });

  const clubArtistIds = useMemo(
    () => new Set((myClubsQuery.data ?? []).map((club) => club.fcArtistId)),
    [myClubsQuery.data],
  );

  const artistProfileQuery = useQuery({
    queryKey: ['artist-profile', viewerId],
    queryFn: Fans.getMyArtistProfile,
    enabled: Boolean(viewerId && canEditArtist && hasAuthToken),
  });

  const artistBaseline = useMemo(() => {
    const dto = artistProfileQuery.data;
    if (sessionLoading || !canEditArtist || !artistProfileQuery.isSuccess || dto?.apArtistId !== viewerId) return undefined;
    return {
      apuArtistId: dto.apArtistId,
      apuDisplayName: dto.apDisplayName ?? '',
      apuSlug: dto.apSlug ?? '',
      apuBio: dto.apBio ?? '',
      apuCity: dto.apCity ?? '',
      apuHeroImageUrl: dto.apHeroImageUrl ?? '',
      apuSpotifyArtistId: dto.apSpotifyArtistId ?? '',
      apuSpotifyUrl: dto.apSpotifyUrl ?? '',
      apuYoutubeChannelId: dto.apYoutubeChannelId ?? '',
      apuYoutubeUrl: dto.apYoutubeUrl ?? '',
      apuWebsiteUrl: dto.apWebsiteUrl ?? '',
      apuFeaturedVideoUrl: dto.apFeaturedVideoUrl ?? '',
      apuGenreIds: dto.apGenreIds ?? [],
      apuHighlights: dto.apHighlights ?? '',
    };
  }, [artistProfileQuery.data, artistProfileQuery.isSuccess, canEditArtist, sessionLoading, viewerId]);
  const {
    draft: artistDraft, setDraft: setArtistDraft, ready: artistProfileReady,
    acknowledgeSave: acknowledgeArtistSave, isCurrentOwner: isCurrentArtistOwner,
    restored: artistDraftRestored, persistenceAvailable: artistDraftRecoveryAvailable,
  } = useOwnedProfileDraft<ArtistProfileUpsert>({
    ownerId: !sessionLoading && canEditArtist ? viewerId : null,
    baseline: artistBaseline, empty: EMPTY_ARTIST_DRAFT,
    persistence: { scope: 'artist-profile', parse: (value) => parseRecoverableArtistDraft(value, viewerId) },
  });
  const [heroImageFileName, setHeroImageFileName] = useState<string>('');
  const [expandedFeatured, setExpandedFeatured] = useState<Set<number>>(() => new Set());
  const [fanRoleToast, setFanRoleToast] = useState<string | null>(null);
  const [artistToast, setArtistToast] = useState<string | null>(null);
  const [releaseLinkDraft, setReleaseLinkDraft] = useState<string>('');
  const [releaseUploadToast, setReleaseUploadToast] = useState<string | null>(null);
  const [loginPromptOpen, setLoginPromptOpen] = useState(false);
  const [pendingFollowArtistId, setPendingFollowArtistId] = useState<number | null>(null);
  useEffect(() => {
    artistSlugTouchedRef.current = false;
    setHeroImageFileName('');
    setArtistToast(null);
  }, [viewerId]);
  useEffect(() => {
    if (!artistBaseline) return;
    artistSlugTouchedRef.current = Boolean((artistBaseline.apuSlug ?? '').trim());
  }, [artistBaseline]);

  const updateArtistProfileMutation = useMutation({
    mutationFn: (request: {
      payload: ArtistProfileUpsert;
      submittedDraft: ArtistProfileUpsert;
      isCurrentOwner: () => boolean;
      acknowledgeSave: (draft: ArtistProfileUpsert) => void;
      persistedCover: string | null;
    }) => {
      if (!request.isCurrentOwner()) throw new Error('Vuelve a cargar tu perfil antes de guardar.');
      return Fans.updateMyArtistProfile(request.payload, { persistedCover: request.persistedCover, sessionEpoch: getAuthSessionEpoch });
    },
    onSuccess: (profile, request) => {
      // A successful write is not permission to share a draft slug or another Party's identity.
      if (profile?.apArtistId !== request.payload.apuArtistId) {
        void qc.invalidateQueries({ queryKey: ['artist-profile', request.payload.apuArtistId] });
        if (!request.isCurrentOwner()) return;
        setArtistToast('No pudimos confirmar el perfil guardado. Actualiza la página antes de compartirlo.');
        return;
      }
      void qc.invalidateQueries({ queryKey: ['artist-profile', profile.apArtistId] });
      void qc.invalidateQueries({ queryKey: ['directory', 'search'] });
      void qc.invalidateQueries({ queryKey: ['fan-artists'] });
      void qc.invalidateQueries({ queryKey: ['public-artist'] });
      // The public write still invalidates public projections after an account
      // switch; only its current owner can hydrate a draft or see a save receipt.
      if (!request.isCurrentOwner()) return;
      qc.setQueryData(['artist-profile', profile.apArtistId], profile);
      request.acknowledgeSave(request.submittedDraft);
      setArtistToast('Perfil de artista actualizado.');
    },
    onError: (error, request) => {
      if (!request.isCurrentOwner()) return;
      setArtistToast(friendlyErrorMessage(error, 'No pudimos guardar tu perfil de artista.'));
    },
  });
  const enableFanRoleMutation = useMutation({
    mutationFn: async () => {
      if (!session?.partyId) throw new Error('No encontramos tu cuenta para activar el rol Fan.');
      await Fans.requestMyFanRole({
        reason: 'Solicitud del titular para acceder a la experiencia Fan.',
        sourcePlatform: 'web',
        correlationId: `web-fan-request-${session.partyId}-${Date.now()}`,
      });
    },
    onSuccess: () => {
      setFanRoleToast('Solicitud enviada a revisión. El acceso se activará únicamente después de la aprobación.');
    },
  });

  const reconcileFailedFollow = async (request: FollowReadScope, wantedFollowing: boolean) => {
    const following = await reconcileFollowState(qc, request);
    if (following === null) return;
    void qc.invalidateQueries({ queryKey: ['fan-artists'] });
    if (following === wantedFollowing && request.ownsSession()) setRecoveredFollowRequest(request);
    if (wantedFollowing && following && request.ownsSession()) {
      void captureFirstValueOnce(getAnalyticsClient(), request.viewerId, 'artist_followed', undefined, request.ownsSession)
        .catch(() => undefined);
    }
  };

  const followMutation = useMutation({
    mutationFn: (request: FollowReadScope) => {
      if (!request.ownsSession()) throw new Error('Follow context changed');
      return setArtistFollowing(request, true);
    },
    onSuccess: (_result, request) => {
      void invalidateArtistAudience(qc, request.viewerId, request.artistId);
      if (request.ownsSession()) {
        void captureFirstValueOnce(getAnalyticsClient(), request.viewerId, 'artist_followed', undefined, request.ownsSession)
          .catch(() => undefined);
      }
    },
    onError: (_error, request) => reconcileFailedFollow(request, true),
    onSettled: () => { followActionPending.current = false; },
  });

  const unfollowMutation = useMutation({
    mutationFn: (request: FollowReadScope) => {
      if (!request.ownsSession()) throw new Error('Follow context changed');
      return setArtistFollowing(request, false);
    },
    onSuccess: (_result, request) => {
      void invalidateArtistAudience(qc, request.viewerId, request.artistId);
    },
    onError: (_error, request) => reconcileFailedFollow(request, false),
    onSettled: () => { followActionPending.current = false; },
  });

  const follows = useMemo(() => followsQuery.data ?? [], [followsQuery.data]);
  const hasFollows = follows.length > 0;
  // Chosen once per viewer, for a fan who follows nobody yet. The list then stays
  // put, so the row just tapped does not move or vanish under the fan's finger.
  const [starterArtistIds, setStarterArtistIds] = useState<{ viewerId: number; ids: number[] } | null>(null);
  useEffect(() => {
    if (!viewerId || !isFan || isHomeManagerView || focusArtist) return;
    if (starterArtistIds?.viewerId === viewerId) return;
    if (!followsQuery.isSuccess || followsQuery.isFetching || artists.length === 0) return;
    setStarterArtistIds({
      viewerId,
      ids: hasFollows ? [] : pickStarterArtists(artists).map((artist) => artist.apArtistId),
    });
  }, [artists, focusArtist, followsQuery.isFetching, followsQuery.isSuccess, hasFollows, isFan, isHomeManagerView, starterArtistIds, viewerId]);
  const starterArtists = useMemo(() => {
    if (starterArtistIds?.viewerId !== viewerId) return [];
    const byId = new Map(artists.map((artist) => [artist.apArtistId, artist]));
    return (starterArtistIds?.ids ?? []).flatMap((id) => { const artist = byId.get(id); return artist ? [artist] : []; });
  }, [artists, starterArtistIds, viewerId]);
  const followedArtistIds = useMemo(() => new Set(follows.map((follow) => follow.ffArtistId)), [follows]);
  const canSeeReleaseFeed = (isFan || canManageReleases) && hasAuthToken;
  const [releaseAudioMap, setReleaseAudioMap] = useState<Record<number, string>>({});
  const audioFileInputRef = useRef<HTMLInputElement | null>(null);
  const [pendingUploadRelease, setPendingUploadRelease] = useState<ReleaseFeedItem | null>(null);
  const [uploadingReleaseId, setUploadingReleaseId] = useState<number | null>(null);
  const [uploadError, setUploadError] = useState<string | null>(null);
  const [externalPlayback, setExternalPlayback] = useState<(ExternalReleasePlayback & { title: string; artist: string }) | null>(null);
  useEffect(() => { setExternalPlayback(null); }, [viewerId]);
  const [feedLimit, setFeedLimit] = useState(4);
  const [artistEditorOpen, setArtistEditorOpen] = useState(() => focusArtist);
  const targetArtists = useMemo<ReleaseFeedArtist[]>(() => {
    if (isFan && hasFollows) {
      return follows.map((follow) => ({
        id: follow.ffArtistId,
        name: follow.ffArtistName,
        spotifyUrl: follow.ffSpotifyUrl ?? null,
        youtubeUrl: follow.ffYoutubeUrl ?? null,
      }));
    }
    if (canManageReleases) {
      return artists.map((artist) => ({
        id: artist.apArtistId,
        name: artist.apDisplayName,
        spotifyUrl:
          artist.apSpotifyUrl ??
          (artist.apSpotifyArtistId ? `https://open.spotify.com/artist/${artist.apSpotifyArtistId}` : null),
        youtubeUrl:
          artist.apYoutubeUrl ??
          (artist.apYoutubeChannelId ? `https://www.youtube.com/channel/${artist.apYoutubeChannelId}` : null),
      }));
    }
    return [];
  }, [isFan, hasFollows, follows, canManageReleases, artists]);

  const streamingFallbacks = useMemo(() => {
    const map = new Map<number, { spotify?: string | null; youtube?: string | null }>();
    targetArtists.forEach((artist) => {
      map.set(artist.id, {
        spotify: artist.spotifyUrl ?? null,
        youtube: artist.youtubeUrl ?? null,
      });
    });
    return map;
  }, [targetArtists]);

  const { hasReleaseTargets, releaseFeed, releaseFeedQuery, canonicalReleaseFeed = [], partialCatalog = false } = useReleaseFeed({
    enabled: canSeeReleaseFeed,
    targetArtists,
  });
  const latestReleaseByArtist = useMemo(() => {
    const map = new Map<number, ReleaseFeedItem>();
    releaseFeed.forEach((r) => {
      const current = map.get(r.arArtistId);
      const ts = parseReleaseTimestamp(r.arReleaseDate);
      const tsCurrent = parseReleaseTimestamp(current?.arReleaseDate);
      if (!current || (ts !== null && (tsCurrent === null || ts > tsCurrent))) {
        map.set(r.arArtistId, r);
      }
    });
    return map;
  }, [releaseFeed]);
  useEffect(() => {
    setFeedLimit((prev) => Math.min(prev, Math.max(releaseFeed.length, 4)));
  }, [releaseFeed.length]);
  const visibleFeed = releaseFeed.slice(0, feedLimit);

  useEffect(() => {
    if (!isHomeManagerView) {
      setArtistEditorOpen(true);
      return;
    }
    if (focusArtist) {
      setArtistEditorOpen(true);
    }
  }, [focusArtist, isHomeManagerView]);

  const handleFollowToggle = (artistId: number, currentlyFollowing: boolean) => {
    if (!viewerId) {
      setPendingFollowArtistId(artistId);
      setLoginPromptOpen(true);
      return;
    }
    if (followActionPending.current || !isFan || !session || getActiveSession() !== session
      || !safeArtistId(viewerId) || !safeArtistId(artistId)
      || !followsQuery.isSuccess || followsQuery.isFetching) return;
    followActionPending.current = true;
    followMutation.reset();
    unfollowMutation.reset();
    const request = { artistId, viewerId, ownsSession: () => getActiveSession() === session };
    if (currentlyFollowing) {
      unfollowMutation.mutate(request);
    } else {
      followMutation.mutate(request);
    }
  };

  const handleUploadTrigger = (release: ReleaseFeedItem) => {
    setUploadError(null);
    setPendingUploadRelease(release);
    setReleaseLinkDraft(release.arSpotifyUrl ?? release.arYoutubeUrl ?? '');
    setUploadingReleaseId(null);
  };

  const persistReleaseStream = async (release: ReleaseFeedItem, streamUrl: string) => {
    const streamUpdatePayload = buildReleaseStreamUpdatePayload(release, streamUrl);
    await Admin.updateArtistRelease(release.arReleaseId, streamUpdatePayload);
    void invalidateArtistCatalog(qc, release.arArtistId);
    setReleaseUploadToast('Stream actualizado.');
  };

  const handleAudioFileChange = async (event: ChangeEvent<HTMLInputElement>) => {
    const file = event.target.files?.[0];
    if (!file || !pendingUploadRelease) {
      setUploadingReleaseId(null);
      return;
    }
    try {
      setUploadError(null);
      setUploadingReleaseId(pendingUploadRelease.arReleaseId);
      const driveFile = await uploadToDriveApi(file);
      const publicUrl = driveFile.publicUrl ?? driveFile.webContentLink ?? driveFile.webViewLink ?? '';
      if (!publicUrl) {
        throw new Error('No pudimos obtener el enlace público de Drive.');
      }
      setReleaseAudioMap((prev) => ({ ...prev, [pendingUploadRelease.arReleaseId]: publicUrl }));
      await persistReleaseStream(pendingUploadRelease, publicUrl);
      setReleaseUploadToast('Audio subido y listo para reproducir.');
    } catch (err) {
      const msg = friendlyErrorMessage(err, 'No pudimos subir el audio a Drive.');
      setUploadError(msg);
    } finally {
      setUploadingReleaseId(null);
      setPendingUploadRelease(null);
      if (audioFileInputRef.current) {
        audioFileInputRef.current.value = '';
      }
    }
  };

  const handlePlayRelease = (release: ReleaseFeedItem) => {
    setExternalPlayback(null);
    const action = resolveReleasePlaybackAction(release, releaseAudioMap, streamingFallbacks.get(release.arArtistId));
    if (!action) {
      setUploadError('Este lanzamiento todavía no tiene un enlace de audio. Sube el máster o pega un enlace.');
      return;
    }
    setUploadError(null);
    if (action.kind === 'provider') {
      setExternalPlayback({ ...action, title: release.arTitle, artist: release.artistName });
      return;
    }
    dispatchReleaseToRadio(release, action.url);
  };

  const handleSaveReleaseLink = async () => {
    if (!pendingUploadRelease) return;
    const trimmed = releaseLinkDraft.trim();
    if (!trimmed) {
      setUploadError('Pega un enlace de Spotify o YouTube.');
      return;
    }
    setUploadError(null);
    try {
      setUploadingReleaseId(pendingUploadRelease.arReleaseId);
      await persistReleaseStream(pendingUploadRelease, trimmed);
      setPendingUploadRelease(null);
      setReleaseLinkDraft('');
    } catch (err) {
      const msg = friendlyErrorMessage(err, 'No pudimos guardar el enlace.');
      setUploadError(msg);
    } finally {
      setUploadingReleaseId(null);
    }
  };

  const handleDriveReleaseUploadComplete = (release: ReleaseFeedItem, files: DriveFileInfo[]) => {
    const link = files[0]?.publicUrl ?? files[0]?.webContentLink ?? files[0]?.webViewLink;
    if (!link) return;
    setPendingUploadRelease(release);
    setReleaseLinkDraft(link);
    void (async () => {
      try {
        setUploadingReleaseId(release.arReleaseId);
        await persistReleaseStream(release, link);
        setPendingUploadRelease(null);
        setReleaseLinkDraft('');
      } catch (err) {
        const msg = friendlyErrorMessage(err, 'No pudimos guardar el enlace.');
        setUploadError(msg);
      } finally {
        setUploadingReleaseId(null);
      }
    })();
  };

  const handleCancelReleaseUpload = () => {
    setPendingUploadRelease(null);
    setReleaseLinkDraft('');
  };

  const normalizeField = (value?: string | null) => {
    const trimmed = value?.trim();
    return trimmed && trimmed.length > 0 ? trimmed : null;
  };

  const handleAvatarFileChange = (event: ChangeEvent<HTMLInputElement>) => {
    const file = event.target.files?.[0];
    if (!file) return;
    if (file.size > FAN_AVATAR_MAX_BYTES) {
      alert('El archivo supera 10 MB. Usa una imagen más liviana.'); // small UX guard; avoid bigger error plumbing here
      return;
    }
    const reader = new FileReader();
    reader.onload = () => {
      if (typeof reader.result === 'string') {
        setProfileDraft((prev) => ({ ...prev, fpuAvatarUrl: reader.result as string }));
      }
    };
    reader.readAsDataURL(file);
  };


  const handleSaveArtistProfile = () => {
    if (!session?.partyId || !artistProfileReady || !isCurrentArtistOwner() || updateArtistProfileMutation.isPending) return;
    if (!genresCatalogQuery.isSuccess) {
      setArtistToast('Espera a que el catálogo de géneros esté disponible antes de guardar.');
      return;
    }
    if (unavailableArtistGenreIds.length > 0) {
      setArtistToast('Sustituye los géneros inactivos o reemplazados antes de guardar.');
      return;
    }
    const slugClean = slugify(artistDraft.apuSlug ?? '');
    const payload: ArtistProfileUpsert = {
      apuArtistId: session.partyId,
      apuDisplayName: normalizeField(artistDraft.apuDisplayName),
      apuSlug: normalizeField(slugClean),
      apuBio: normalizeField(artistDraft.apuBio),
      apuCity: normalizeField(artistDraft.apuCity),
      apuHeroImageUrl: normalizeField(artistDraft.apuHeroImageUrl),
      apuSpotifyArtistId: normalizeField(artistDraft.apuSpotifyArtistId),
      apuSpotifyUrl: normalizeField(artistDraft.apuSpotifyUrl),
      apuYoutubeChannelId: normalizeField(artistDraft.apuYoutubeChannelId),
      apuYoutubeUrl: normalizeField(artistDraft.apuYoutubeUrl),
      apuWebsiteUrl: normalizeField(artistDraft.apuWebsiteUrl),
      apuFeaturedVideoUrl: normalizeField(artistDraft.apuFeaturedVideoUrl),
      apuGenreIds: artistDraft.apuGenreIds,
      apuHighlights: normalizeField(artistDraft.apuHighlights),
    };
    // Only the signed-in artist's own saved cover counts as unchanged.
    const published = artistProfileQuery.data;
    const persistedCover = published && published.apArtistId === session.partyId
      ? published.apHeroImageUrl ?? null : null;
    updateArtistProfileMutation.mutate({
      payload, submittedDraft: artistDraft, isCurrentOwner: isCurrentArtistOwner,
      acknowledgeSave: acknowledgeArtistSave, persistedCover,
    });
  };

  const artistPublicPath = useMemo(() => {
    const published = artistProfileQuery.data;
    if (sessionLoading || !canEditArtist || !artistProfileQuery.isSuccess
        || published?.apArtistId !== viewerId) return null;
    // Never expose an unsaved or cross-account draft as a public, shareable URL.
    return buildArtistPublicPath(published.apArtistId, published.apSlug);
  }, [artistProfileQuery.data, artistProfileQuery.isSuccess, canEditArtist, sessionLoading, viewerId]);

  const artistPublicUrl = useMemo(() => {
    if (!artistPublicPath) return null;
    if (typeof window === 'undefined') return artistPublicPath;
    return `${window.location.origin}${artistPublicPath}`;
  }, [artistPublicPath]);
  const artistProfileChecklist = useMemo(
    () => [
      { label: 'Slug público', ready: Boolean((artistDraft.apuSlug ?? '').trim()) },
      { label: 'Bio', ready: Boolean((artistDraft.apuBio ?? '').trim()) },
      { label: 'Portada', ready: Boolean((artistDraft.apuHeroImageUrl ?? '').trim()) },
      {
        label: 'Spotify',
        ready: Boolean((artistDraft.apuSpotifyUrl ?? '').trim() || (artistDraft.apuSpotifyArtistId ?? '').trim()),
      },
      {
        label: 'YouTube',
        ready: Boolean((artistDraft.apuYoutubeUrl ?? '').trim() || (artistDraft.apuYoutubeChannelId ?? '').trim()),
      },
    ],
    [
      artistDraft.apuBio,
      artistDraft.apuHeroImageUrl,
      artistDraft.apuSlug,
      artistDraft.apuSpotifyArtistId,
      artistDraft.apuSpotifyUrl,
      artistDraft.apuYoutubeChannelId,
      artistDraft.apuYoutubeUrl,
    ],
  );
  const homeManagerActions = useMemo(
    () => [
      {
        title: 'Lanzamientos',
        description: 'Publica, corrige enlaces de audio y revisa pendientes del sello.',
        to: '/label/releases',
        label: 'Abrir lanzamientos',
      },
      {
        title: 'Artistas',
        description: 'Edita perfiles, activos y enlaces desde el módulo del sello.',
        to: '/label/artistas',
        label: 'Ir a artistas',
      },
      {
        title: 'CMS',
        description: 'Ajusta hero, texto y bloques visibles del hub.',
        to: '/configuracion/cms',
        label: 'Editar CMS',
      },
      {
        title: 'Perfil público',
        description: 'Revisa cómo se ve hoy tu perfil y abre el editor solo cuando haga falta.',
        to: artistPublicPath ?? '/label/artistas',
        label: artistPublicPath ? 'Ver perfil' : 'Preparar perfil',
      },
    ],
    [artistPublicPath],
  );

  const copyArtistPublicUrl = async () => {
    if (!artistPublicUrl) return;
    try {
      await navigator.clipboard.writeText(artistPublicUrl);
      setArtistToast('Enlace copiado.');
    } catch (error) {
      logger.warn('Failed to copy artist link', error);
      setArtistToast(artistPublicUrl);
    }
  };

  const suggestedArtists = useMemo(() => {
    if (!artists.length) return [];
    const followed = new Set(follows.map((f) => f.ffArtistId));
    return artists
      .filter((artist) => !followed.has(artist.apArtistId))
      .sort((a, b) => Number(hasArtistPicture(b)) - Number(hasArtistPicture(a)) || (b.apFollowerCount ?? 0) - (a.apFollowerCount ?? 0))
      .slice(0, 3);
  }, [artists, follows]);

  const isLoading = artistsQuery.isLoading;
  const hasArtistCatalogError = artistsQuery.isError;
  const showCatalogFallback = !isLoading && (hasArtistCatalogError || artists.length === 0);
  const showCatalogFilters = !showCatalogFallback && artists.length > 0;
  const hasPersonalizationError = profileQuery.isError || followsQuery.isError || artistProfileQuery.isError;
  const showHubDataAlert = isHomeManagerView
    ? hasArtistCatalogError
    : !showCatalogFallback && hasPersonalizationError;
  const unavailableArtistGenreIds = artistDraft.apuGenreIds.filter(
    (genreId) => !genreOptions.some((genre) => genre.id === genreId),
  );
  const emptyArtistMessage = genreFilter
    ? `No encontramos artistas en "${selectedGenreFilterName ?? 'el género seleccionado'}". Prueba otro género o limpia el filtro.`
    : 'Pronto encontrarás artistas disponibles para seguir.';

  // Comunidad is artist-first: on the fan/guest view these shortcut sections render
  // after the artist catalog (in DOM order, so focus order matches what is seen).
  // The manager hub keeps them at the top as its control panel.
  const hubShortcutSections = (
    <>
        {/* Guests have nothing to open behind these shortcuts; they get the artists and one sign-up card. */}
        {(isHomeManagerView || isAuthenticated) && <Grid container spacing={2}>
          {isHomeManagerView ? (
            <>
              <Grid item xs={12} md={3}>
                <Card
                  variant="outlined"
                  sx={{
                    p: 2.5,
                    height: '100%',
                    borderRadius: 3,
                    background: 'linear-gradient(135deg, rgba(59,130,246,0.08), rgba(14,165,233,0.08))',
                  }}
                >
                  <Stack spacing={1}>
                    <Stack direction="row" spacing={1} alignItems="center">
                      <PlayArrowIcon color="primary" />
                      <Typography variant="subtitle1" fontWeight={700} color="text.primary">Lanzamientos activos</Typography>
                    </Stack>
                    <Typography variant="body2" color="text.secondary">
                      Publica, corrige enlaces a plataformas y revisa qué lanzamientos ya están listos para salir al hub.
                    </Typography>
                    <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                      <Button component={RouterLink} to="/label/releases" variant="contained" size="small">
                        Abrir lanzamientos
                      </Button>
                      <Button component={RouterLink} to="/records" variant="text" size="small">
                        Ver catálogo público
                      </Button>
                    </Stack>
                  </Stack>
                </Card>
              </Grid>
              <Grid item xs={12} md={3}>
                <Card
                  variant="outlined"
                  sx={{
                    p: 2.5,
                    height: '100%',
                    borderRadius: 3,
                    background: 'linear-gradient(135deg, rgba(16,185,129,0.08), rgba(34,197,94,0.08))',
                  }}
                >
                  <Stack spacing={1}>
                    <Stack direction="row" spacing={1} alignItems="center">
                      <EditIcon color="success" />
                      <Typography variant="subtitle1" fontWeight={700} color="text.primary">Artistas y perfil</Typography>
                    </Stack>
                    <Typography variant="body2" color="text.secondary">
                      Ajusta bio, portada y slugs desde el panel del sello sin perder el contexto del inicio.
                    </Typography>
                    <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                      <Button component={RouterLink} to="/label/artistas" variant="contained" color="success" size="small">
                        Editar artistas
                      </Button>
                      <Button component={RouterLink} to={artistPublicPath ?? '/label/artistas'} variant="text" size="small">
                        {artistPublicPath ? 'Ver perfil público' : 'Preparar perfil'}
                      </Button>
                    </Stack>
                  </Stack>
                </Card>
              </Grid>
              <Grid item xs={12} md={3}>
                <Card
                  variant="outlined"
                  sx={{
                    p: 2.5,
                    height: '100%',
                    borderRadius: 3,
                    background: 'linear-gradient(135deg, rgba(14,165,233,0.08), rgba(99,102,241,0.08))',
                  }}
                >
                  <Stack spacing={1}>
                    <Stack direction="row" spacing={1} alignItems="center">
                      <StorefrontIcon color="info" />
                      <Typography variant="subtitle1" fontWeight={700} color="text.primary">CMS y visibilidad</Typography>
                    </Stack>
                    <Typography variant="body2" color="text.secondary">
                      Cambia hero, texto y bloques visibles del hub antes de revisar cómo sale en público.
                    </Typography>
                    <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                      <Button component={RouterLink} to="/configuracion/cms" variant="contained" color="info" size="small">
                        Editar CMS
                      </Button>
                      <Button component={RouterLink} to="/fans" variant="text" size="small">
                        Vista comunidad
                      </Button>
                    </Stack>
                  </Stack>
                </Card>
              </Grid>
              <Grid item xs={12} md={3}>
                <Card
                  variant="outlined"
                  sx={{
                    p: 2.5,
                    height: '100%',
                    borderRadius: 3,
                    background: 'linear-gradient(135deg, rgba(236,72,153,0.08), rgba(249,115,22,0.08))',
                  }}
                >
                  <Stack spacing={1}>
                    <Stack direction="row" spacing={1} alignItems="center">
                      <EventAvailableIcon color="secondary" />
                      <Typography variant="subtitle1" fontWeight={700} color="text.primary">Reservas y activaciones</Typography>
                    </Stack>
                    <Typography variant="body2" color="text.secondary">
                      Revisa el flujo público de reservas y mantén a mano los accesos a sesiones y radio.
                    </Typography>
                    <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                      <Button component={RouterLink} to="/reservar" variant="contained" color="secondary" size="small">
                        Abrir reservas
                      </Button>
                      <Button component={RouterLink} to={radioTargetPath} variant="text" size="small">
                        Radio y en vivo
                      </Button>
                    </Stack>
                  </Stack>
                </Card>
              </Grid>
            </>
          ) : (
            <>
              <Grid item xs={12} md={3}>
                <Card
                  variant="outlined"
                  sx={{
                    p: 2.5,
                    height: '100%',
                    borderRadius: 3,
                    background: 'linear-gradient(135deg, rgba(59,130,246,0.08), rgba(14,165,233,0.08))',
                  }}
                >
                  <Stack spacing={1}>
                    <Stack direction="row" spacing={1} alignItems="center">
                      <EventAvailableIcon color="primary" />
                      <Typography variant="subtitle1" fontWeight={700} color="text.primary">Experiencias y reservas</Typography>
                    </Stack>
                    <Typography variant="body2" color="text.secondary">
                      Agenda sesiones privadas, escuchas guiadas o transmisiones con tus artistas favoritos.
                    </Typography>
                    <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                      <Button component={RouterLink} to="/reservar" variant="contained" size="small">
                        Reservar ahora
                      </Button>
                      <Button component={RouterLink} to="/live-sessions/registro" variant="text" size="small">
                        Sesión en vivo
                      </Button>
                    </Stack>
                  </Stack>
                </Card>
              </Grid>
              <Grid item xs={12} md={3}>
                <Card
                  variant="outlined"
                  sx={{
                    p: 2.5,
                    height: '100%',
                    borderRadius: 3,
                    background: 'linear-gradient(135deg, rgba(16,185,129,0.08), rgba(34,197,94,0.08))',
                  }}
                >
                  <Stack spacing={1}>
                    <Stack direction="row" spacing={1} alignItems="center">
                      <WorkspacePremiumIcon color="success" />
                      <Typography variant="subtitle1" fontWeight={700} color="text.primary">Membresías y niveles</Typography>
                    </Stack>
                    <Typography variant="body2" color="text.secondary">
                      Accede a beneficios, lanzamientos anticipados y contenido exclusivo por artista.
                    </Typography>
                    <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                      <Button component={RouterLink} to="/marketplace?category=packages" variant="contained" color="success" size="small">
                        Ver membresías
                      </Button>
                      <Button
                        component={RouterLink}
                        to={canManageReleases ? '/label/releases' : '/marketplace'}
                        variant="text"
                        size="small"
                      >
                        {canManageReleases ? 'Gestionar lanzamientos' : 'Explorar catálogo'}
                      </Button>
                    </Stack>
                  </Stack>
                </Card>
              </Grid>
              <Grid item xs={12} md={3}>
                <Card
                  variant="outlined"
                  sx={{
                    p: 2.5,
                    height: '100%',
                    borderRadius: 3,
                    background: 'linear-gradient(135deg, rgba(14,165,233,0.08), rgba(99,102,241,0.08))',
                  }}
                >
                  <Stack spacing={1}>
                    <Stack direction="row" spacing={1} alignItems="center">
                      <StorefrontIcon color="info" />
                      <Typography variant="subtitle1" fontWeight={700} color="text.primary">Tienda</Typography>
                    </Stack>
                    <Typography variant="body2" color="text.secondary">
                      Compra merch, paquetes digitales y ediciones limitadas directo del artista o del sello.
                    </Typography>
                    <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                      <Button component={RouterLink} to="/marketplace" variant="contained" color="info" size="small">
                        Abrir tienda
                      </Button>
                      <Button component={RouterLink} to="/records" variant="text" size="small">
                        Lanzamientos del sello
                      </Button>
                    </Stack>
                  </Stack>
                </Card>
              </Grid>
              <Grid item xs={12} md={3}>
                <Card
                  variant="outlined"
                  sx={{
                    p: 2.5,
                    height: '100%',
                    borderRadius: 3,
                    background: 'linear-gradient(135deg, rgba(236,72,153,0.08), rgba(249,115,22,0.08))',
                  }}
                >
                  <Stack spacing={1}>
                    <Stack direction="row" spacing={1} alignItems="center">
                      <RadioIcon color="secondary" />
                      <Typography variant="subtitle1" fontWeight={700} color="text.primary">Radio y audio</Typography>
                    </Stack>
                    <Typography variant="body2" color="text.secondary">
                      Únete a transmisiones en vivo o escucha la radio curada mientras sigues artistas.
                    </Typography>
                    <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                      <Button component={RouterLink} to={radioTargetPath} variant="contained" color="secondary" size="small">
                        Abrir radio
                      </Button>
                      {session?.partyId && (
                        <Button component={RouterLink} to={`/perfil/${session.partyId}`} variant="text" size="small">
                          Ver mi perfil
                        </Button>
                      )}
                    </Stack>
                  </Stack>
                </Card>
              </Grid>
            </>
          )}
        </Grid>}

        <Grid container spacing={2}>
          {isAuthenticated && <Grid item xs={12} md={8}>
            <Stack spacing={2}>
              {canSeeReleaseFeed && canonicalReleaseFeed.length > 0 && (
                <Card sx={{ p: 3 }} component="section" aria-labelledby="canonical-music-feed-title">
                  <Stack spacing={1.5}>
                    <Box>
                      <Typography id="canonical-music-feed-title" component="h2" variant="h6">
                        Lanzamientos publicados en TDF
                      </Typography>
                      <Typography variant="body2" color="text.secondary">
                        Música disponible ahora de los artistas de este feed.
                      </Typography>
                    </Box>
                    {canonicalReleaseFeed.slice(0, 8).map((release) => (
                      <PublishedReleaseCard compact key={release.id} release={release} />
                    ))}
                    <Button component={RouterLink} to="/musica" sx={{ alignSelf: 'flex-start' }}>
                      Ver catálogo musical
                    </Button>
                  </Stack>
                </Card>
              )}
              {canSeeReleaseFeed && (partialCatalog || releaseFeedQuery.isError) && <Alert severity="warning">No pudimos cargar todo el catálogo. <Button onClick={() => { void releaseFeedQuery.refetch(); }}>Reintentar</Button></Alert>}
              {(!canSeeReleaseFeed || (!partialCatalog && !releaseFeedQuery.isError) || releaseFeed.length > 0) && <ReleaseFeed
                audioFileInputRef={audioFileInputRef}
                canManageReleases={canManageReleases}
                canSeeReleaseFeed={canSeeReleaseFeed}
                enableFanRolePending={enableFanRoleMutation.isPending}
                feedLimit={feedLimit}
                hasAuthToken={hasAuthToken}
                hasFollows={hasFollows}
                hasReleaseTargets={hasReleaseTargets}
                isAuthenticated={isAuthenticated}
                isFan={isFan}
                isHomeManagerView={isHomeManagerView}
                loading={releaseFeedQuery.isLoading}
                loginPath={loginPath}
                pendingUploadRelease={pendingUploadRelease}
                releaseAudioMap={releaseAudioMap}
                releaseFeed={releaseFeed}
                releaseLinkDraft={releaseLinkDraft}
                streamingFallbacks={streamingFallbacks}
                uploadError={uploadError}
                uploadingReleaseId={uploadingReleaseId}
                visibleFeed={visibleFeed}
                onCancelUpload={handleCancelReleaseUpload}
                onDriveUploadComplete={handleDriveReleaseUploadComplete}
                onEnableFanRole={() => enableFanRoleMutation.mutate()}
                onPlayRelease={handlePlayRelease}
                onReleaseLinkDraftChange={setReleaseLinkDraft}
                onSaveReleaseLink={handleSaveReleaseLink}
                onShowLess={() => setFeedLimit(4)}
                onShowMore={() => setFeedLimit((prev) => Math.min(prev + 4, releaseFeed.length))}
                onUploadTrigger={handleUploadTrigger}
              />}
            </Stack>
          </Grid>}
          <Grid item xs={12} md={isAuthenticated ? 4 : 12}>
            <Stack spacing={2} height="100%" direction={isAuthenticated ? 'column' : { xs: 'column', md: 'row' }} sx={{ '& > *': { flex: isAuthenticated ? undefined : 1 } }}>
              <Card sx={{ p: 3 }}>
                <Stack spacing={1.5}>
                  <Typography variant="h6">
                    {!isAuthenticated ? 'Empieza aquí' : canManageReleases ? 'Panel del sello' : 'Panel rápido'}
                  </Typography>
                  {isAuthenticated && <Stack direction="row" spacing={1} flexWrap="wrap">
                    {isHomeManagerView ? (
                      <>
                        <StatPill label="Artistas en hub" value={artists.length} />
                        <StatPill label="Lanzamientos visibles" value={releaseFeed.length} />
                        {artistProfileQuery.data && (
                          <StatPill label="Fans de tu perfil" value={artistProfileQuery.data.apFollowerCount} />
                        )}
                      </>
                    ) : (
                      <>
                        <StatPill label="Artistas que sigues" value={follows.length} />
                        {artistProfileQuery.data && (
                          <StatPill label="Fans de tu perfil" value={artistProfileQuery.data.apFollowerCount} />
                        )}
                      </>
                    )}
                  </Stack>}
                  <Typography variant="body2" color="text.secondary">
                    {!isAuthenticated
                      ? 'Explora artistas, guarda favoritos al crear tu cuenta y vuelve para seguir sus lanzamientos.'
                      : canManageReleases
                        ? 'Revisa lanzamientos, perfiles y activos del hub desde un solo lugar.'
                        : isFan
                          ? 'Actualiza tu perfil fan y sigue artistas para ordenar mejor tu feed.'
                          : 'Activa tu rol Fan para guardar artistas y recibir novedades personalizadas.'}
                  </Typography>
                  {!isAuthenticated && (
                    <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                      <Button
                        component={RouterLink}
                        to="/login?signup=1&intent=follow_artists&redirect=/fans"
                        variant="outlined"
                        sx={{ textTransform: 'none' }}
                      >
                        Crear cuenta fan
                      </Button>
                      <Button component={RouterLink} to="/records" variant="text" sx={{ textTransform: 'none' }}>
                        Ver lanzamientos
                      </Button>
                    </Stack>
                  )}
                  {isAuthenticated && canManageReleases && (
                    <Button component={RouterLink} to="/label/releases" variant="outlined">
                      Gestionar lanzamientos
                    </Button>
                  )}
                  {isAuthenticated && !canManageReleases && (
                    <Button component={RouterLink} to="/records" variant="outlined">
                      Ver sesiones y lanzamientos
                    </Button>
                  )}
                </Stack>
              </Card>
              {(isAuthenticated || suggestedArtists.length > 0) && <Card sx={{ p: 3 }}>
                <Stack spacing={1.5}>
                  <Typography variant="h6">
                    {isHomeManagerView ? 'Atajos de gestión' : !isAuthenticated ? 'Artistas destacados' : 'Sugerencias para seguir'}
                  </Typography>
                  {isHomeManagerView ? (
                    <Stack spacing={1.25}>
                      {homeManagerActions.map((action) => (
                        <Box
                          key={action.title}
                          sx={{
                            p: 2,
                            borderRadius: 2,
                            border: '1px solid',
                            borderColor: 'divider',
                            bgcolor: 'background.paper',
                          }}
                        >
                          <Stack spacing={1}>
                            <Typography variant="subtitle1" fontWeight={700} color="text.primary">
                              {action.title}
                            </Typography>
                            <Typography variant="body2" color="text.secondary">
                              {action.description}
                            </Typography>
                            <Button component={RouterLink} to={action.to} variant="outlined" size="small" sx={{ alignSelf: 'flex-start' }}>
                              {action.label}
                            </Button>
                          </Stack>
                        </Box>
                      ))}
                    </Stack>
                  ) : (
                    <>
                      {suggestedArtists.length === 0 && (
                        <Typography variant="body2" color="text.secondary">
                          {!isAuthenticated
                            ? 'Inicia sesión para guardar favoritos y recibir nuevos lanzamientos aquí.'
                            : 'Ya sigues a todos los artistas activos en el hub.'}
                        </Typography>
                      )}
                      {suggestedArtists.length > 0 && (
                        <Stack spacing={1.25}>
                          {suggestedArtists.map((artist) => (
                            <Box
                              key={artist.apArtistId}
                              sx={{
                                p: 2,
                                borderRadius: 2,
                                border: '1px solid',
                                borderColor: 'divider',
                                bgcolor: 'background.paper',
                              }}
                            >
                              <Stack direction="row" justifyContent="space-between" alignItems="center" spacing={1.5}>
                                <Stack direction="row" spacing={1.5} alignItems="center">
                                  <ArtistProfileLink partyId={artist.apArtistId} slug={artist.apSlug} sx={{ display: 'block' }}>
                                    <ArtistProfileImage artistName={artist.apDisplayName} imageUrl={artist.apHeroImageUrl} slug={artist.apSlug} width={40} height={40} sx={{ borderRadius: '50%' }} />
                                  </ArtistProfileLink>
                                  <Box>
                                    <Typography variant="subtitle1" fontWeight={700} color="text.primary">
                                      <ArtistProfileLink partyId={artist.apArtistId} slug={artist.apSlug}>
                                        {artist.apDisplayName}
                                      </ArtistProfileLink>
                                    </Typography>
                                    {artist.apCity && (
                                      <Typography variant="caption" color="text.secondary">
                                        {artist.apCity}
                                      </Typography>
                                    )}
                                  </Box>
                                </Stack>
                                <Button
                                  variant="contained"
                                  size="small"
                                  onClick={() => handleFollowToggle(artist.apArtistId, false)}
                                  disabled={followMutation.isPending || unfollowMutation.isPending || (hasAuthToken && (!isFan || !followsQuery.isSuccess || followsQuery.isFetching))}
                                >
                                  Seguir
                                </Button>
                              </Stack>
                              {artist.apGenres && (
                                <Stack direction="row" spacing={0.5} mt={1} flexWrap="wrap">
                                  {artist.apGenres.split(',').slice(0, 3).map((genre) => (
                                    <Chip key={genre.trim()} label={genre.trim()} size="small" variant="outlined" />
                                  ))}
                                </Stack>
                              )}
                            </Box>
                          ))}
                        </Stack>
                      )}
                    </>
                  )}
                </Stack>
              </Card>}
            </Stack>
          </Grid>
        </Grid>
    </>
  );

  // On the artist page (/mi-artista) the artist profile is the job: it comes
  // first, and these two general sections follow it instead of preceding it.
  const myEventsPanel = viewerId != null && !sessionLoading ? <MyEventsPanel partyId={viewerId} /> : null;
  const fanProfileSection = (
    <>
      {isFan && profileQuery.isError && (
        <Alert severity="error" action={<Button onClick={() => void profileQuery.refetch()}>Reintentar perfil fan</Button>}>
          No pudimos cargar tu perfil fan. Vuelve a cargarlo antes de guardar.
        </Alert>
      )}
      {isFan && (
        <FanProfileEditor
          avatarInputRef={avatarInputRef}
          displayNameFallback={session?.displayName}
          genreCatalogError={genresCatalogQuery.isError}
          genreCatalogReady={genresCatalogQuery.isSuccess}
          genreOptions={genreOptions}
          profileReady={profileReady}
          profileDraft={profileDraft}
          saving={updateProfileMutation.isPending}
          setProfileDraft={setProfileDraft}
          onAvatarFileChange={handleAvatarFileChange}
          onSave={handleSaveProfile}
        />
      )}
    </>
  );

  return (
    <>
      <Box sx={{ minHeight: '100vh', bgcolor: 'background.default', py: 6, px: { xs: 2, md: 6 } }}>
      <input
        ref={audioFileInputRef}
        type="file"
        accept="audio/*"
        hidden
        onChange={(event) => {
          void handleAudioFileChange(event);
        }}
      />
      <Stack spacing={3} maxWidth="lg" sx={{ mx: 'auto' }}>
        {!isHomeManagerView && !focusArtist && starterArtists.length > 0 && (
          <FirstFollowStarter
            artists={starterArtists}
            followedIds={followedArtistIds}
            disabled={followMutation.isPending || unfollowMutation.isPending || !followsQuery.isSuccess || followsQuery.isFetching}
            onToggle={handleFollowToggle}
            onSeeAll={() => document.getElementById('artist-list')?.scrollIntoView({ behavior: 'smooth', block: 'start' })}
          />
        )}
        <Stack spacing={1}>
          <Typography variant="h3" component="h1" fontWeight={700} color="text.primary">
            {isHomeManagerView ? 'Inicio — Gestión del hub' : cmsPayload?.heroTitle ?? 'Comunidad — Conecta con tus artistas'}
          </Typography>
          <Typography variant="body1" color="text.secondary">
            {isHomeManagerView
              ? 'Prioriza lanzamientos, artistas, CMS y perfil público desde un solo lugar sin entrar a cada módulo por separado.'
              : cmsPayload?.heroSubtitle ?? 'Sigue a tus artistas favoritos, recibe lanzamientos y escucha sus playlists oficiales en Spotify y YouTube.'}
          </Typography>
          {!isAuthenticated && (
            <Typography variant="body2">
              ¿Quieres guardar tus artistas?{' '}
              <Link component={RouterLink} to={loginPath} underline="always">
                Inicia sesión o crea una cuenta
              </Link>
              .
            </Typography>
          )}
          {isHomeManagerView && (
            <Typography variant="body2" color="text.secondary">
              Usa este inicio como panel de mando y abre el editor completo sólo cuando necesites cambiar contenido.
            </Typography>
          )}
        </Stack>
        {!focusArtist && myEventsPanel}
        {!focusArtist && <CommunityDiscovery />}
        {onboarding.loading && <CircularProgress size={20} aria-label={t('fanHubOnboarding.loading')} />}
        {onboarding.loadError && (
          <Alert severity="warning" action={<Button color="inherit" onClick={onboarding.retryLoad}>{t('fanHubOnboarding.retry')}</Button>}>
            {t('fanHubOnboarding.loadError')}
          </Alert>
        )}
        {onboarding.saveError && (
          <Alert severity="warning" action={<Button color="inherit" onClick={onboarding.dismiss}>{t('fanHubOnboarding.retry')}</Button>}>
            {t('fanHubOnboarding.saveError')}
          </Alert>
        )}
        {onboarding.saving && <Alert severity="info" role="status">{t('fanHubOnboarding.saving')}</Alert>}
        {onboarding.visible && (
          <Alert
            severity="info"
            onClose={onboarding.saving ? undefined : onboarding.dismiss}
            closeText={t('fanHubOnboarding.close')}
            sx={{ '& .MuiAlert-message': { minWidth: 0, overflow: 'visible' } }}
            icon={<VisibilityIcon />}
          >
            <AlertTitle>{t(isHomeManagerView ? 'fanHubOnboarding.managerTitle' : 'fanHubOnboarding.title')}</AlertTitle>
            {isHomeManagerView ? (
              <Stack spacing={1}>
                <Typography variant="body2">Atajos rápidos para operar el hub desde este inicio:</Typography>
                <Stack direction="row" spacing={1} flexWrap="wrap">
                  <Chip label="Gestionar lanzamientos" component={RouterLink} to="/label/releases" clickable />
                  <Chip label="Editar artistas" component={RouterLink} to="/label/artistas" clickable />
                  <Chip label="Editar CMS" component={RouterLink} to="/configuracion/cms" clickable variant="outlined" />
                  <Chip
                    label={artistEditorOpen ? 'Ocultar editor' : 'Abrir editor'}
                    clickable
                    color={artistEditorOpen ? 'secondary' : 'default'}
                    onClick={() => {
                      setArtistEditorOpen((prev) => !prev);
                      if (!artistEditorOpen) {
                        artistSectionRef.current?.scrollIntoView({ behavior: 'smooth', block: 'start' });
                      }
                    }}
                  />
                  <Button component={RouterLink} to="/mi-artista/campanas" variant="contained">Lanzar video</Button>
                  {artistPublicPath && (
                    <Chip label="Ver perfil público" component={RouterLink} to={artistPublicPath} clickable variant="outlined" />
                  )}
                </Stack>
              </Stack>
            ) : (
              <Stack spacing={1}>
                <Typography variant="body2">Sigue estos pasos rápidos para sacar provecho:</Typography>
                <Stack direction="row" spacing={1} flexWrap="wrap">
                  <Chip
                    label={hasFollows ? '✔ Ya sigues artistas' : 'Seguir artistas'}
                    color={hasFollows ? 'success' : 'default'}
                    onClick={() => {
                      const el = document.getElementById('artist-list');
                      el?.scrollIntoView({ behavior: 'smooth', block: 'start' });
                    }}
                  />
                  <Chip
                    label={releaseFeed.length > 0 ? '✔ Lanzamientos vistos' : 'Ver lanzamientos'}
                    color={releaseFeed.length > 0 ? 'success' : 'default'}
                    onClick={() => setFeedLimit((prev) => Math.max(prev, 6))}
                  />
                  <Chip
                    label="Reservar estudio"
                    component={RouterLink}
                    to="/reservar"
                    clickable
                  />
                  {canManageReleases && (
                    <Chip
                      label="Editar CMS"
                      component={RouterLink}
                      to="/configuracion/cms"
                      clickable
                      variant="outlined"
                    />
                  )}
                </Stack>
              </Stack>
            )}
          </Alert>
        )}
        {showHubDataAlert && (
          <Alert
            severity={hasArtistCatalogError ? 'info' : 'warning'}
            action={
              <Stack direction="row" spacing={1}>
                <Button
                  size="small"
                  variant="outlined"
                  onClick={() => {
                    void artistsQuery.refetch();
                    if (isFan && !isHomeManagerView) {
                      void profileQuery.refetch();
                      const failedFollow = followMutation.isError ? followMutation.variables : undefined;
                      const failedUnfollow = unfollowMutation.isError ? unfollowMutation.variables : undefined;
                      const failed = failedFollow ?? failedUnfollow;
                      if (failed?.ownsSession()) {
                        if (!followActionPending.current) {
                          followActionPending.current = true;
                          void reconcileFailedFollow(failed, Boolean(failedFollow))
                            .finally(() => { followActionPending.current = false; });
                        }
                      } else void followsQuery.refetch();
                    }
                    if (canEditArtist) {
                      void artistProfileQuery.refetch();
                    }
                  }}
                >
                  Reintentar
                </Button>
                {isHomeManagerView ? (
                  <Button size="small" component={RouterLink} to="/label/artistas">
                    Abrir artistas
                  </Button>
                ) : hasArtistCatalogError ? (
                  <Button size="small" component={RouterLink} to="/records">
                    Ver lanzamientos
                  </Button>
                ) : null}
              </Stack>
            }
          >
            {isHomeManagerView
              ? 'No pudimos refrescar el catálogo del hub. Sigue trabajando desde Lanzamientos, Artistas o CMS mientras vuelve la conexión.'
              : hasArtistCatalogError
                ? 'No pudimos cargar el catálogo completo ahora mismo. Mientras vuelve, aún puedes explorar lanzamientos, sesiones y reservas.'
                : 'Tuvimos un problema cargando tu información. Revisa tu conexión o intenta de nuevo.'}
          </Alert>
        )}

        {((followMutation.isError && followMutation.variables?.ownsSession() && followMutation.variables !== recoveredFollowRequest)
          || (unfollowMutation.isError && unfollowMutation.variables?.ownsSession() && unfollowMutation.variables !== recoveredFollowRequest)) && (
          <Alert severity="warning">{t('artistFollow.changeError')}</Alert>
        )}

        {isHomeManagerView && hubShortcutSections}

        {!isFan && !canManageReleases && session && (
          <Alert
            severity="info"
            action={
              <Button
                size="small"
                variant="contained"
                onClick={() => enableFanRoleMutation.mutate()}
                disabled={enableFanRoleMutation.isPending}
              >
                {enableFanRoleMutation.isPending ? 'Enviando…' : 'Solicitar rol Fan'}
              </Button>
            }
          >
            Solicita el rol Fan para ver el feed y editar tu perfil. Otra persona autorizada debe aprobar el cambio.
            {enableFanRoleMutation.isError && (
              <Typography variant="body2" color="error">
                {friendlyErrorMessage(enableFanRoleMutation.error, 'No pudimos activar el rol.')}
              </Typography>
            )}
          </Alert>
        )}

        {!focusArtist && fanProfileSection}

        {focusArtist && session && !canEditArtist && (
          <Alert severity="info" action={<Button component={RouterLink} to="/artista/crear">Crear mi perfil</Button>}>
            Activa tu perfil de artista y empieza a editarlo, sin esperar aprobación.
          </Alert>
        )}

        {canEditArtist && (
          <div ref={artistSectionRef}>
            <ProfileSectionCard
              title={isHomeManagerView ? 'Perfil público del artista' : 'Perfil de artista'}
              description={
                isHomeManagerView
                  ? 'Revisa el estado del perfil y abre el editor completo sólo cuando necesites cambiar contenido.'
                  : 'Cualquier usuario puede convertirse en artista y publicar su perfil.'
              }
              actions={
                <Stack direction="row" spacing={2} alignItems="center">
                  {artistProfileQuery.data && (
                    <Chip label={`${artistProfileQuery.data.apFollowerCount} fans`} color="secondary" />
                  )}
                  {artistPublicPath && (
                    <Button
                      size="small"
                      variant="outlined"
                      component="a"
                      href={artistPublicPath}
                      target="_blank"
                      rel="noopener noreferrer"
                      startIcon={<LaunchIcon />}
                      sx={{ textTransform: 'none' }}
                    >
                      Ver público
                    </Button>
                  )}
                  {artistPublicUrl && (
                    <Button
                      size="small"
                      variant="text"
                      onClick={() => void copyArtistPublicUrl()}
                      startIcon={<ContentCopyIcon />}
                      sx={{ textTransform: 'none' }}
                    >
                      Copiar enlace
                    </Button>
                  )}
                  {isHomeManagerView && (
                    <Button
                      size="small"
                      variant={artistEditorOpen ? 'outlined' : 'contained'}
                      onClick={() => setArtistEditorOpen((prev) => !prev)}
                    >
                      {artistEditorOpen ? 'Ocultar editor' : 'Editar aquí'}
                    </Button>
                  )}
                </Stack>
              }
            >
              {isHomeManagerView && !artistEditorOpen ? (
                <Stack spacing={2}>
                  {artistProfileQuery.isLoading && (
                    <Box display="flex" justifyContent="center" py={1}>
                      <CircularProgress size={20} aria-label={t('fanHubOnboarding.artistLoading')} />
                    </Box>
                  )}
                  {artistProfileQuery.isError && (
                    <Alert severity="warning" action={<Button onClick={() => void artistProfileQuery.refetch()}>Reintentar perfil de artista</Button>}>
                      No pudimos cargar tu perfil de artista. Vuelve a cargarlo antes de guardar.
                    </Alert>
                  )}
                  <Stack direction="row" spacing={1} flexWrap="wrap">
                    {artistProfileChecklist.map((item) => (
                      <Chip
                        key={item.label}
                        label={`${item.label}: ${item.ready ? 'Listo' : 'Pendiente'}`}
                        color={item.ready ? 'success' : 'default'}
                        variant={item.ready ? 'filled' : 'outlined'}
                        size="small"
                      />
                    ))}
                  </Stack>
                  <Typography variant="body2" color="text.secondary">
                    Mantén este bloque como resumen. Cuando necesites cambiar texto, enlaces o portada, abre el editor y luego vuelve a cerrarlo para recuperar foco en el inicio.
                  </Typography>
                  <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
                    <Button variant="contained" onClick={() => setArtistEditorOpen(true)}>
                      Editar aquí
                    </Button>
                    <Button component={RouterLink} to="/label/artistas" variant="outlined">
                      Ir a artistas
                    </Button>
                    <Button component={RouterLink} to="/label/releases" variant="outlined">
                      Abrir lanzamientos
                    </Button>
                  </Stack>
                </Stack>
              ) : (
                <>
                  {artistProfileQuery.isLoading && <CircularProgress size={20} aria-label={t('fanHubOnboarding.artistLoading')} />}
                  {artistProfileQuery.isError && (
                    <Alert severity="error" action={<Button onClick={() => void artistProfileQuery.refetch()}>Reintentar perfil de artista</Button>}>No pudimos cargar tu perfil de artista.</Alert>
                  )}
                  <Box component="fieldset" disabled={!artistProfileReady} sx={{ border: 0, p: 0, m: 0, minWidth: 0 }}>
                    <Stack spacing={2}>
                      {artistDraftRestored && <Alert severity="info">{i18n.language.startsWith('en')
                        ? 'We restored your unsaved changes from this tab. If your selected file is no longer available, select only that file again.'
                        : 'Recuperamos los cambios sin guardar de esta pestaña. Si el archivo seleccionado ya no está disponible, vuelve a seleccionar solo ese archivo.'}</Alert>}
                      <Stack direction={{ xs: 'column', md: 'row' }} spacing={2}>
                        <TextField
                          label="Nombre artístico"
                          value={artistDraft.apuDisplayName ?? ''}
                          onChange={(event) => {
                            const nextName = event.target.value;
                            setArtistDraft((prev) => {
                              const nextSlug = slugify(nextName);
                              return {
                                ...prev,
                                apuDisplayName: nextName,
                                apuSlug: !artistSlugTouchedRef.current && nextSlug ? nextSlug : prev.apuSlug,
                              };
                            });
                          }}
                          fullWidth
                        />
                        <TextField
                          label="Slug público"
                          value={artistDraft.apuSlug ?? ''}
                          onChange={(event) => {
                            artistSlugTouchedRef.current = true;
                            setArtistDraft((prev) => ({ ...prev, apuSlug: event.target.value }));
                          }}
                          onBlur={(event) => {
                            const cleaned = slugify(event.target.value);
                            setArtistDraft((prev) => ({ ...prev, apuSlug: cleaned }));
                          }}
                          placeholder="mi-proyecto"
                          helperText={artistPublicPath ? `URL pública guardada: ${artistPublicPath}` : 'Guarda tu perfil para obtener un enlace público.'}
                          fullWidth
                        />
                      </Stack>
                      <TextField
                        label="Ciudad"
                        value={artistDraft.apuCity ?? ''}
                        onChange={(event) => setArtistDraft((prev) => ({ ...prev, apuCity: event.target.value }))}
                        fullWidth
                      />
                      <TextField
                        label="Bio"
                        multiline
                        minRows={3}
                        value={artistDraft.apuBio ?? ''}
                        onChange={(event) => setArtistDraft((prev) => ({ ...prev, apuBio: event.target.value }))}
                        fullWidth
                      />
                      <Stack spacing={1}>
                        <Typography variant="body2" fontWeight={700}>
                          Portada principal (hosteada)
                        </Typography>
                        <GoogleDriveUploadWidget
                          recoveryScope={`artist-cover:${viewerId ?? 'new'}`}
                          formRecoveryAvailable={artistDraftRecoveryAvailable}
                          multiple={false}
                          label="Subir portada"
                          visibility="public"
                          helperText="Sube la portada; guardaremos el enlace servido para evitar imágenes pesadas embebidas."
                          onComplete={(files) => {
                            if (!isCurrentArtistOwner()) return;
                            const link = files[0]?.publicUrl ?? files[0]?.webContentLink ?? files[0]?.webViewLink;
                            if (link) {
                              setArtistDraft((prev) => ({ ...prev, apuHeroImageUrl: link }));
                              setHeroImageFileName(files[0]?.name ?? 'Imagen en Drive');
                            }
                          }}
                          accept="image/*"
                          dense
                        />
                        <TextField
                          label="URL de portada (opcional)"
                          error={Boolean(artistImageUrlError(artistDraft.apuHeroImageUrl))}
                          helperText={artistImageUrlError(artistDraft.apuHeroImageUrl) ?? 'Enlace público a una imagen o archivo de Drive.'}
                          placeholder="https://"
                          value={artistDraft.apuHeroImageUrl ?? ''}
                          onChange={(event) => {
                            const val = event.target.value.trim();
                            if (val.startsWith('data:')) {
                              setHeroImageFileName('');
                              setArtistDraft((prev) => ({ ...prev, apuHeroImageUrl: '' }));
                              return;
                            }
                            setArtistDraft((prev) => ({ ...prev, apuHeroImageUrl: val }));
                            setHeroImageFileName(val ? 'Imagen enlazada' : '');
                          }}
                          fullWidth
                        />
                        <Stack direction="row" spacing={1} alignItems="center">
                          {artistDraft.apuHeroImageUrl && (
                            <Button
                              variant="text"
                              color="inherit"
                              onClick={() => {
                                setArtistDraft((prev) => ({ ...prev, apuHeroImageUrl: '' }));
                                setHeroImageFileName('');
                              }}
                            >
                              Quitar portada
                            </Button>
                          )}
                          {artistDraft.apuHeroImageUrl && (
                            <Typography variant="body2" color="text.secondary">
                              {heroImageFileName || 'Imagen existente'}
                            </Typography>
                          )}
                        </Stack>
                        <ArtistCoverPreview url={artistDraft.apuHeroImageUrl} />
                        <Typography variant="caption" color="text.secondary">
                          Guardamos sólo enlaces hospedados (Drive/CDN) para que el perfil cargue rápido.
                        </Typography>
                      </Stack>
                      {viewerId !== null && <ArtistProfilePhotosEditor key={viewerId} ownerId={viewerId} />}
                      <Stack direction={{ xs: 'column', md: 'row' }} spacing={2}>
                        <TextField
                          label="Spotify URL"
                          value={artistDraft.apuSpotifyUrl ?? ''}
                          onChange={(event) => setArtistDraft((prev) => ({ ...prev, apuSpotifyUrl: event.target.value }))}
                          fullWidth
                        />
                        <TextField
                          label="Spotify Artist ID"
                          value={artistDraft.apuSpotifyArtistId ?? ''}
                          onChange={(event) =>
                            setArtistDraft((prev) => ({ ...prev, apuSpotifyArtistId: event.target.value }))
                          }
                          fullWidth
                        />
                      </Stack>
                      <Stack direction={{ xs: 'column', md: 'row' }} spacing={2}>
                        <TextField
                          label="YouTube URL"
                          value={artistDraft.apuYoutubeUrl ?? ''}
                          onChange={(event) => setArtistDraft((prev) => ({ ...prev, apuYoutubeUrl: event.target.value }))}
                          fullWidth
                        />
                        <TextField
                          label="YouTube Channel ID"
                          value={artistDraft.apuYoutubeChannelId ?? ''}
                          onChange={(event) =>
                            setArtistDraft((prev) => ({ ...prev, apuYoutubeChannelId: event.target.value }))
                          }
                          fullWidth
                        />
                      </Stack>
                      <Stack direction={{ xs: 'column', md: 'row' }} spacing={2}>
                        <TextField
                          label="Sitio web"
                          value={artistDraft.apuWebsiteUrl ?? ''}
                          onChange={(event) => setArtistDraft((prev) => ({ ...prev, apuWebsiteUrl: event.target.value }))}
                          fullWidth
                        />
                        <TextField
                          label="Video destacado"
                          value={artistDraft.apuFeaturedVideoUrl ?? ''}
                          onChange={(event) =>
                            setArtistDraft((prev) => ({ ...prev, apuFeaturedVideoUrl: event.target.value }))
                          }
                          fullWidth
                        />
                      </Stack>
                      <Stack direction={{ xs: 'column', md: 'row' }} spacing={2}>
                        <Autocomplete
                          multiple
                          disabled={!genresCatalogQuery.isSuccess}
                          options={genreOptions}
                          value={genreOptions.filter((genre) => artistDraft.apuGenreIds.includes(genre.id))}
                          getOptionLabel={(genre) => genre.name}
                          isOptionEqualToValue={(option, value) => option.id === value.id}
                          onChange={(_event, selected) => setArtistDraft((prev) => ({
                            ...prev,
                            apuGenreIds: selected.map((genre) => genre.id),
                          }))}
                          renderInput={(params) => (
                            <TextField
                              {...params}
                              label="Géneros"
                              helperText="Selecciona valores del catálogo publicado."
                            />
                          )}
                          fullWidth
                        />
                        {/* TAX-GENRE-SUGGESTION-001: a missing genre can be suggested; pending ones stay visible here. */}
                        <Stack spacing={1} sx={{ minWidth: { md: 200 } }}>
                          <Button size="small" variant="outlined" onClick={() => setGenreSuggestionOpen(true)}>
                            {t('taxonomyFilters.suggest.open')}
                          </Button>
                          <PendingGenreSuggestions enabled={Boolean(artistDraft)} />
                        </Stack>
                        <GenreSuggestionDialog
                          open={genreSuggestionOpen}
                          onClose={() => setGenreSuggestionOpen(false)}
                          onGenreReady={(genreId) => {
                            void genresCatalogQuery.refetch();
                            setArtistDraft((prev) => (prev.apuGenreIds.includes(genreId)
                              ? prev
                              : { ...prev, apuGenreIds: [...prev.apuGenreIds, genreId] }));
                          }}
                        />
                        <TextField
                          label="Highlights"
                          value={artistDraft.apuHighlights ?? ''}
                          onChange={(event) => setArtistDraft((prev) => ({ ...prev, apuHighlights: event.target.value }))}
                          fullWidth
                        />
                      </Stack>
                      {genresCatalogQuery.isError && (
                        <Alert
                          severity="error"
                          action={
                            <Button
                              color="inherit"
                              size="small"
                              onClick={() => { void genresCatalogQuery.refetch(); }}
                              disabled={genresCatalogQuery.isRefetching}
                            >
                              {genresCatalogQuery.isRefetching ? 'Reintentando…' : 'Reintentar'}
                            </Button>
                          }
                        >
                          No se pudo cargar el catálogo de géneros. Intenta nuevamente antes de guardar.
                        </Alert>
                      )}
                      {unavailableArtistGenreIds.length > 0 && (
                        <Alert severity="warning">
                          El perfil contiene géneros inactivos o reemplazados. Selecciona valores vigentes antes de guardar.
                        </Alert>
                      )}
                      <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
                        <Button
                          variant="contained"
                          onClick={handleSaveArtistProfile}
                          disabled={!artistProfileReady || updateArtistProfileMutation.isPending || !session?.partyId || !genresCatalogQuery.isSuccess || unavailableArtistGenreIds.length > 0}
                        >
                          {updateArtistProfileMutation.isPending
                            ? 'Guardando…'
                            : isHomeManagerView ? 'Guardar cambios' : 'Actualizar perfil de artista'}
                        </Button>
                        {isHomeManagerView && (
                          <Button variant="text" onClick={() => setArtistEditorOpen(false)}>
                            Cerrar editor
                          </Button>
                        )}
                      </Stack>
                    </Stack>
                  </Box>
                </>
              )}
            </ProfileSectionCard>
          </div>
        )}

        {focusArtist && fanProfileSection}
        {focusArtist && myEventsPanel}

        {viewerId && <FollowedArtists follows={follows} />}

        {!isHomeManagerView && isLoading && (
          <Card sx={{ p: 3, borderRadius: 3 }}>
            <Stack spacing={1.5} alignItems="center" textAlign="center">
              <CircularProgress size={22} aria-label={t('fanHubOnboarding.catalogLoading')} />
              <Typography variant="subtitle1" fontWeight={700} color="text.primary">
                Cargando catálogo de artistas
              </Typography>
              <Typography variant="body2" color="text.secondary">
                Estamos trayendo perfiles, géneros y lanzamientos para este hub.
              </Typography>
              <Button component={RouterLink} to="/records" size="small">
                Ver lanzamientos mientras tanto
              </Button>
            </Stack>
          </Card>
        )}
        {/* Hold the height of the first rows of artists so nothing below jumps when they arrive. */}
        {!isHomeManagerView && isLoading && (
          <Grid container spacing={3} aria-hidden>
            {Array.from({ length: 4 }, (_, index) => (
              <Grid item xs={12} md={6} key={index}>
                <Skeleton variant="rounded" sx={{ height: { xs: 190, md: 420 } }} />
              </Grid>
            ))}
          </Grid>
        )}

        {!isHomeManagerView && showCatalogFallback && (
          <Card sx={{ p: 3, borderRadius: 3 }}>
            <Stack spacing={2}>
              <Stack spacing={0.5}>
                <Typography variant="h6">Mientras reconectamos el catálogo</Typography>
                <Typography variant="body2" color="text.secondary">
                  {hasArtistCatalogError
                    ? 'No pudimos cargar la lista completa de artistas en este momento. Aún puedes seguir explorando lanzamientos, sesiones y experiencias desde aquí.'
                    : 'Estamos renovando el catálogo del hub. Mientras tanto, aquí tienes tres rutas útiles para seguir descubriendo TDF.'}
                </Typography>
              </Stack>
              {fanHubRecoveryCards.length > 0 ? (
                <Grid container spacing={2}>
                {fanHubRecoveryCards.map((card) => (
                  <Grid item xs={12} md={4} key={card.title}>
                    <Card
                      variant="outlined"
                      sx={{
                        height: '100%',
                        borderRadius: 3,
                        overflow: 'hidden',
                        display: 'flex',
                        flexDirection: 'column',
                      }}
                    >
                      {card.resource && <Box sx={{ height: 180 }}><RecordThumbnail resource={card.resource} fallbackResources={card.fallbackResources} title={card.title} /></Box>}
                      <CardContent sx={{ flex: 1, display: 'flex', flexDirection: 'column', gap: 1.25 }}>
                        <Typography variant="overline" color="text.secondary">
                          {card.eyebrow}
                        </Typography>
                        <Typography variant="h6">{card.title}</Typography>
                        <Typography variant="body2" color="text.secondary" sx={{ flexGrow: 1 }}>
                          {card.description}
                        </Typography>
                        <Button component={RouterLink} to={card.to} variant="contained" size="small" sx={{ alignSelf: 'flex-start' }}>
                          {card.action}
                        </Button>
                      </CardContent>
                    </Card>
                  </Grid>
                ))}
                </Grid>
              ) : (
                <Alert severity={recordsFeedQuery.isError ? 'warning' : 'info'}>
                  {recordsFeedQuery.isError
                    ? 'El catálogo editorial tampoco está disponible. Conservamos tu sesión y puedes reintentar sin perder cambios.'
                    : 'Cargando el catálogo editorial publicado…'}
                </Alert>
              )}
            </Stack>
          </Card>
        )}

        {!isHomeManagerView && !showCatalogFallback && (
          <RecommendedArtists
            viewerId={viewerId}
            personalized={Boolean(isFan && hasAuthToken && !sessionLoading && followsQuery.isSuccess && hasFollows)}
            artists={artists}
            follows={follows}
            starterArtists={hasFollows ? [] : suggestedArtists}
          />
        )}

        {!isHomeManagerView && viewerId && !sessionLoading && <CommunityReferralPanel key={viewerId} />}

        {!isHomeManagerView && showCatalogFilters && (
          <Stack spacing={1} sx={{ mb: 2 }}>
            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ xs: 'stretch', sm: 'center' }}>
              <TextField
                size="small"
                aria-label="Buscar géneros"
                placeholder="Buscar géneros"
                value={genreSearch}
                inputProps={{ 'aria-label': 'Buscar géneros' }}
                onChange={(e) => setGenreSearch(e.target.value)}
                sx={{ minWidth: 200, maxWidth: 320 }}
              />
              <Button
                size="small"
                variant="text"
                onClick={() => setShowAllGenres((v) => !v)}
                disabled={filteredGenreOptions.length <= 14}
              >
                {showAllGenres ? 'Ver menos' : 'Ver todos'}
              </Button>
            </Stack>
            <Stack direction="row" spacing={1} flexWrap="wrap" alignItems="center">
              <Chip label="Todos los géneros" onClick={() => setGenreFilter('')} color={genreFilter ? 'default' : 'primary'} />
              {visibleGenreOptions.map((genre) => (
                <Chip
                  key={genre.id}
                  label={genre.name}
                  onClick={() => setGenreFilter(genre.id)}
                  color={genreFilter === genre.id ? 'primary' : 'default'}
                  variant={genreFilter === genre.id ? 'filled' : 'outlined'}
                />
              ))}
            </Stack>
          </Stack>
        )}

        {!isHomeManagerView && isFan && myClubsQuery.data && (
          <FanClubPreview clubs={myClubsQuery.data} loading={myClubsQuery.isFetching} />
        )}

        {!isHomeManagerView && !showCatalogFallback && filteredArtists.length === 0 && (
          <Alert severity="info">{emptyArtistMessage}</Alert>
        )}

        {!isHomeManagerView && showCatalogFilters && (
          <LazyPaginatedList
            items={filteredArtists}
            loading={artistsQuery.isFetching}
            pagination={{ itemLabel: 'artistas', initialRowsPerPage: ARTIST_CATALOG_INITIAL_ROWS_PER_PAGE, resetKey: genreFilter }}
            renderItems={(visibleArtists) => (
              <Grid container spacing={3} id="artist-list">
                {visibleArtists.map((artist) => {
            const spotifyUrl = artist.apSpotifyUrl ?? (artist.apSpotifyArtistId ? `https://open.spotify.com/artist/${artist.apSpotifyArtistId}` : null);
            const youtubeUrl =
              artist.apFeaturedVideoUrl ??
              artist.apYoutubeUrl ??
              (artist.apYoutubeChannelId ? `https://www.youtube.com/channel/${artist.apYoutubeChannelId}` : null);
            const artistProfilePath = buildArtistPublicPath(artist.apArtistId, artist.apSlug);
            const isFollowing = follows.some((follow) => follow.ffArtistId === artist.apArtistId);
            const spotifyButtonProps = spotifyUrl
              ? { component: 'a', href: spotifyUrl, target: '_blank', rel: 'noopener noreferrer' }
              : {};
            const youtubeButtonProps = youtubeUrl
              ? { component: 'a', href: youtubeUrl, target: '_blank', rel: 'noopener noreferrer' }
              : {};
            const displayHeroImage = getArtistHeroImage(artist.apHeroImageUrl, artist.apSlug, artist.apDisplayName);
            const featuredSources = artist.apFeaturedVideoUrl
              ? [
                  {
                    url: artist.apFeaturedVideoUrl,
                    provider: 'youtube' as const,
                    label: 'YouTube',
                    posterUrl: displayHeroImage,
                  },
                ]
              : [];
            const isFeaturedOpen = expandedFeatured.has(artist.apArtistId);
            const hasPreview = artist.apFeaturedVideoUrl && displayHeroImage;
            const latestRelease = latestReleaseByArtist.get(artist.apArtistId);
            const latestLink = latestRelease?.arSpotifyUrl ?? latestRelease?.arYoutubeUrl ?? null;
            return (
              <Grid item xs={12} md={6} key={artist.apArtistId} id={`artist-${artist.apArtistId}`}>
                <Card
                  sx={{
                    height: '100%',
                    display: 'flex',
                    flexDirection: { xs: 'row', md: 'column' },
                    alignItems: { xs: 'flex-start', md: 'stretch' },
                    overflow: 'hidden',
                    cursor: 'pointer',
                    transition: 'transform 140ms ease, box-shadow 140ms ease, border-color 140ms ease',
                    '&:hover': {
                      transform: 'translateY(-2px)',
                      boxShadow: 3,
                      borderColor: 'rgba(148,163,184,0.35)',
                    },
                  }}
                  // Pointer shortcut only: keyboard and assistive technology use the name and picture links inside.
                  onClick={() => { if (artistProfilePath) navigate(artistProfilePath); }}
                >
                  {displayHeroImage && (
                    <ArtistProfileLink partyId={artist.apArtistId} slug={artist.apSlug} sx={{ display: 'block', flexShrink: 0, pt: { xs: 2, md: 0 }, pl: { xs: 2, md: 0 } }}>
                      {/* Phones: a small avatar beside the text instead of a full-width cover. */}
                      <ArtistProfileImage artistName={artist.apDisplayName} imageUrl={displayHeroImage} width={640} height={220} sx={{ width: { xs: 64, md: '100%' }, height: { xs: 64, md: 220 }, borderRadius: { xs: '50%', md: 0 } }} />
                    </ArtistProfileLink>
                  )}
                  <CardContent sx={{ flex: 1, minWidth: 0, display: 'flex', flexDirection: 'column', gap: 1.5 }}>
                    <Stack
                      direction={{ xs: 'column', md: 'row' }}
                      spacing={2}
                      flexWrap="wrap"
                      alignItems="flex-start"
                      rowGap={2}
                    >
                      <Box flex={1} minWidth={0} sx={{ width: { xs: '100%', md: 'auto' } }}>
                        <Stack direction="row" justifyContent="space-between" alignItems="center" gap={1} flexWrap="wrap">
                          <Typography
                            variant="h5"
                            sx={{ overflowWrap: 'anywhere', minWidth: 0, '@media (max-width:899.95px)': { fontSize: '1.1rem' } }}
                          >
                            <ArtistProfileLink partyId={artist.apArtistId} slug={artist.apSlug}>
                              {artist.apDisplayName}
                            </ArtistProfileLink>
                          </Typography>
                          <Chip label={`${artist.apFollowerCount} fans`} size="small" />
                        </Stack>
                        {artist.apCity && (
                          <Typography variant="body2" color="text.secondary">
                            {artist.apCity}
                          </Typography>
                        )}
                        {artist.apBio && (
                          <MarkdownText inline variant="body2" color="text.secondary" sx={{ '@media (max-width:899.95px)': { display: 'none' } }}>
                            {artist.apBio.length > 180 ? `${artist.apBio.slice(0, 180)}…` : artist.apBio}
                          </MarkdownText>
                        )}
                        <Stack direction="row" spacing={1} flexWrap="wrap">
                          {artist.apGenres
                            ?.split(',')
                            ?.map((genre) => (
                              <Chip key={genre.trim()} label={genre.trim()} size="small" variant="outlined" />
                            ))}
                        </Stack>
                        <Stack direction="row" spacing={1} useFlexGap flexWrap="wrap" mt={2}>
                          <Button
                            {...spotifyButtonProps}
                            variant="contained"
                            size="small"
                            startIcon={<PlayArrowIcon />}
                            disabled={!spotifyUrl}
                            onClick={(e) => e.stopPropagation()}
                          >
                            Spotify
                          </Button>
                          <Button
                            {...youtubeButtonProps}
                            variant="outlined"
                            size="small"
                            startIcon={<YouTubeIcon />}
                            disabled={!youtubeUrl}
                            onClick={(e) => e.stopPropagation()}
                          >
                            YouTube
                          </Button>
                          <Button
                            variant={isFollowing ? 'outlined' : 'contained'}
                            color={isFollowing ? 'inherit' : 'secondary'}
                            size="small"
                            onClick={(e) => {
                              e.stopPropagation();
                              handleFollowToggle(artist.apArtistId, isFollowing);
                            }}
                            disabled={followMutation.isPending || unfollowMutation.isPending || (hasAuthToken && (!isFan || !followsQuery.isSuccess || followsQuery.isFetching))}
                          >
                            {isFollowing ? 'Siguiendo' : 'Seguir'}
                          </Button>
                          {latestLink && (
                            <Button
                              variant="text"
                              size="small"
                              component="a"
                              href={latestLink}
                              target="_blank"
                              rel="noopener noreferrer"
                              onClick={(e) => e.stopPropagation()}
                            >
                              Último lanzamiento
                            </Button>
                          )}
                          {/* Most artists have no club yet, and the catalog does not say which do:
                              link only to clubs known to exist (those of the artists this fan follows). */}
                          {clubArtistIds.has(artist.apArtistId) && (
                            <Button
                              variant="text"
                              size="small"
                              component={RouterLink}
                              to={`/fans/clubs/${artist.apArtistId}`}
                              startIcon={<GroupsIcon />}
                              onClick={(e) => e.stopPropagation()}
                            >
                              Club
                            </Button>
                          )}
                        </Stack>
                      </Box>
                      {featuredSources.length > 0 && (
                      <Box
                        sx={{
                          minWidth: { xs: '100%', md: 260 },
                          flexGrow: 1,
                          flexBasis: { xs: '100%', md: 280 },
                          maxWidth: '100%',
                        }}
                      >
                        <Stack spacing={1}>
                          <Stack direction="row" spacing={1}>
                            <Button
                              size="small"
                              variant={isFeaturedOpen ? 'outlined' : 'contained'}
                              onClick={(e) => {
                                e.stopPropagation();
                                setExpandedFeatured((prev) => {
                                  const next = new Set(prev);
                                  if (next.has(artist.apArtistId)) next.delete(artist.apArtistId);
                                  else next.add(artist.apArtistId);
                                  return next;
                                });
                              }}
                            >
                              {isFeaturedOpen ? 'Ocultar video' : 'Ver video destacado'}
                            </Button>
                            {hasPreview && !isFeaturedOpen && (
                              <Chip
                                icon={<VisibilityIcon />}
                                label="Vista previa"
                                color="secondary"
                                size="small"
                                clickable
                                onClick={(e) => {
                                  e.stopPropagation();
                                  setExpandedFeatured((prev) => new Set(prev).add(artist.apArtistId));
                                }}
                              />
                            )}
                          </Stack>
                          {!isFeaturedOpen && hasPreview && (
                            <Box
                              component="img"
                              src={displayHeroImage ?? undefined}
                              alt={`${artist.apDisplayName} preview`}
                              sx={{
                                width: '100%',
                                borderRadius: 2,
                                border: '1px solid',
                                borderColor: 'divider',
                                objectFit: 'cover',
                              }}
                              loading="lazy"
                            />
                          )}
                          {isFeaturedOpen && (
                            <Box onClick={(e) => e.stopPropagation()}>
                              <StreamingPlayer
                                title={`${artist.apDisplayName} — Destacado`}
                                artist={artist.apDisplayName}
                                posterUrl={displayHeroImage}
                                sources={featuredSources}
                                variant="compact"
                              />
                            </Box>
                          )}
                        </Stack>
                      </Box>
                    )}
                  </Stack>
                </CardContent>
              </Card>
            </Grid>
              );
                })}
              </Grid>
            )}
          />
        )}

        {!isHomeManagerView && !isLoading && hubShortcutSections}
      </Stack>
      </Box>
      <Dialog open={externalPlayback !== null} onClose={() => setExternalPlayback(null)} aria-labelledby="external-release-playback-title">
        <DialogTitle id="external-release-playback-title">{externalPlayback?.context === 'artist'
          ? `Perfil de ${externalPlayback.artist} en ${externalPlayback.provider}`
          : `Escuchar en ${externalPlayback?.provider ?? ''}`}</DialogTitle>
        <DialogContent>
          <Typography>{externalPlayback?.context === 'artist'
            ? 'Este enlace abre el perfil del artista; no identifica una pista de este lanzamiento.'
            : `${externalPlayback?.title ?? ''} · ${externalPlayback?.artist ?? ''}`}</Typography>
          <Typography variant="body2" color="text.secondary" sx={{ mt: 1 }}>
            La reproducción y sus controles estarán en la plataforma externa.
          </Typography>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setExternalPlayback(null)} sx={{ minHeight: 44 }}>Cerrar</Button>
          {externalPlayback && <Button component="a" href={externalPlayback.url} target="_blank" rel="noopener noreferrer" variant="contained"
            onClick={() => window.dispatchEvent(new CustomEvent(RADIO_TAKEOVER_EVENT))}
            onAuxClick={(event) => { if (event.button === 1) window.dispatchEvent(new CustomEvent(RADIO_TAKEOVER_EVENT)); }}
            aria-label={`Abrir en ${externalPlayback.provider} (nueva pestaña)`} sx={{ minHeight: 44 }}>Abrir en {externalPlayback.provider}</Button>}
        </DialogActions>
      </Dialog>
      <Dialog open={loginPromptOpen} onClose={() => setLoginPromptOpen(false)}>
        <DialogTitle>Inicia sesión para seguir artistas</DialogTitle>
        <DialogContent>
          <Typography variant="body2">
            Crea una cuenta o inicia sesión para guardar tus artistas favoritos y recibir sus lanzamientos.
          </Typography>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setLoginPromptOpen(false)}>Cerrar</Button>
          <Button
            variant="contained"
            onClick={() => {
              setLoginPromptOpen(false);
              const artist = artists.find((candidate) => candidate.apArtistId === pendingFollowArtistId);
              const profilePath = artist ? buildArtistPublicPath(artist.apArtistId, artist.apSlug) : null;
              navigate(buildArtistFollowAuthPath(profilePath, artist?.apArtistId ?? null));
            }}
          >
            Ir a login
          </Button>
        </DialogActions>
      </Dialog>
      <Snackbar
        open={Boolean(fanRoleToast)}
        autoHideDuration={3000}
        onClose={() => setFanRoleToast(null)}
        message={fanRoleToast ?? ''}
        anchorOrigin={{ vertical: 'bottom', horizontal: 'center' }}
      />
      <Snackbar
        open={Boolean(artistToast)}
        autoHideDuration={3200}
        onClose={() => setArtistToast(null)}
        message={artistToast ?? ''}
        anchorOrigin={{ vertical: 'bottom', horizontal: 'center' }}
      />
      <Snackbar
        open={Boolean(releaseUploadToast)}
        autoHideDuration={3200}
        onClose={() => setReleaseUploadToast(null)}
        message={releaseUploadToast ?? ''}
        anchorOrigin={{ vertical: 'bottom', horizontal: 'center' }}
      />
    </>
  );
}
