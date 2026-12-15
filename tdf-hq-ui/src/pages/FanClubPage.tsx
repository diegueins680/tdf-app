import ArtistProfileLink from '../components/ArtistProfileLink';
import UserProfileLink from '../components/UserProfileLink';
import MarkdownText from '../components/MarkdownText';
import { PublicationAnchor, usePublicationSelection } from '../features/interactions/PublicationSelection';
import { createElement, useEffect, useMemo, useRef } from 'react';
import { useParams, useLocation, Link as RouterLink } from 'react-router-dom';
import { useQuery, useMutation, useQueryClient } from '@tanstack/react-query';
import {
  Alert, Box, Button, Card, CardContent, Chip, Dialog, DialogActions, DialogContent, DialogTitle,
  Divider, Grid, IconButton, Stack, Tab, Tabs, TextField, Typography,
  Avatar, Tooltip, ImageList, ImageListItem, ToggleButton, ToggleButtonGroup,
} from '@mui/material';
import type { ChipProps } from '@mui/material';
import {
  PushPinOutlined as PushPinOutlinedIcon,
  VisibilityOff as VisibilityOffIcon,
  DeleteOutline as DeleteOutlineIcon,
  HowToVote as HowToVoteIcon,
  CalendarMonth as CalendarMonthIcon,
  Forum as ForumIcon,
  Groups as GroupsIcon,
  Add as AddIcon,
  PhotoLibrary as PhotoLibraryIcon,
  Report as ReportIcon,
  Person as PersonIcon,
  LockOutlined as LockOutlinedIcon,
  MailOutline as MailIcon,
  Whatshot as WhatshotIcon,
  TrendingUp as TrendingUpIcon,
  FiberNew as FiberNewIcon,
} from '@mui/icons-material';
import PageShell, { EmptyState, SkeletonCards } from '../components/PageShell';
import LazyPaginatedList from '../components/LazyPaginatedList';
import ConfirmDialog from '../components/ConfirmDialog';
import { InteractionPanel } from '../features/interactions/InteractionPanel';
import { LegacyClubReactions } from '../features/fanclubs/LegacyClubReactions';
import { Fans } from '../api/fans';
import { useSession } from '../session/SessionContext';
import { buildLoginRedirectPath } from '../utils/loginRouting';
import { useDocumentTitle } from '../hooks/useDocumentTitle';
import GoogleDriveUploadWidget from '../components/GoogleDriveUploadWidget';
import { useLocalValue } from '../hooks/useLocalValue';
import { useOwnedTabDraft } from '../session/useOwnedTabDraft';
import { useTranslation } from 'react-i18next';
import { firstNonEmptyString } from '../utils/stringValues';
import type { FanClubPostDTO, FanClubEventDTO, FanClubElectionDTO, FanClubFeedItemDTO, FanClubMemoryDTO, FanClubInboxMessageDTO } from '../api/types';

const optionalImageSource = (value: string | null | undefined): string | undefined => {
  if (!value) return undefined;
  return value;
};

export default function FanClubPage() {
  const { artistId } = useParams();
  const artistIdNum = Number(firstNonEmptyString(artistId, '0'));
  const validArtistId = /^\d+$/.test(artistId ?? '') && Number.isSafeInteger(artistIdNum) && artistIdNum > 0;
  const { session } = useSession();
  const isAuthenticated = Boolean(session);
  const [tab, setTab] = useLocalValue(0);
  const location = useLocation();

  useEffect(() => {
    if (!isAuthenticated) return;
    const params = new URLSearchParams(location.search);
    if (params.has('post')) setTab(1);
    else if (params.has('memory')) setTab(2);
  }, [isAuthenticated, location.search, setTab]);

  const loginPath = useMemo(() => buildLoginRedirectPath(`${location.pathname}${location.search}${location.hash}`), [location]);

  const clubQuery = useQuery({
    queryKey: ['fan-club', validArtistId ? artistIdNum : 'invalid', isAuthenticated ? 'auth' : 'public'],
    queryFn: () => isAuthenticated ? Fans.getMyClub(artistIdNum) : Fans.getClub(artistIdNum),
    enabled: validArtistId,
  });

  const clubReady = validArtistId && Boolean(clubQuery.data);
  const clubErrorStatus = typeof clubQuery.error === 'object' && clubQuery.error !== null && 'status' in clubQuery.error
    ? clubQuery.error.status
    : undefined;
  const clubLoadFailed = validArtistId && !clubQuery.data && clubErrorStatus !== 404;
  const isArtistWithUnavailableClub = validArtistId && clubErrorStatus === 404 && session?.partyId === artistIdNum;

  const feedQuery = useQuery({
    queryKey: ['fan-club-feed', artistIdNum],
    queryFn: () => Fans.listClubFeed(artistIdNum),
    enabled: clubReady && tab === 0 && isAuthenticated,
  });

  const postsQuery = useQuery({
    queryKey: ['fan-club-posts', artistIdNum],
    queryFn: () => Fans.listClubPosts(artistIdNum),
    enabled: clubReady && tab === 1 && isAuthenticated,
  });

  const memoriesQuery = useQuery({
    queryKey: ['fan-club-memories', artistIdNum],
    queryFn: () => Fans.listClubMemories(artistIdNum),
    enabled: clubReady && tab === 2 && isAuthenticated,
  });

  const eventsQuery = useQuery({
    queryKey: ['fan-club-events', artistIdNum, isAuthenticated ? 'auth' : 'public'],
    queryFn: () => isAuthenticated ? Fans.listClubEvents(artistIdNum) : Fans.getClubEvents(artistIdNum),
    enabled: clubReady && tab === 3,
  });

  const electionsQuery = useQuery({
    queryKey: ['fan-club-elections', artistIdNum],
    queryFn: () => Fans.listClubElections(artistIdNum),
    enabled: clubReady && tab === 4 && isAuthenticated,
    refetchInterval: 30_000,
  });

  const club = clubQuery.data;
  useDocumentTitle(firstNonEmptyString(club?.fcName, 'Club de Fans'));
  // The API answers 404 to everyone when the artist has no club (or is not
  // listed): signing in would not change it, so say that instead of "no disponible".
  const artistHasNoClub = validArtistId && clubErrorStatus === 404;
  const isOfficer = club?.fcOfficers.some(o => o.fcoPartyId === session?.partyId) ?? false;
  const userRoles = session?.roles ?? [];
  const canManageClub = isOfficer || userRoles.some(r => ['admin', 'agency'].includes(r.toLowerCase()));

  const inboxQuery = useQuery({
    queryKey: ['fan-club-inbox', artistIdNum],
    queryFn: () => Fans.listClubInbox(artistIdNum),
    enabled: clubReady && isAuthenticated && canManageClub && tab === 5,
  });

  useEffect(() => {
    if (!isAuthenticated && club) {
      setTab((prev) => (3 > prev ? 3 : prev));
    }
  }, [isAuthenticated, club, setTab]);

  return (
    <PageShell
      title={firstNonEmptyString(club?.fcName, 'Club de Fans')}
      subtitle={club ? `${club.fcFollowerCount} seguidores` : undefined}
      loading={clubQuery.isLoading}
    >
      {clubQuery.isLoading ? (
        <SkeletonCards count={3} />
      ) : !club ? (
        <EmptyState
          icon={<GroupsIcon fontSize="large" />}
          title={clubLoadFailed ? 'No pudimos cargar el club' : artistHasNoClub ? 'Este artista todavía no tiene club de fans' : 'Club no disponible'}
          description={clubLoadFailed
            ? 'No pudimos comprobar su disponibilidad. Revisa tu conexión e inténtalo de nuevo.'
            : isArtistWithUnavailableClub
              ? 'Puedes publicar enlaces en tu perfil de artista mientras el club no esté disponible.'
              : validArtistId
              ? 'Mientras tanto puedes seguirlo desde su perfil público o explorar otros artistas en Comunidad.'
              : 'El enlace no identifica un club válido.'}
          actionLabel={clubLoadFailed ? 'Reintentar' : isArtistWithUnavailableClub ? 'Editar mi perfil de artista' : validArtistId ? 'Ver perfil del artista' : 'Volver a la comunidad'}
          actionHref={clubLoadFailed ? undefined : isArtistWithUnavailableClub ? '/mi-artista' : validArtistId ? `/artista/${artistIdNum}` : '/fans'}
          actionOnClick={clubLoadFailed ? () => { void clubQuery.refetch(); } : undefined}
        >
          {(clubErrorStatus === 401 || clubErrorStatus === 403) && (
            <Button component={RouterLink} to={loginPath}>Ingresar de nuevo</Button>
          )}
          {((clubLoadFailed && validArtistId) || isArtistWithUnavailableClub) && (
            <Button component={RouterLink} to={`/artista/${artistIdNum}`}>Ver perfil del artista</Button>
          )}
          {(clubLoadFailed || validArtistId) && (
            <Button component={RouterLink} to="/fans">Volver a la comunidad</Button>
          )}
        </EmptyState>
      ) : (
        <Stack spacing={3}>
          <Card>
            <CardContent>
              <Stack spacing={2}>
                {club.fcArtistImageUrl && (
                  <ArtistProfileLink partyId={club.fcArtistId} sx={{ display: 'block' }}>
                    <Box
                      component="img"
                      src={club.fcArtistImageUrl}
                      alt={club.fcName}
                      sx={{
                        width: '100%',
                        height: 280,
                        objectFit: 'cover',
                        borderRadius: 2,
                        mb: 1,
                      }}
                    />
                  </ArtistProfileLink>
                )}
                <Typography variant="h5" component="h2" fontWeight={600}>{club.fcName}</Typography>
                {club.fcDescription && (
                  <MarkdownText variant="body1" color="text.secondary">{club.fcDescription}</MarkdownText>
                )}
                <Divider />
                <Stack direction="row" justifyContent="space-between" alignItems="center">
                  <Typography variant="subtitle2" fontWeight={600}>Directiva</Typography>
                  {isAuthenticated && (
                    <Button
                      component={RouterLink}
                      to={`/fans/clubs/${artistIdNum}/members`}
                      size="small"
                      startIcon={<PersonIcon />}
                    >
                      Ver miembros
                    </Button>
                  )}
                </Stack>
                <Stack direction="row" spacing={2} flexWrap="wrap">
                  {club.fcOfficers.length === 0 && (
                    <Typography variant="body2" color="text.secondary">Aún no hay directiva electa.</Typography>
                  )}
                  {club.fcOfficers.map(o => (
                    <Chip
                      key={o.fcoPartyId}
                      avatar={<Avatar src={optionalImageSource(o.fcoAvatarUrl)} />}
                      label={`${o.fcoFanName} — ${o.fcoRole}`}
                      color="primary"
                      variant="outlined"
                      component={RouterLink}
                      to={`/perfil/${o.fcoPartyId}`}
                      clickable
                    />
                  ))}
                </Stack>
              </Stack>
            </CardContent>
          </Card>

          <Box sx={{ borderBottom: 1, borderColor: 'divider' }}>
            <Tabs value={tab} onChange={(_, value: unknown) => { if (typeof value === 'number') setTab(value); }}>
              <Tab icon={<ForumIcon />} label="Feed" />
              <Tab icon={<ForumIcon />} label="Foro" />
              <Tab icon={<PhotoLibraryIcon />} label="Recuerdos" />
              <Tab icon={<CalendarMonthIcon />} label="Calendario" />
              <Tab icon={<HowToVoteIcon />} label="Elecciones" />
              {canManageClub && <Tab icon={<MailIcon />} label="Mensajes" />}
            </Tabs>
          </Box>

          {tab === 0 && (isAuthenticated ? (
            <ClubFeed artistId={artistIdNum} feed={feedQuery.data ?? []} isOfficer={canManageClub} loading={feedQuery.isLoading} />
          ) : (
            <LoginPrompt loginPath={loginPath} />
          ))}
          {tab === 1 && (isAuthenticated ? (
            <ClubForum artistId={artistIdNum} posts={postsQuery.data ?? []} isOfficer={canManageClub} loading={postsQuery.isLoading} />
          ) : (
            <LoginPrompt loginPath={loginPath} />
          ))}
          {tab === 2 && (isAuthenticated ? (
            <ClubMemories artistId={artistIdNum} memories={memoriesQuery.data ?? []} isOfficer={canManageClub} loading={memoriesQuery.isLoading} />
          ) : (
            <LoginPrompt loginPath={loginPath} />
          ))}
          {tab === 3 && <ClubCalendar artistId={artistIdNum} events={eventsQuery.data ?? []} isOfficer={canManageClub} loading={eventsQuery.isLoading} />}
          {tab === 4 && (isAuthenticated ? (
            <ClubElections artistId={artistIdNum} elections={electionsQuery.data ?? []} />
          ) : (
            <LoginPrompt loginPath={loginPath} />
          ))}
          {tab === 5 && canManageClub && (
            <ClubInbox artistId={artistIdNum} messages={inboxQuery.data ?? []} loading={inboxQuery.isLoading} />
          )}
        </Stack>
      )}
    </PageShell>
  );
}

function LoginPrompt({ loginPath }: { loginPath: string }) {
  return (
    <EmptyState
      icon={<LockOutlinedIcon fontSize="large" />}
      title="Inicia sesión para continuar"
      description="Únete al club de fans para ver publicaciones, compartir recuerdos y participar en elecciones."
      actionLabel="Ingresar"
      actionHref={loginPath}
    />
  );
}

function ClubFeed({ artistId, feed, isOfficer, loading }: { artistId: number; feed: FanClubFeedItemDTO[]; isOfficer: boolean; loading: boolean }) {
  const qc = useQueryClient();
  const [sortMode, setSortMode] = useLocalValue('new');

  const sortedFeedQuery = useQuery({
    queryKey: ['fan-club-feed', artistId, sortMode],
    queryFn: () => Fans.listClubFeed(artistId, sortMode),
    enabled: artistId > 0 && sortMode !== 'new',
  });

  const displayFeed = sortMode === 'new' ? feed : (sortedFeedQuery.data ?? feed);

  const hideMut = useMutation({
    mutationFn: ({ itemId, kind, hide }: { itemId: number; kind: string; hide: boolean }) => {
      if (kind === 'post') {
        return hide ? Fans.hideClubPost(artistId, itemId) : Fans.unhideClubPost(artistId, itemId);
      } else {
        return hide ? Fans.hideClubMemory(artistId, itemId) : Fans.unhideClubMemory(artistId, itemId);
      }
    },
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['fan-club-feed', artistId] });
      void qc.invalidateQueries({ queryKey: ['fan-club-posts', artistId] });
      void qc.invalidateQueries({ queryKey: ['fan-club-memories', artistId] });
    },
  });

  if (loading) return <SkeletonCards count={3} />;

  const visibleItems = displayFeed.filter(item => !item.fcfIsHidden);

  return (
    <Stack spacing={2}>
      <ToggleButtonGroup
        value={sortMode}
        exclusive
        onChange={(_, value: unknown) => {
          if (value === 'new' || value === 'hot' || value === 'top') setSortMode(value);
        }}
        size="small"
      >
        <ToggleButton value="new"><FiberNewIcon sx={{ mr: 0.5 }} fontSize="small" />Nuevo</ToggleButton>
        <ToggleButton value="hot"><WhatshotIcon sx={{ mr: 0.5 }} fontSize="small" />Popular</ToggleButton>
        <ToggleButton value="top"><TrendingUpIcon sx={{ mr: 0.5 }} fontSize="small" />Top</ToggleButton>
      </ToggleButtonGroup>

      {visibleItems.length === 0 && (
        <EmptyState icon={<ForumIcon fontSize="large" />} title="Feed vacío" description="Sé el primero en publicar o compartir un recuerdo." />
      )}

      {visibleItems.length > 0 && (
        <LazyPaginatedList
          items={visibleItems}
          pagination={{ itemLabel: 'publicaciones', initialRowsPerPage: 10, resetKey: sortMode }}
          renderItems={(visibleFeedItems) => (
            <Stack spacing={2}>
              {visibleFeedItems.map(item => (
                <Card key={`${item.fcfKind}-${item.fcfId}`}>
                  <CardContent>
                    <Stack spacing={1}>
                      <Stack direction="row" spacing={1} alignItems="center">
                        <UserProfileLink partyId={item.fcfAuthorId}><Avatar src={optionalImageSource(item.fcfAvatarUrl)} alt={item.fcfAuthorName} sx={{ width: 32, height: 32 }} /><Typography variant="subtitle2">{item.fcfAuthorName}</Typography></UserProfileLink>
                        {item.fcfIsOfficer && <Chip size="small" label="Directiva" color="primary" />}
                        {item.fcfIsPinned && <Chip size="small" label="Fijado" color="primary" />}
                        <Chip size="small" label={item.fcfKind === 'memory' ? 'Recuerdo' : 'Post'} variant="outlined" />
                        <Box flexGrow={1} />
                        {isOfficer && (
                          <Tooltip title={item.fcfIsHidden ? 'Mostrar' : 'Ocultar'}>
                            <IconButton
                              size="small"
                              aria-label={item.fcfIsHidden ? 'Mostrar elemento del feed' : 'Ocultar elemento del feed'}
                              onClick={() => hideMut.mutate({ itemId: item.fcfId, kind: item.fcfKind, hide: !item.fcfIsHidden })}
                            >
                              <VisibilityOffIcon fontSize="small" />
                            </IconButton>
                          </Tooltip>
                        )}
                      </Stack>
                      {item.fcfTitle && <Typography variant="h6">{item.fcfTitle}</Typography>}
                      <MarkdownText variant="body1">{item.fcfContent}</MarkdownText>
                      {item.fcfMediaUrls.length > 0 && (
                        <ImageList cols={3} gap={8} sx={{ maxHeight: 300 }}>
                          {item.fcfMediaUrls.map((url, idx) => (
                            <ImageListItem key={idx}>
                              <img src={url} alt={`Media ${idx}`} loading="lazy" style={{ maxHeight: 150, objectFit: 'cover' }} />
                            </ImageListItem>
                          ))}
                        </ImageList>
                      )}
                      <InteractionPanel kind={item.fcfKind === 'post' ? 'club_post' : 'club_memory'} entityKey={String(item.fcfId)}
                        beforeActivation={<LegacyClubReactions artistId={artistId} item={item} />} />
                      <Typography variant="caption" color="text.secondary">
                        {new Date(item.fcfCreatedAt).toLocaleString()}
                      </Typography>
                    </Stack>
                  </CardContent>
                </Card>
              ))}
            </Stack>
          )}
        />
      )}
    </Stack>
  );
}

function ClubInbox({ artistId, messages, loading }: { artistId: number; messages: FanClubInboxMessageDTO[]; loading: boolean }) {
  const qc = useQueryClient();
  const [filterStatus, setFilterStatus] = useLocalValue('all');
  const [replyOpen, setReplyOpen] = useLocalValue(null as number | null);
  const [replyBody, setReplyBody] = useLocalValue('');
  const [detailOpen, setDetailOpen] = useLocalValue(null as number | null);

  const replyMut = useMutation({
    mutationFn: ({ messageId, body }: { messageId: number; body: string }) =>
      Fans.replyClubInboxMessage(artistId, messageId, { fcirReqBody: body }),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['fan-club-inbox', artistId] });
      setReplyOpen(null);
      setReplyBody('');
    },
  });

  const statusMut = useMutation({
    mutationFn: ({ messageId, status }: { messageId: number; status: string }) =>
      Fans.updateClubInboxStatus(artistId, messageId, { fcistReqStatus: status }),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['fan-club-inbox', artistId] });
    },
  });

  if (loading) return <SkeletonCards count={3} />;

  const filtered = filterStatus === 'all' ? messages : messages.filter(m => m.fcimStatus === filterStatus);
  const unreadCount = messages.filter(m => m.fcimStatus === 'unread').length;

  const statusColor = (status: string): ChipProps['color'] => {
    switch (status) {
      case 'unread': return 'error';
      case 'opened': return 'warning';
      case 'replied': return 'success';
      case 'archived': return 'default';
      default: return 'default';
    }
  };

  return (
    <Stack spacing={2}>
      <Stack direction="row" justifyContent="space-between" alignItems="center">
        <Stack direction="row" spacing={1}>
          <Chip label={`Todos (${messages.length})`} color={filterStatus === 'all' ? 'primary' : 'default'} onClick={() => setFilterStatus('all')} clickable />
          <Chip label={`Sin leer (${unreadCount})`} color={filterStatus === 'unread' ? 'error' : 'default'} onClick={() => setFilterStatus('unread')} clickable />
          <Chip label={`Abiertos`} color={filterStatus === 'opened' ? 'warning' : 'default'} onClick={() => setFilterStatus('opened')} clickable />
          <Chip label={`Respondidos`} color={filterStatus === 'replied' ? 'success' : 'default'} onClick={() => setFilterStatus('replied')} clickable />
          <Chip label={`Archivados`} color={filterStatus === 'archived' ? 'default' : 'default'} onClick={() => setFilterStatus('archived')} clickable />
        </Stack>
      </Stack>

      {filtered.length === 0 && (
        <EmptyState icon={<MailIcon fontSize="large" />} title="Sin mensajes" description="No hay mensajes en esta categoría." />
      )}

      {filtered.length > 0 && (
        <LazyPaginatedList
          items={filtered}
          pagination={{ itemLabel: 'mensajes', initialRowsPerPage: 10, resetKey: filterStatus }}
          renderItems={(visibleMessages) => (
            <Stack spacing={2}>
              {visibleMessages.map(msg => (
                <Card key={msg.fcimId}>
                  <CardContent>
                    <Stack spacing={1}>
                      <Stack direction="row" spacing={1} alignItems="center">
                        <UserProfileLink partyId={msg.fcimFanId}><Avatar src={optionalImageSource(msg.fcimFanAvatarUrl)} alt={msg.fcimFanName} sx={{ width: 32, height: 32 }} /><Typography variant="subtitle2">{msg.fcimFanName}</Typography></UserProfileLink>
                        <Chip size="small" label={msg.fcimStatus} color={statusColor(msg.fcimStatus)} />
                        <Box flexGrow={1} />
                        <Button size="small" variant="outlined" onClick={() => setDetailOpen(msg.fcimId)}>Ver</Button>
                        {msg.fcimStatus !== 'replied' && (
                          <Button size="small" variant="contained" onClick={() => { setReplyOpen(msg.fcimId); setReplyBody(''); }}>Responder</Button>
                        )}
                        {msg.fcimStatus !== 'archived' && (
                          <Button size="small" variant="text" onClick={() => statusMut.mutate({ messageId: msg.fcimId, status: 'archived' })}>Archivar</Button>
                        )}
                      </Stack>
                      {msg.fcimSubject && <Typography variant="h6">{msg.fcimSubject}</Typography>}
                      <MarkdownText variant="body2" color="text.secondary">
                        {msg.fcimBody.length > 200 ? `${msg.fcimBody.slice(0, 200)}…` : msg.fcimBody}
                      </MarkdownText>
                      <Typography variant="caption" color="text.secondary">
                        {new Date(msg.fcimCreatedAt).toLocaleString()}
                      </Typography>
                    </Stack>
                  </CardContent>
                </Card>
              ))}
            </Stack>
          )}
        />
      )}

      <Dialog open={detailOpen !== null} onClose={() => setDetailOpen(null)} fullWidth maxWidth="sm">
        <DialogTitle>Mensaje</DialogTitle>
        <DialogContent>
          {detailOpen !== null && (() => {
            const msg = messages.find(m => m.fcimId === detailOpen);
            if (!msg) return null;
            return (
              <Stack spacing={2} sx={{ mt: 1 }}>
                <Stack direction="row" spacing={1} alignItems="center">
                  <UserProfileLink partyId={msg.fcimFanId}><Avatar src={optionalImageSource(msg.fcimFanAvatarUrl)} alt={msg.fcimFanName} /><Typography variant="subtitle1">{msg.fcimFanName}</Typography></UserProfileLink>
                  <Chip size="small" label={msg.fcimStatus} color={statusColor(msg.fcimStatus)} />
                </Stack>
                {msg.fcimSubject && <Typography variant="h6">{msg.fcimSubject}</Typography>}
                <MarkdownText variant="body1">{msg.fcimBody}</MarkdownText>
                {msg.fcimReplyBody && (
                  <Card variant="outlined" sx={{ bgcolor: 'action.hover' }}>
                    <CardContent>
                      <Typography variant="subtitle2">Respuesta de <UserProfileLink partyId={msg.fcimOfficerId}>{firstNonEmptyString(msg.fcimOfficerName, 'Directiva')}</UserProfileLink></Typography>
                      <MarkdownText variant="body2">{msg.fcimReplyBody}</MarkdownText>
                    </CardContent>
                  </Card>
                )}
              </Stack>
            );
          })()}
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setDetailOpen(null)}>Cerrar</Button>
        </DialogActions>
      </Dialog>

      <Dialog open={replyOpen !== null} onClose={() => setReplyOpen(null)} fullWidth maxWidth="sm">
        <DialogTitle>Responder mensaje</DialogTitle>
        <DialogContent>
          <Stack spacing={2} sx={{ mt: 1 }}>
            <TextField label="Respuesta" value={replyBody} onChange={e => setReplyBody(e.target.value)} multiline rows={4} fullWidth />
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setReplyOpen(null)}>Cancelar</Button>
          <Button variant="contained" disabled={!replyBody.trim() || replyMut.isPending} onClick={() => replyOpen !== null && replyMut.mutate({ messageId: replyOpen, body: replyBody })}>
            Enviar respuesta
          </Button>
        </DialogActions>
      </Dialog>
    </Stack>
  );
}

function ClubForum({ artistId, posts, isOfficer, loading }: { artistId: number; posts: FanClubPostDTO[]; isOfficer: boolean; loading: boolean }) {
  const qc = useQueryClient();
  const { session, loading: recoveryLoading } = useSession();
  const { i18n } = useTranslation();
  const composer = useOwnedTabDraft({ open: false, title: '', content: '', postMediaUrls: [] as string[] }, {
    ownerId: recoveryLoading ? null : session?.partyId ?? null, scope: `fan-club:${artistId}:post`,
    parse: (value) => {
      if (!value || typeof value !== 'object') return undefined;
      const data = value as Record<string, unknown>;
      if (typeof data['open'] !== 'boolean' || typeof data['title'] !== 'string' || typeof data['content'] !== 'string'
        || !Array.isArray(data['postMediaUrls']) || data['postMediaUrls'].some((url: unknown) => typeof url !== 'string')) return undefined;
      return { open: data['open'], title: data['title'], content: data['content'], postMediaUrls: data['postMediaUrls'] as string[] };
    },
  });
  const [open, setOpen] = composer.field('open');
  const [title, setTitle] = composer.field('title');
  const [content, setContent] = composer.field('content');
  const [postMediaUrls, setPostMediaUrls] = composer.field('postMediaUrls');

  const latestComposer = useRef(composer);
  latestComposer.current = composer;
  const createPost = useMutation({
    mutationFn: ({ draft, owns }: { draft: typeof composer.value; owns: () => boolean }) => {
      if (!owns()) throw new Error('La sesión cambió. Revisa tu publicación antes de reintentar.');
      return Fans.createClubPost(artistId, { fcpReqTitle: draft.title || null, fcpReqContent: draft.content, fcpReqParentId: null, fcpReqMediaUrls: draft.postMediaUrls });
    },
    onSuccess: (_response, { draft, owns }) => {
      if (!owns()) return;
      void qc.invalidateQueries({ queryKey: ['fan-club-posts', artistId] });
      void qc.invalidateQueries({ queryKey: ['fan-club-feed', artistId] });
      if (JSON.stringify(latestComposer.current.value) === JSON.stringify(draft)) latestComposer.current.discard();
    },
  });

  const pinMut = useMutation({
    mutationFn: ({ postId, pin }: { postId: number; pin: boolean }) =>
      pin ? Fans.pinClubPost(artistId, postId) : Fans.unpinClubPost(artistId, postId),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['fan-club-posts', artistId] });
    },
  });

  const hideMut = useMutation({
    mutationFn: ({ postId, hide }: { postId: number; hide: boolean }) =>
      hide ? Fans.hideClubPost(artistId, postId) : Fans.unhideClubPost(artistId, postId),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['fan-club-posts', artistId] });
      void qc.invalidateQueries({ queryKey: ['fan-club-feed', artistId] });
    },
  });

  const visiblePosts = posts.filter(p => !p.fcpIsHidden);
  const selection = usePublicationSelection('post', visiblePosts.map((item) => item.fcpId), loading);

  if (loading) return <SkeletonCards count={3} />;

  return (
    <Stack spacing={2}>
      {selection.notice}
      <Stack direction="row" justifyContent="flex-end">
        <Button variant="contained" startIcon={<AddIcon />} onClick={() => setOpen(true)}>
          Nuevo post
        </Button>
      </Stack>

      {visiblePosts.length === 0 && (
        <EmptyState icon={<ForumIcon fontSize="large" />} title="Foro vacío" description="Sé el primero en publicar." />
      )}

      {visiblePosts.length > 0 && (
        <LazyPaginatedList
          items={visiblePosts}
          pagination={{ itemLabel: 'posts', initialRowsPerPage: 10, selectedIndex: selection.index, resetKey: selection.requested }}
          renderItems={(visibleForumPosts) => (
            <Stack spacing={2}>
              {visibleForumPosts.map(post => (
                <Card component={PublicationAnchor} selected={selection.requested === String(post.fcpId)} key={post.fcpId} sx={{ opacity: post.fcpIsHidden ? 0.5 : 1 }}>
                  <CardContent>
                    <Stack spacing={1}>
                      <Stack direction="row" spacing={1} alignItems="center">
                        <UserProfileLink partyId={post.fcpAuthorId}><Avatar src={optionalImageSource(post.fcpAvatarUrl)} alt={post.fcpAuthorName} sx={{ width: 32, height: 32 }} /><Typography variant="subtitle2">{post.fcpAuthorName}</Typography></UserProfileLink>
                        {post.fcpIsPinned && <Chip size="small" label="Fijado" color="primary" />}
                        <Box flexGrow={1} />
                        {isOfficer && (
                          <>
                            <Tooltip title={post.fcpIsPinned ? 'Desfijar' : 'Fijar'}>
                              <IconButton
                                size="small"
                                aria-label={post.fcpIsPinned ? 'Desfijar post' : 'Fijar post'}
                                onClick={() => pinMut.mutate({ postId: post.fcpId, pin: !post.fcpIsPinned })}
                              >
                                {createElement(PushPinOutlinedIcon, { fontSize: 'small' })}
                              </IconButton>
                            </Tooltip>
                            <Tooltip title={post.fcpIsHidden ? 'Mostrar' : 'Ocultar'}>
                              <IconButton
                                size="small"
                                aria-label={post.fcpIsHidden ? 'Mostrar post' : 'Ocultar post'}
                                onClick={() => hideMut.mutate({ postId: post.fcpId, hide: !post.fcpIsHidden })}
                              >
                                {createElement(VisibilityOffIcon, { fontSize: 'small' })}
                              </IconButton>
                            </Tooltip>
                          </>
                        )}
                      </Stack>
                      {post.fcpTitle && <Typography variant="h6">{post.fcpTitle}</Typography>}
                      <MarkdownText variant="body1">{post.fcpContent}</MarkdownText>
                      <InteractionPanel kind="club_post" entityKey={String(post.fcpId)} />
                      {post.fcpMediaUrls.length > 0 && (
                        <ImageList cols={3} gap={8} sx={{ maxHeight: 300 }}>
                          {post.fcpMediaUrls.map((url, idx) => (
                            <ImageListItem key={idx}>
                              <img src={url} alt={`Media ${idx}`} loading="lazy" style={{ maxHeight: 150, objectFit: 'cover' }} />
                            </ImageListItem>
                          ))}
                        </ImageList>
                      )}
                      <Typography variant="caption" color="text.secondary">
                        {new Date(post.fcpCreatedAt).toLocaleString()}
                      </Typography>
                    </Stack>
                  </CardContent>
                </Card>
              ))}
            </Stack>
          )}
        />
      )}

      <Dialog open={open} onClose={() => { setOpen(false); setPostMediaUrls([]); }} fullWidth maxWidth="sm">
        <DialogTitle>Nuevo post</DialogTitle>
        <DialogContent>
          <Stack spacing={2} sx={{ mt: 1 }}>
            <TextField label="Título (opcional)" value={title} onChange={e => setTitle(e.target.value)} fullWidth />
            {composer.restored && <Alert severity="info">{i18n.language.startsWith('en') ? 'We restored your unsaved post from this tab.' : 'Recuperamos la publicación sin guardar de esta pestaña.'}</Alert>}
            <TextField label="Contenido" value={content} onChange={e => setContent(e.target.value)} multiline rows={4} fullWidth />
            <GoogleDriveUploadWidget
              recoveryScope={`club-post:${artistId}`}
              formRecoveryAvailable={composer.persistenceAvailable}
              label="Adjuntar fotos, audio o video"
              visibility="public"
              helperText="Elige dónde guardar tus archivos. Se insertarán como enlaces en el post."
              accept="image/*,audio/*,video/*"
              multiple
              dense
              onComplete={(files) => {
                const urls = files.map(f => f.publicUrl ?? f.webContentLink ?? f.webViewLink ?? '').filter(Boolean);
                setPostMediaUrls(prev => [...new Set([...prev, ...urls])]);
              }}
            />
            {postMediaUrls.length > 0 && (
              <Stack direction="row" spacing={1} flexWrap="wrap">
                {postMediaUrls.map((url, idx) => (
                  <Chip key={idx} label={url.slice(0, 40) + (url.length > 40 ? '…' : '')} size="small" onDelete={() => setPostMediaUrls(prev => prev.filter((_, i) => i !== idx))} />
                ))}
              </Stack>
            )}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => { setOpen(false); setPostMediaUrls([]); }}>Cancelar</Button>
          <Button variant="contained" onClick={() => createPost.mutate({ draft: composer.value, owns: composer.isCurrentOwner })} disabled={!content.trim() || createPost.isPending}>
            Publicar
          </Button>
        </DialogActions>
      </Dialog>
    </Stack>
  );
}

function ClubMemories({ artistId, memories, isOfficer, loading }: { artistId: number; memories: FanClubMemoryDTO[]; isOfficer: boolean; loading: boolean }) {
  const membersQuery = useQuery({
    queryKey: ['fan-club-member-profiles', artistId],
    queryFn: () => Fans.listClubMemberProfiles(artistId),
    enabled: artistId > 0,
  });
  const qc = useQueryClient();
  const [open, setOpen] = useLocalValue(false);
  const [title, setTitle] = useLocalValue('');
  const [description, setDescription] = useLocalValue('');
  const [mediaUrls, setMediaUrls] = useLocalValue('');
  const [reportOpen, setReportOpen] = useLocalValue(null as number | null);
  const [reportReason, setReportReason] = useLocalValue('');
  const [pendingDelete, setPendingDelete] = useLocalValue(null as { id: number; title: string } | null);

  const createMemory = useMutation({
    mutationFn: () => Fans.createClubMemory(artistId, {
      fcmReqTitle: title,
      fcmReqDescription: description || null,
      fcmReqMediaUrls: mediaUrls.split('\n').filter(u => u.trim()),
    }),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['fan-club-memories', artistId] });
      void qc.invalidateQueries({ queryKey: ['fan-club-feed', artistId] });
      setOpen(false);
      setTitle('');
      setDescription('');
      setMediaUrls('');
    },
  });

  const hideMut = useMutation({
    mutationFn: ({ memoryId, hide }: { memoryId: number; hide: boolean }) =>
      hide ? Fans.hideClubMemory(artistId, memoryId) : Fans.unhideClubMemory(artistId, memoryId),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['fan-club-memories', artistId] });
      void qc.invalidateQueries({ queryKey: ['fan-club-feed', artistId] });
    },
  });

  const deleteMut = useMutation({
    mutationFn: (memoryId: number) => Fans.deleteClubMemory(artistId, memoryId),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['fan-club-memories', artistId] });
      void qc.invalidateQueries({ queryKey: ['fan-club-feed', artistId] });
    },
    onSettled: () => setPendingDelete(null),
  });

  const reportMut = useMutation({
    mutationFn: ({ memoryId, reason }: { memoryId: number; reason: string }) =>
      Fans.reportClubMemory(artistId, memoryId, { fcmrReqReason: reason }),
    onSuccess: () => {
      setReportOpen(null);
      setReportReason('');
    },
  });

  const visibleMemories = memories.filter(m => !m.fcmIsHidden && !m.fcmIsDeleted);
  const selection = usePublicationSelection('memory', visibleMemories.map((item) => item.fcmId), loading);

  if (loading) return <SkeletonCards count={3} />;

  return (
    <Stack spacing={2}>
      {selection.notice}
      <Stack direction="row" justifyContent="flex-end">
        <Button variant="contained" startIcon={<AddIcon />} onClick={() => setOpen(true)}>
          Nuevo recuerdo
        </Button>
      </Stack>

      {visibleMemories.length === 0 && (
        <EmptyState icon={<PhotoLibraryIcon fontSize="large" />} title="Sin recuerdos" description="Comparte fotos o videos de conciertos y momentos con el artista." />
      )}

      {visibleMemories.length > 0 && (
        <LazyPaginatedList
          items={visibleMemories}
          pagination={{ itemLabel: 'recuerdos', initialRowsPerPage: 10, selectedIndex: selection.index, resetKey: selection.requested }}
          renderItems={(visibleClubMemories) => (
            <Stack spacing={2}>
              {visibleClubMemories.map(memory => (
                <Card component={PublicationAnchor} selected={selection.requested === String(memory.fcmId)} key={memory.fcmId}>
                  <CardContent>
                    <Stack spacing={1}>
                      <Stack direction="row" spacing={1} alignItems="center">
                        <UserProfileLink partyId={membersQuery.data?.find((member) => member.fcmpId === memory.fcmMemberProfileId)?.fcmpPartyId}><Avatar src={optionalImageSource(memory.fcmMemberAvatarUrl)} alt={memory.fcmMemberName} sx={{ width: 32, height: 32 }} /><Typography variant="subtitle2">{memory.fcmMemberName}</Typography></UserProfileLink>
                        <Box flexGrow={1} />
                        {isOfficer && (
                          <>
                            <Tooltip title={memory.fcmIsHidden ? 'Mostrar' : 'Ocultar'}>
                              <IconButton
                                size="small"
                                aria-label={memory.fcmIsHidden ? 'Mostrar recuerdo' : 'Ocultar recuerdo'}
                                onClick={() => hideMut.mutate({ memoryId: memory.fcmId, hide: !memory.fcmIsHidden })}
                              >
                                {createElement(VisibilityOffIcon, { fontSize: 'small' })}
                              </IconButton>
                            </Tooltip>
                            <Tooltip title="Eliminar">
                              <IconButton
                                size="small"
                                aria-label="Eliminar recuerdo"
                                onClick={() => setPendingDelete({ id: memory.fcmId, title: memory.fcmTitle })}
                              >
                                {createElement(DeleteOutlineIcon, { fontSize: 'small' })}
                              </IconButton>
                            </Tooltip>
                          </>
                        )}
                        <Tooltip title="Reportar">
                          <IconButton
                            size="small"
                            aria-label="Reportar recuerdo"
                            onClick={() => setReportOpen(memory.fcmId)}
                          >
                            <ReportIcon fontSize="small" />
                          </IconButton>
                        </Tooltip>
                      </Stack>
                      <Typography variant="h6">{memory.fcmTitle}</Typography>
                      <InteractionPanel kind="club_memory" entityKey={String(memory.fcmId)} />
                      {memory.fcmDescription && <MarkdownText variant="body1">{memory.fcmDescription}</MarkdownText>}
                      {memory.fcmMediaUrls.length > 0 && (
                        <ImageList cols={3} gap={8} sx={{ maxHeight: 300 }}>
                          {memory.fcmMediaUrls.map((url, idx) => (
                            <ImageListItem key={idx}>
                              <img src={url} alt={`Memory ${idx}`} loading="lazy" style={{ maxHeight: 150, objectFit: 'cover' }} />
                            </ImageListItem>
                          ))}
                        </ImageList>
                      )}
                      <Typography variant="caption" color="text.secondary">
                        {new Date(memory.fcmCreatedAt).toLocaleString()}
                      </Typography>
                    </Stack>
                  </CardContent>
                </Card>
              ))}
            </Stack>
          )}
        />
      )}

      <ConfirmDialog
        open={pendingDelete !== null}
        onClose={() => setPendingDelete(null)}
        onConfirm={() => { if (pendingDelete) deleteMut.mutate(pendingDelete.id); }}
        title="Eliminar recuerdo"
        description={`Se eliminará «${pendingDelete?.title ?? ''}» del club. No se puede deshacer.`}
        confirmLabel="Eliminar recuerdo"
        severity="danger"
        confirming={deleteMut.isPending}
      />

      <Dialog open={open} onClose={() => setOpen(false)} fullWidth maxWidth="sm">
        <DialogTitle>Nuevo recuerdo</DialogTitle>
        <DialogContent>
          <Stack spacing={2} sx={{ mt: 1 }}>
            <TextField label="Título" value={title} onChange={e => setTitle(e.target.value)} fullWidth required />
            <TextField label="Descripción" value={description} onChange={e => setDescription(e.target.value)} multiline rows={3} fullWidth />
            <TextField
              label="URLs de fotos/videos (una por línea)"
              value={mediaUrls}
              onChange={e => setMediaUrls(e.target.value)}
              multiline
              rows={4}
              fullWidth
              placeholder="https://example.com/photo1.jpg&#10;https://example.com/photo2.jpg"
            />
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setOpen(false)}>Cancelar</Button>
          <Button variant="contained" onClick={() => createMemory.mutate()} disabled={!title.trim() || createMemory.isPending}>
            Publicar
          </Button>
        </DialogActions>
      </Dialog>

      <Dialog open={reportOpen !== null} onClose={() => setReportOpen(null)} fullWidth maxWidth="sm">
        <DialogTitle>Reportar recuerdo</DialogTitle>
        <DialogContent>
          <Stack spacing={2} sx={{ mt: 1 }}>
            <TextField
              label="Motivo del reporte"
              value={reportReason}
              onChange={e => setReportReason(e.target.value)}
              multiline
              rows={3}
              fullWidth
              required
            />
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setReportOpen(null)}>Cancelar</Button>
          <Button
            variant="contained"
            onClick={() => reportOpen !== null && reportMut.mutate({ memoryId: reportOpen, reason: reportReason })}
            disabled={!reportReason.trim() || reportMut.isPending}
          >
            Reportar
          </Button>
        </DialogActions>
      </Dialog>
    </Stack>
  );
}

function ClubCalendar({ artistId, events, isOfficer, loading }: { artistId: number; events: FanClubEventDTO[]; isOfficer: boolean; loading: boolean }) {
  const qc = useQueryClient();
  const [open, setOpen] = useLocalValue(false);
  const [form, setForm] = useLocalValue({ title: '', description: '', startsAt: '', endsAt: '', location: '' });

  const createEvent = useMutation({
    mutationFn: () => Fans.createClubEvent(artistId, {
      fcevTitle: form.title,
      fcevDescription: form.description || null,
      fcevStartsAt: form.startsAt || null,
      fcevEndsAt: form.endsAt || null,
      fcevLocation: form.location || null,
    }),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['fan-club-events', artistId] });
      setOpen(false);
      setForm({ title: '', description: '', startsAt: '', endsAt: '', location: '' });
    },
  });

  if (loading) return <SkeletonCards count={3} />;

  return (
    <Stack spacing={2}>
      {isOfficer && (
        <Stack direction="row" justifyContent="flex-end">
          <Button variant="contained" startIcon={<AddIcon />} onClick={() => setOpen(true)}>
            Crear evento
          </Button>
        </Stack>
      )}

      {events.length === 0 && (
        <EmptyState icon={<CalendarMonthIcon fontSize="large" />} title="Sin eventos" description="No hay eventos programados aún." />
      )}

      {events.length > 0 && (
        <LazyPaginatedList
          items={events}
          pagination={{ itemLabel: 'eventos', initialRowsPerPage: 6 }}
          renderItems={(visibleEvents) => (
            <Grid container spacing={2}>
              {visibleEvents.map(ev => (
                <Grid item xs={12} md={6} key={ev.fceId}>
                  <Card>
                    <CardContent>
                      <Stack spacing={1}>
                        <Stack direction="row" spacing={1} alignItems="center">
                          <Typography variant="h6">{ev.fceTitle}</Typography>
                          {ev.fceIsArtistConcert && <Chip size="small" label="Concierto" color="secondary" />}
                        </Stack>
                        {ev.fceDescription && <MarkdownText variant="body2" color="text.secondary">{ev.fceDescription}</MarkdownText>}
                        {ev.fceStartsAt && (
                          <Typography variant="body2">
                            📅 {new Date(ev.fceStartsAt).toLocaleString()}
                            {ev.fceEndsAt && ` — ${new Date(ev.fceEndsAt).toLocaleString()}`}
                          </Typography>
                        )}
                        {ev.fceLocation && <Typography variant="body2">📍 {ev.fceLocation}</Typography>}
                      </Stack>
                    </CardContent>
                  </Card>
                </Grid>
              ))}
            </Grid>
          )}
        />
      )}

      <Dialog open={open} onClose={() => setOpen(false)} fullWidth maxWidth="sm">
        <DialogTitle>Crear evento</DialogTitle>
        <DialogContent>
          <Stack spacing={2} sx={{ mt: 1 }}>
            <TextField label="Título" value={form.title} onChange={e => setForm(f => ({ ...f, title: e.target.value }))} fullWidth required />
            <TextField label="Descripción" value={form.description} onChange={e => setForm(f => ({ ...f, description: e.target.value }))} multiline rows={2} fullWidth />
            <TextField label="Inicio" type="datetime-local" value={form.startsAt} onChange={e => setForm(f => ({ ...f, startsAt: e.target.value }))} fullWidth InputLabelProps={{ shrink: true }} />
            <TextField label="Fin" type="datetime-local" value={form.endsAt} onChange={e => setForm(f => ({ ...f, endsAt: e.target.value }))} fullWidth InputLabelProps={{ shrink: true }} />
            <TextField label="Ubicación" value={form.location} onChange={e => setForm(f => ({ ...f, location: e.target.value }))} fullWidth />
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setOpen(false)}>Cancelar</Button>
          <Button variant="contained" onClick={() => createEvent.mutate()} disabled={!form.title.trim() || createEvent.isPending}>
            Crear
          </Button>
        </DialogActions>
      </Dialog>
    </Stack>
  );
}

function ClubElections({ artistId, elections }: { artistId: number; elections: FanClubElectionDTO[] }) {
  const qc = useQueryClient();
  const [open, setOpen] = useLocalValue(false);
  const [form, setForm] = useLocalValue({ year: new Date().getFullYear(), candidacyStartsAt: '', candidacyEndsAt: '', votingStartsAt: '', votingEndsAt: '' });
  const [voteOpen, setVoteOpen] = useLocalValue(null as number | null);
  const [selectedCands, setSelectedCands] = useLocalValue([] as number[]);

  const createElection = useMutation({
    mutationFn: () => Fans.createClubElection(artistId, {
      fcelYear: form.year,
      fcelCandidacyStartsAt: form.candidacyStartsAt ? new Date(form.candidacyStartsAt).toISOString() : null,
      fcelCandidacyEndsAt: form.candidacyEndsAt ? new Date(form.candidacyEndsAt).toISOString() : null,
      fcelVotingStartsAt: form.votingStartsAt ? new Date(form.votingStartsAt).toISOString() : null,
      fcelVotingEndsAt: form.votingEndsAt ? new Date(form.votingEndsAt).toISOString() : null,
    }),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['fan-club-elections', artistId] });
      setOpen(false);
    },
  });

  const castVote = useMutation({
    mutationFn: (electionId: number) => Fans.castVote(artistId, electionId, { fcvCandidacyIds: selectedCands }),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['fan-club-elections', artistId] });
      setVoteOpen(null);
      setSelectedCands([]);
    },
  });

  return (
    <Stack spacing={3}>
      <Stack direction="row" justifyContent="flex-end">
        <Button variant="contained" startIcon={<AddIcon />} onClick={() => setOpen(true)}>
          Nueva elección
        </Button>
      </Stack>

      {elections.length === 0 && (
        <EmptyState icon={<HowToVoteIcon fontSize="large" />} title="Sin elecciones" description="Aún no hay elecciones programadas." />
      )}

      {elections.length > 0 && (
        <LazyPaginatedList
          items={elections}
          pagination={{ itemLabel: 'elecciones', initialRowsPerPage: 10 }}
          renderItems={(visibleElections) => (
            <Stack spacing={2}>
              {visibleElections.map(el => (
                <Card key={el.fceElectionId}>
                  <CardContent>
                    <Stack spacing={2}>
                      <Stack direction="row" justifyContent="space-between" alignItems="center">
                        <Typography variant="h6">Elección {el.fceYear}</Typography>
                        <Chip label={el.fceStatus} color="primary" variant="outlined" />
                      </Stack>
                      <Divider />
                      <Typography variant="subtitle2">Mis candidaturas</Typography>
                      {el.fceMyCandidacies.length === 0 ? (
                        <Typography variant="body2" color="text.secondary">No te has postulado.</Typography>
                      ) : (
                        <Stack direction="row" spacing={1} flexWrap="wrap">
                          {el.fceMyCandidacies.map(c => (
                            <Chip key={c.fccCandidacyId} label={`${c.fccRole} — ${c.fccFanName}`} />
                          ))}
                        </Stack>
                      )}
                      <Typography variant="subtitle2">Mis votos</Typography>
                      {el.fceMyVotes.length === 0 ? (
                        <Button size="small" variant="outlined" disabled={el.fceStatus !== 'VotingOpen'} onClick={() => { setVoteOpen(el.fceElectionId); setSelectedCands([]); }}>
                          Votar
                        </Button>
                      ) : (
                        <Stack direction="row" spacing={1} flexWrap="wrap">
                          {el.fceMyVotes.map(v => (
                            <Chip key={v.fcvCandidacyId} label={v.fcvRole} color="success" variant="outlined" />
                          ))}
                        </Stack>
                      )}
                    </Stack>
                  </CardContent>
                </Card>
              ))}
            </Stack>
          )}
        />
      )}

      <Dialog open={open} onClose={() => setOpen(false)} fullWidth maxWidth="sm">
        <DialogTitle>Nueva elección</DialogTitle>
        <DialogContent>
          <Stack spacing={2} sx={{ mt: 1 }}>
            <TextField label="Año" type="number" value={form.year} onChange={e => setForm(f => ({ ...f, year: parseInt(e.target.value) }))} fullWidth />
            <TextField required label="Inicio candidaturas" type="datetime-local" value={form.candidacyStartsAt} onChange={e => setForm(f => ({ ...f, candidacyStartsAt: e.target.value }))} fullWidth InputLabelProps={{ shrink: true }} />
            <TextField label="Fin candidaturas" type="datetime-local" value={form.candidacyEndsAt} onChange={e => setForm(f => ({ ...f, candidacyEndsAt: e.target.value }))} fullWidth InputLabelProps={{ shrink: true }} />
            <TextField required label="Inicio votación" type="datetime-local" value={form.votingStartsAt} onChange={e => setForm(f => ({ ...f, votingStartsAt: e.target.value }))} fullWidth InputLabelProps={{ shrink: true }} />
            <TextField label="Fin votación" type="datetime-local" value={form.votingEndsAt} onChange={e => setForm(f => ({ ...f, votingEndsAt: e.target.value }))} fullWidth InputLabelProps={{ shrink: true }} />
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setOpen(false)}>Cancelar</Button>
          <Button variant="contained" onClick={() => createElection.mutate()} disabled={createElection.isPending || !form.candidacyStartsAt || !form.votingStartsAt}>
            Crear
          </Button>
        </DialogActions>
      </Dialog>

      <Dialog open={voteOpen !== null} onClose={() => setVoteOpen(null)} fullWidth maxWidth="sm">
        <DialogTitle>Votar</DialogTitle>
        <DialogContent>
          <Stack spacing={2} sx={{ mt: 1 }}>
            {voteOpen !== null && elections.find(e => e.fceElectionId === voteOpen)?.fceMyCandidacies.length === 0 && (
              <Typography variant="body2" color="text.secondary">No hay candidatos disponibles para votar.</Typography>
            )}
            {voteOpen !== null && elections.find(e => e.fceElectionId === voteOpen)?.fceMyCandidacies.map(c => (
              <Card key={c.fccCandidacyId} variant="outlined" sx={{ borderColor: selectedCands.includes(c.fccCandidacyId) ? 'primary.main' : 'divider' }}>
                <CardContent>
                  <Stack direction="row" spacing={2} alignItems="center" justifyContent="space-between">
                    <UserProfileLink partyId={c.fccFanId}><Avatar src={optionalImageSource(c.fccAvatarUrl)} alt={c.fccFanName} /><Box><Typography variant="subtitle2">{c.fccFanName}</Typography><Typography variant="caption">{c.fccRole}</Typography></Box></UserProfileLink>
                    {/* A real toggle button: reachable by keyboard, and the choice is announced, not only coloured. */}
                    <Button
                      variant={selectedCands.includes(c.fccCandidacyId) ? 'contained' : 'outlined'}
                      aria-pressed={selectedCands.includes(c.fccCandidacyId)}
                      aria-label={`${selectedCands.includes(c.fccCandidacyId) ? 'Quitar voto a' : 'Elegir a'} ${c.fccFanName} (${c.fccRole})`}
                      onClick={() => {
                        setSelectedCands(prev => prev.includes(c.fccCandidacyId) ? prev.filter(id => id !== c.fccCandidacyId) : [...prev, c.fccCandidacyId]);
                      }}
                      sx={{ flexShrink: 0, minHeight: 44 }}
                    >
                      {selectedCands.includes(c.fccCandidacyId) ? 'Elegido' : 'Elegir'}
                    </Button>
                  </Stack>
                </CardContent>
              </Card>
            ))}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setVoteOpen(null)}>Cancelar</Button>
          <Button variant="contained" disabled={selectedCands.length === 0 || castVote.isPending} onClick={() => voteOpen !== null && castVote.mutate(voteOpen)}>
            Confirmar voto
          </Button>
        </DialogActions>
      </Dialog>
    </Stack>
  );
}
