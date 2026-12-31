import MusicNeighborhood from './MusicNeighborhood';
import { buildArtistPublicPath } from '../../utils/artistIdentity';
import UserProfileLink from '../../components/UserProfileLink';
import MarkdownText from '../../components/MarkdownText';
import { useState } from 'react';
import { useInfiniteQuery, useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Button, Card, Checkbox, FormControlLabel, Stack, Tab, Tabs, Typography } from '@mui/material';
import { Link } from 'react-router-dom';
import { SocialAPI } from '../../api/social';
import { NETWORK_SUGGESTION_REASON, suggestionReasonLabel } from './suggestionReason';
import { SocialV2, type SocialOperation, type SocialPreferenceChoice, type SocialRelationship } from '../../api/socialV2';
import { useSession } from '../../session/SessionContext';
import { isNotFoundError, retryUnlessNotFound } from '../../utils/notFoundError';

function RelationshipActions({ partyId, displayName, initial }: {
  partyId: number; displayName: string; initial: SocialRelationship;
}) {
  const { session } = useSession();
  const qc = useQueryClient();
  const root = ['social-v2', session?.partyId];
  const mutation = useMutation({
    mutationFn: (operation: SocialOperation) => {
      return SocialV2.command(partyId, operation, initial.revision, crypto.randomUUID());
    },
    // A successful block/mute can revoke cached eligibility. Drop visible cached
    // results while the authoritative queries reload.
    onSuccess: () => { void qc.resetQueries({ queryKey: root }); },
    onError: () => { void qc.invalidateQueries({ queryKey: root }); },
  });
  const data = initial;
  const action = (label: string, op: SocialOperation) => <Button size="small"
    disabled={!data || mutation.isPending} onClick={() => mutation.mutate(op)}
    aria-label={`${label}: ${displayName}`}>{label}</Button>;
  return <Stack spacing={1}>
    {mutation.isError && <Alert severity="error">
      No se pudo actualizar esta relación. Actualiza para comprobar su estado.
      <Button onClick={() => { void qc.invalidateQueries({ queryKey: root }); }}>Actualizar</Button>
    </Alert>}
    <Stack direction="row" flexWrap="wrap" gap={1}>
      {data?.blocked ? action('Desbloquear', 'unblock') : <>
        {data?.following ? action('Dejar de seguir', 'unfollow')
          : data?.followRequested ? action('Cancelar solicitud para seguir', 'unfollow')
          : action(data?.private ? 'Solicitar seguir' : 'Seguir', 'follow')}
        {data?.followRequestIncoming && <>
          {action('Aprobar seguidor', 'approve')}
          {action('Rechazar seguidor', 'reject')}
        </>}
        {data?.followedBy && action('Quitar seguidor', 'remove')}
        {data?.connected ? action('Desconectar', 'disconnect')
          : data?.incoming ? action('Aceptar conexión', 'accept')
          : data?.requested ? action('Cancelar solicitud', 'disconnect') : action('Conectar', 'request')}
        {action(data?.muted ? 'Dejar de silenciar' : 'Silenciar', data?.muted ? 'unmute' : 'mute')}
        {action('Bloquear', 'block')}
        {action(data?.dismissed ? 'Volver a recomendar' : 'No me interesa', data?.dismissed ? 'undismiss' : 'dismiss')}
      </>}
    </Stack>
  </Stack>;
}

// The owner's answer to one waiting request. The list reloads after either answer.
function FollowRequestActions({ partyId, displayName, revision }: {
  partyId: number; displayName: string; revision: number;
}) {
  const { session } = useSession();
  const qc = useQueryClient();
  const root = ['social-v2', session?.partyId];
  const answer = useMutation({
    mutationFn: (operation: SocialOperation) => SocialV2.command(partyId, operation, revision, crypto.randomUUID()),
    onSettled: () => { void qc.invalidateQueries({ queryKey: root }); },
  });
  return <Stack spacing={1}>
    {answer.isError && <Alert severity="error">No se pudo responder esta solicitud. Vuelve a intentarlo.</Alert>}
    <Stack direction="row" gap={1}>
      <Button size="small" variant="contained" disabled={answer.isPending} onClick={() => answer.mutate('approve')}
        aria-label={`Aprobar: ${displayName}`}>Aprobar</Button>
      <Button size="small" disabled={answer.isPending} onClick={() => answer.mutate('reject')}
        aria-label={`Rechazar: ${displayName}`}>Rechazar</Button>
    </Stack>
  </Stack>;
}

export default function SocialWorkspace() {
  const { session } = useSession();
  // Keyed parent remounts this component on account change; no prior account page state.
  const [tab, setTab] = useState(0);
  const qc = useQueryClient();
  const root = ['social-v2', session?.partyId];
  const enabled = Boolean(session?.partyId);
  const profile = useQuery({ queryKey: [...root, 'me'], queryFn: SocialV2.me, enabled });
  const feed = useInfiniteQuery({ queryKey: [...root, 'following'],
    queryFn: ({ pageParam }) => SocialV2.following(pageParam), initialPageParam: undefined as string | undefined,
    getNextPageParam: (last) => last.nextCursor ?? undefined, enabled: enabled && tab === 0 });
  // The map is offered only once the API answers for it.
  const map = useQuery({ queryKey: [...root, 'neighborhood-available'],
    queryFn: () => SocialV2.neighborhood('artist').then(() => true), enabled, retry: retryUnlessNotFound, staleTime: Infinity });
  const mapAvailable = !map.isPending && !isNotFoundError(map.error);
  const discover = useQuery({ queryKey: [...root, 'discover'], queryFn: SocialV2.discover,
    enabled: enabled && tab === 1 });
  const canRank = enabled && tab === 1 && discover.isSuccess && discover.data.personalized
    && discover.data.items.length > 0;
  const suggestions = useQuery({ queryKey: [...root, 'network-suggestions'],
    queryFn: SocialAPI.listNetworkSuggestions, enabled: canRank, retry: false });
  const ranked = canRank && suggestions.isSuccess
    ? suggestions.data.filter(item => item.sfReason === NETWORK_SUGGESTION_REASON) : [];
  const networkReasons = new Map(ranked.map((item, rank) => [item.sfPartyId, { rank, reason: suggestionReasonLabel(item) }]));
  // Only Discover can admit profiles. An unavailable ranking leaves its order intact.
  const people = (discover.data?.items ?? []).map(person => {
    const match = networkReasons.get(person.partyId);
    const reason = person.reason === 'shared_interests' ? 'Intereses musicales compartidos' : 'Perfil público de la comunidad';
    return { person, rank: match?.rank ?? ranked.length, reason: match?.reason ?? reason };
  }).sort((a, b) => a.rank - b.rank);
  const preferences = useMutation({
    mutationFn: (value: SocialPreferenceChoice) => {
      if (!profile.data) throw new Error('Perfil no disponible');
      return SocialV2.preferences(value, profile.data.revision);
    },
    onSettled: () => { void qc.invalidateQueries({ queryKey: root }); },
  });
  if (!enabled) return <Alert severity="info">Inicia sesión para ver tu comunidad.</Alert>;
  const posts = feed.isError ? [] : feed.data?.pages.flatMap((page) => page.items) ?? [];
  return <Stack spacing={3}>
    <Typography variant="h4" component="h1">Tu comunidad musical</Typography>
    <Typography>Encuentra personas con quienes crear, colaborar y compartir música.</Typography>
    {(profile.isError || preferences.isError) && <Alert severity="error">
      No pudimos cargar tu configuración. <Button onClick={() => { void profile.refetch(); }}>Reintentar</Button>
    </Alert>}
    {profile.data && !profile.isError && <Stack>
      <FormControlLabel label="Mostrar mi perfil en Descubrir" control={<Checkbox checked={profile.data.discoverable}
        disabled={preferences.isPending} onChange={(_, discoverable) => preferences.mutate({
          discoverable, personalized: profile.data.personalized })} />} />
      <FormControlLabel label="Personalizar con mis intereses y mi actividad" control={<Checkbox checked={profile.data.personalized}
        disabled={preferences.isPending} onChange={(_, personalized) => preferences.mutate({
          personalized, discoverable: profile.data.discoverable })} />} />
      {profile.data.private !== undefined && profile.data.privateAllowed !== false && <>
        <FormControlLabel label="Perfil privado" control={<Checkbox checked={profile.data.private}
          disabled={preferences.isPending} onChange={(_, value) => preferences.mutate({
            discoverable: profile.data.discoverable, personalized: profile.data.personalized, private: value })} />} />
        <Typography variant="body2" color="text.secondary">
          {profile.data.private
            ? 'Tú apruebas quién te sigue. Quien no te sigue solo ve tu nombre y tu foto. Si lo vuelves público, se aprueban las solicitudes pendientes.'
            : 'Tu perfil es público: cualquiera puede seguirte y ver tus publicaciones. Si lo vuelves privado, conservas a tus seguidores actuales.'}
        </Typography>
      </>}
      <Button component={Link} to="/fans">Editar mis intereses musicales</Button>
    </Stack>}
    {!profile.isError && (profile.data?.followRequests?.length ?? 0) > 0 && <Stack component="section"
      aria-labelledby="social-follow-requests-title" spacing={2}>
      <Typography id="social-follow-requests-title" variant="h6" component="h2">Solicitudes para seguirte</Typography>
      {profile.data?.followRequests?.map((person) => <Card key={person.partyId} sx={{ p: 2 }}>
        <UserProfileLink partyId={person.partyId}><Typography variant="h6" component="h3">{person.displayName}</Typography></UserProfileLink>
        <FollowRequestActions partyId={person.partyId} displayName={person.displayName} revision={person.revision} />
      </Card>)}
    </Stack>}
    <Tabs value={tab === 3 && !mapAvailable ? 0 : tab} onChange={(_, value: number) => setTab(value)} aria-label="Contenido social">
      <Tab id="social-following-tab" aria-controls="social-following-panel" label="Siguiendo" />
      <Tab id="social-discover-tab" aria-controls="social-discover-panel" label="Descubrir" />
      <Tab id="social-connections-tab" aria-controls="social-connections-panel" label="Conexiones" />
      {mapAvailable && <Tab label="Red 3D" />}
    </Tabs>
    {tab === 3 && session?.partyId && <MusicNeighborhood actor={Number(session.partyId)} />}
    {tab === 0 && <Stack role="tabpanel" id="social-following-panel" aria-labelledby="social-following-tab" spacing={2}>
      <Typography>Publicaciones de los clubes y personas que sigues, de más recientes a más antiguas.</Typography>
      <Button onClick={() => { qc.removeQueries({ queryKey: [...root, 'following'] }); void feed.refetch(); }}>Actualizar publicaciones</Button>
      {feed.isPending && <Typography role="status">Cargando publicaciones…</Typography>}
      {feed.isError && <Alert severity="error">No pudimos cargar las publicaciones. <Button onClick={() => { void feed.refetch(); }}>Reintentar</Button></Alert>}
      {!feed.isPending && !feed.isError && posts.length === 0 && <Typography>Sigue artistas o descubre personas para empezar.</Typography>}
      {posts.map((post) => <Card key={post.postId} component="article" sx={{ p: 2 }}>
        <Typography variant="h6">{post.title ?? <UserProfileLink partyId={post.authorId}>{post.authorName}</UserProfileLink>}</Typography>
        <Typography component="time" dateTime={post.publishedAt} variant="caption">
          {new Date(post.publishedAt).toLocaleString('es-EC')}
        </Typography>
        <UserProfileLink partyId={post.authorId}><Typography>{post.authorName}</Typography></UserProfileLink><MarkdownText>{post.content}</MarkdownText>
        <Button component={Link} to={buildArtistPublicPath(post.artistId) ?? '/fans'}>Ver artista</Button>
      </Card>)}
      {feed.hasNextPage && <Button disabled={feed.isFetchingNextPage} onClick={() => { void feed.fetchNextPage(); }}>Ver más</Button>}
    </Stack>}
    {tab === 1 && <Stack role="tabpanel" id="social-discover-panel" aria-labelledby="social-discover-tab" spacing={2}>
      {discover.isPending && <Typography role="status">Buscando perfiles…</Typography>}
      {discover.isError && <Alert severity="error">No pudimos cargar las sugerencias. <Button onClick={() => { void discover.refetch(); }}>Reintentar</Button></Alert>}
      {discover.data?.items.length === 0 && <Typography>No hay sugerencias nuevas. Puedes actualizar tus intereses o volver más tarde.</Typography>}
      {!discover.isError && people.map(({ person, reason }) => <Card key={person.partyId} sx={{ p: 2 }}>
        <UserProfileLink partyId={person.partyId}><Typography variant="h6">{person.displayName}</Typography></UserProfileLink>
        <Typography>{reason}</Typography>
        <RelationshipActions partyId={person.partyId} displayName={person.displayName} initial={person.relationship} />
      </Card>)}
    </Stack>}
    {tab === 2 && <Stack role="tabpanel" id="social-connections-panel" aria-labelledby="social-connections-tab" spacing={2}>
      {profile.isPending && <Typography role="status">Cargando conexiones…</Typography>}
      {profile.data?.relationships.length === 0 && <Typography>Aún no hay conexiones. Cada persona debe aceptar para conectarse.</Typography>}
      {!profile.isError && profile.data?.relationships.map((person) => <Card key={person.partyId} sx={{ p: 2 }}>
        <UserProfileLink partyId={person.partyId}><Typography variant="h6">{person.displayName}</Typography></UserProfileLink>
        <Typography>{person.connected ? 'Conexión aceptada' : person.incoming ? 'Solicitud recibida' : person.requested ? 'Solicitud enviada' : ''}</Typography>
        {person.followRequested && <Typography>Pediste seguir este perfil privado. Falta su aprobación.</Typography>}
        {person.followRequestIncoming && <Typography>Quiere seguirte.</Typography>}
        {person.followedBy && <Typography>Te sigue.</Typography>}
        <RelationshipActions partyId={person.partyId} displayName={person.displayName} initial={person} />
      </Card>)}
    </Stack>}
  </Stack>;
}
