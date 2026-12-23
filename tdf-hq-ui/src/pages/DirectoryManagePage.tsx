import { directoryStatusLabel } from '../utils/directoryStatusLabel';
import MarkdownText from '../components/MarkdownText';
import { useTranslation } from 'react-i18next';
import {
  Alert,
  Box,
  Button,
  Card,
  CardActions,
  CardContent,
  Chip,
  CircularProgress,
  Container,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  Divider,
  FormControl,
  FormControlLabel,
  FormHelperText,
  InputLabel,
  MenuItem,
  Paper,
  Select,
  Snackbar,
  Stack,
  Switch,
  Tab,
  Tabs,
  TextField,
  Typography,
} from '@mui/material';
import AddIcon from '@mui/icons-material/Add';
import ArrowBackIcon from '@mui/icons-material/ArrowBack';
import CheckCircleIcon from '@mui/icons-material/CheckCircle';
import EditIcon from '@mui/icons-material/Edit';
import PublishIcon from '@mui/icons-material/Publish';
import VerifiedIcon from '@mui/icons-material/Verified';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { useEffect, useId, useMemo, useRef, useState, type FormEvent } from 'react';
import { useDiscardChangesGuard } from '../components/useDiscardChangesGuard';
import { friendlyErrorMessage } from '../api/errorMessage';
import { Link as RouterLink, useSearchParams } from 'react-router-dom';

import {
  Directory,
  type ClassifiedApplication,
  type DirectoryInvitation,
  type DirectoryPortfolioItem,
  type DirectoryProfileLink,
  type DirectoryProfileUpsert,
  type DirectoryTaxonomies,
  type DirectoryTaxonomyItem,
  type ManagedClassified,
  type ManagedDirectoryProfile,
  type PriceMode,
} from '../api/directory';
import MyAgreementsPanel from '../features/marketplace/MyAgreementsPanel';
import PayoutAccountsPanel from '../features/marketplace/PayoutAccountsPanel';
import MyOffersPanel from '../features/marketplace/MyOffersPanel';
import OfferCard from '../features/marketplace/OfferCard';
import OfferForm from '../features/marketplace/OfferForm';
import OffersBoard from '../features/marketplace/OffersBoard';
import { useSession } from '../session/SessionContext';
import { firstNonEmptyString } from '../utils/stringValues';
import { useMerchSellerAccess } from '../hooks/useMerchSellerAccess';
import { SELLER_STORE_PATH } from '../components/sidebarMenuRules';
import {
  PROFILE_KIND_LOCKED_HELP,
  PUBLISH_MIN_BIO_LENGTH,
  isAgeAssuranceRefusal,
  presetProfileKind,
  profileKindChangeAllowed,
  profileKindLabel,
  profilePublishErrorMessage,
  profileSaveErrorMessage,
} from '../utils/directoryProfileHelp';

const slugify = (value: string) => value.toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g, '').replace(/[^a-z0-9]+/g, '-').replace(/(^-|-$)/g, '').slice(0, 120);

export default function DirectoryManagePage() {
  const [params] = useSearchParams();
  const kind = ['application', 'invitation', 'review', 'alert'].find((value) => params.has(value));
  return kind ? <DirectoryNotificationContext kind={kind} id={params.get(kind) ?? ''} /> : <DirectoryManagement />;
}

function DirectoryNotificationContext({ kind, id }: { kind: string; id: string }) {
  const { session } = useSession();
  const valid = /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i.test(id);
  const query = useQuery({ queryKey: ['directory', kind === 'invitation' ? 'invitations' : 'applications', 'notification-context', session?.partyId, kind, id],
    queryFn: () => Directory.notificationContext(kind, id), enabled: valid, retry: false });
  const taxonomies = useQuery({ queryKey: ['directory', 'taxonomies', 'es'], queryFn: () => Directory.taxonomies('es'), staleTime: 30 * 60 * 1000, enabled: kind === 'application' });
  const data = query.isError ? undefined : query.data;
  const value = (key: string) => typeof data?.[key] === 'string' ? data[key] : '';
  const profileName = (key: string) => {
    const profile = data?.[key];
    return profile && typeof profile === 'object' && 'name' in profile && typeof profile.name === 'string' ? profile.name : '';
  };
  const resultType = value('resultType');
  const resultId = value('resultId');
  const slug = value('slug');
  const path = resultType === 'profile' && slug ? `/directorio/${encodeURIComponent(slug)}`
    : resultType === 'classified' && slug ? `/clasificados/${encodeURIComponent(slug)}`
    : /^(event|venue)$/.test(resultType) && /^\d+$/.test(resultId)
      ? `/${resultType === 'event' ? 'eventos' : 'venues'}/${resultId}` : null;
  return <Container sx={{ py: 4 }}><Stack spacing={2}>
    <Typography variant="h4" component="h1">{kind === 'application' ? 'Oferta' : kind === 'invitation' ? 'Invitación' : kind === 'review' ? 'Reseña' : 'Resultado de tu alerta'}</Typography>
    {query.isPending && valid && <CircularProgress />}
    {(!valid || query.isError) && <Alert severity="info">Este recurso ya no está disponible para tu cuenta o tu acceso ha cambiado.</Alert>}
    {data && kind === 'application' && <><Typography>{value('title')}</Typography><OfferCard offer={data as unknown as ClassifiedApplication} currencies={taxonomies.data?.currencies} authorProfileId={value('authorProfileId') || undefined} showClassified /></>}
    {data && kind === 'invitation' && <InvitationCard invitation={data as unknown as DirectoryInvitation} />}
    {data && kind === 'review' && <><Typography>{profileName('authorProfile')} → {profileName('subjectProfile')}</Typography><Typography>{typeof data['rating'] === 'number' ? data['rating'] : ''} / 5</Typography><MarkdownText>{value('body')}</MarkdownText><Chip label={value('status')} /></>}
    {data && kind === 'alert' && <><Typography>{value('searchName')}</Typography><Typography>{value('title')}</Typography>{path && <Button component={RouterLink} to={path}>Ver resultado</Button>}</>}
    <Button component={RouterLink} to="/mis-clasificados">Volver a mis perfiles y anuncios</Button>
  </Stack></Container>;
}

function DirectoryManagement() {
  const client = useQueryClient();
  const [params, setParams] = useSearchParams();
  const [tab, setTab] = useState(params.has('apply') || params.has('contact') || params.has('invite') ? 2 : params.get('tab') === 'acuerdos' ? 5 : 0);
  // The page stays mounted when a link inside it only changes the query string
  // (the agreement link on an offer card), so follow ?tab=acuerdos as it changes.
  const requestedTab = params.get('tab');
  useEffect(() => {
    if (requestedTab === 'acuerdos') setTab(5);
  }, [requestedTab]);
  const [profileOpen, setProfileOpen] = useState(false);
  const [editingProfile, setEditingProfile] = useState<ManagedDirectoryProfile>();
  const [classifiedOpen, setClassifiedOpen] = useState(false);
  const [notice, setNotice] = useState<string | null>(null);
  const contextParam = params.get('contextKind');
  const contextKind = contextParam === 'classified' || contextParam === 'application' || contextParam === 'invitation' ? contextParam : 'profile';
  const profiles = useQuery({ queryKey: ['directory', 'managed-profiles'], queryFn: Directory.managedProfiles });
  const classifieds = useQuery({ queryKey: ['directory', 'managed-classifieds'], queryFn: Directory.managedClassifieds });
  const taxonomies = useQuery({ queryKey: ['directory', 'taxonomies', 'es'], queryFn: () => Directory.taxonomies('es'), staleTime: 30 * 60 * 1000 });
  const refresh = () => Promise.all([
    client.invalidateQueries({ queryKey: ['directory', 'managed-profiles'] }),
    client.invalidateQueries({ queryKey: ['directory', 'managed-classifieds'] }),
  ]);
  // The store guide links here with ?tipo=brand: the create form then starts on
  // that type, and opens by itself when the account has no profile of it yet.
  const presetKind = presetProfileKind(params);
  const presetHandled = useRef(false);
  const managedProfiles = profiles.data;
  useEffect(() => {
    if (!presetKind || presetHandled.current || !managedProfiles) return;
    presetHandled.current = true;
    if (managedProfiles.some((profile) => profile.kind === presetKind)) return;
    setEditingProfile(undefined);
    setProfileOpen(true);
  }, [presetKind, managedProfiles]);
  const hasSellerStore = useMerchSellerAccess();
  const showStoreLink = hasSellerStore || presetKind === 'brand';
  const ageMutation = useMutation({
    mutationFn: () => Directory.setAgeAssurance(true),
    onSuccess: () => setNotice('Registramos tu declaración de mayoría de edad. No equivale a una verificación de identidad.'),
  });

  return (
    <Container maxWidth="xl" sx={{ py: 4 }}>
      <Stack spacing={3}>
        {showStoreLink && <Button component={RouterLink} to={SELLER_STORE_PATH} variant="outlined" startIcon={<ArrowBackIcon />} sx={{ alignSelf: 'flex-start', minHeight: 44 }}>Volver a mi tienda</Button>}
        <Box>
          <Typography component="h1" variant="h3" fontWeight={900}>Mis perfiles y anuncios</Typography>
          <Typography color="text.secondary" mt={1}>Administra únicamente los perfiles para los que tienes una autorización explícita.</Typography>
        </Box>
        <Alert severity="info" action={<Button color="inherit" onClick={() => ageMutation.mutate()} disabled={ageMutation.isPending}>Soy mayor de edad</Button>}>
          Para publicar, responder o contactar se requiere control de edad. La declaración de adulto no se muestra como identidad verificada; las cuentas de menores requieren consentimiento aprobado de su representante.
        </Alert>
        <Tabs value={tab} onChange={(_, value: unknown) => { if (typeof value !== 'number') return; setTab(value); if (params.has('tab')) { const next = new URLSearchParams(params); next.delete('tab'); setParams(next, { replace: true }); } }} aria-label="Administración del directorio" variant="scrollable">
          <Tab label={`Perfiles (${profiles.data?.length ?? 0})`} />
          <Tab label={`Anuncios (${classifieds.data?.length ?? 0})`} />
          <Tab label="Ofertar, contactar o invitar" />
          <Tab label="Invitaciones" />
          <Tab label="Mis ofertas" />
          <Tab label="Acuerdos" />
        </Tabs>

        {tab === 0 && <ProfilePanel profiles={profiles.data ?? []} loading={profiles.isLoading} onCreate={() => { setEditingProfile(undefined); setProfileOpen(true); }} onEdit={(profile) => { setEditingProfile(profile); setProfileOpen(true); }} onRefresh={refresh} onNotice={setNotice} onDeclareAdult={() => ageMutation.mutateAsync()} storeLink={showStoreLink} />}
        {tab === 1 && <ClassifiedPanel classifieds={classifieds.data ?? []} loading={classifieds.isLoading} taxonomies={taxonomies.data} onCreate={() => setClassifiedOpen(true)} onRefresh={refresh} />}
        {tab === 2 && <OpportunityActionPanel profiles={profiles.data ?? []} classifieds={classifieds.data ?? []} taxonomies={taxonomies.data} applyId={params.get('apply')} applySlug={params.get('slug')} contactId={params.get('contact')} inviteId={params.get('invite')} contextKind={contextKind} onDone={() => { setNotice('Acción enviada de forma segura.'); setParams({}); }} />}
        {tab === 3 && <InvitationPanel />}
        {tab === 4 && <MyOffersPanel currencies={taxonomies.data?.currencies} />}
        {tab === 5 && <MyAgreementsPanel currencies={taxonomies.data?.currencies} />}
        {tab === 5 && <PayoutAccountsPanel profiles={profiles.data ?? []} />}

        <ProfileDialog profile={editingProfile} presetKind={presetKind} open={profileOpen} onClose={() => setProfileOpen(false)} taxonomies={taxonomies.data} onSaved={() => { setProfileOpen(false); void refresh(); setNotice(editingProfile ? 'Perfil actualizado.' : 'Perfil creado como borrador.'); }} />
        <ClassifiedDialog open={classifiedOpen} onClose={() => setClassifiedOpen(false)} profiles={profiles.data ?? []} taxonomies={taxonomies.data} onCreated={() => { setClassifiedOpen(false); void refresh(); setNotice('Clasificado creado como borrador. Revísalo y publícalo cuando esté listo.'); }} />
        <Snackbar open={Boolean(notice)} autoHideDuration={6000} onClose={() => setNotice(null)} message={notice} />
      </Stack>
    </Container>
  );
}

// "Verificado por TDF" starts with the holder's own request. One key per
// profile keeps a repeated tap from being treated as a different request.
export const identityVerificationRequest = (profileId: string): { body: Parameters<typeof Directory.requestVerification>[0]; idempotencyKey: string } => ({
  body: { profileId, verificationType: 'identity', evidence: [{ requestedBy: 'profile_holder', program: 'verificado-por-tdf' }] },
  idempotencyKey: `verificado-por-tdf:${profileId}`,
});

// The server answers with the profile's one identity verification, new or
// earlier. Only a request still awaiting review may promise a session.
export const identityVerificationNotice = (response: Record<string, unknown>): string => {
  const status = response['status'];
  if (status === 'verified') return 'Este perfil ya está verificado por TDF.';
  if (status === 'submitted' || status === 'under_review' || status === 'pending') {
    return 'Recibimos tu solicitud. TDF te escribirá para agendar la sesión en el estudio; la insignia aparece cuando la verificación esté aprobada.';
  }
  return 'Este perfil tiene una verificación anterior que ya no está en revisión. No se creó una solicitud nueva; escribe a TDF para retomarla.';
};

interface ProfileFeedback { profileId: string; kind: 'error' | 'age' | 'published'; message: string }

function ProfilePanel({ profiles, loading, onCreate, onEdit, onRefresh, onNotice, onDeclareAdult, storeLink }: { profiles: ManagedDirectoryProfile[]; loading: boolean; onCreate: () => void; onEdit: (profile: ManagedDirectoryProfile) => void; onRefresh: () => Promise<unknown>; onNotice: (message: string) => void; onDeclareAdult: () => Promise<unknown>; storeLink: boolean }) {
  const { t } = useTranslation();
  // The answer to "Publicar" is shown inside the card that was tapped, so a
  // refusal is never silent and never out of sight.
  const [feedback, setFeedback] = useState<ProfileFeedback | null>(null);
  const status = useMutation({
    mutationFn: ({ profile, value }: { profile: ManagedDirectoryProfile; value: string }) => Directory.setProfileStatus(profile.id, value),
    onMutate: () => setFeedback(null),
    onSuccess: (_result, { profile, value }) => {
      if (value === 'published') setFeedback({ profileId: profile.id, kind: 'published', message: profile.kind === 'brand' && storeLink ? 'Perfil publicado. Ya puedes volver a tu tienda y seguir con el siguiente paso.' : 'Perfil publicado.' });
      return onRefresh();
    },
    onError: (error, { profile, value }) => setFeedback({
      profileId: profile.id,
      kind: value === 'published' && isAgeAssuranceRefusal(error) ? 'age' : 'error',
      message: value === 'published' ? profilePublishErrorMessage(error, profile) : friendlyErrorMessage(error, 'No pudimos cambiar el estado del perfil. Inténtalo de nuevo.'),
    }),
  });
  const declareAdultAndPublish = useMutation({
    mutationFn: (_profile: ManagedDirectoryProfile) => onDeclareAdult(),
    onSuccess: (_result, profile) => status.mutate({ profile, value: 'published' }),
    onError: (error, profile) => setFeedback({ profileId: profile.id, kind: 'age', message: friendlyErrorMessage(error, 'No pudimos registrar tu declaración. Inténtalo de nuevo.') }),
  });
  const verification = useMutation({
    mutationFn: (profileId: string) => {
      const request = identityVerificationRequest(profileId);
      return Directory.requestVerification(request.body, request.idempotencyKey);
    },
    onSuccess: (response) => onNotice(identityVerificationNotice(response)),
    onError: () => onNotice('No pudimos registrar la solicitud de verificación. Inténtalo de nuevo más tarde.'),
  });
  const busy = status.isPending || declareAdultAndPublish.isPending;
  if (loading) return <CircularProgress aria-label={t('auditAccessibility.loadingProfiles')} />;
  return <Stack spacing={2}>
    <Button variant="contained" startIcon={<AddIcon />} onClick={onCreate} sx={{ alignSelf: 'flex-start' }}>Crear perfil</Button>
    {profiles.length === 0 && <Alert severity="info">Crea tu primer perfil profesional. Una misma cuenta puede administrar varios perfiles autorizados.</Alert>}
    <Box sx={{ display: 'grid', gridTemplateColumns: { xs: '1fr', md: 'repeat(2,minmax(0,1fr))' }, gap: 2 }}>
      {profiles.map((profile) => {
        const shown = feedback?.profileId === profile.id ? feedback : null;
        return <Card key={profile.id} variant="outlined" data-testid="managed-profile"><CardContent><Stack direction="row" justifyContent="space-between" gap={2}><Box sx={{ minWidth: 0 }}><Typography variant="h5" fontWeight={800}>{profile.name}</Typography><Typography color="text.secondary" sx={{ overflowWrap: 'anywhere' }}>{profileKindLabel(profile.kind)} · Dirección pública: /directorio/{profile.slug}</Typography><Typography variant="body2" color="text.secondary" mt={0.5}>{profile.professionIds.length} profesiones · {profile.serviceAreas.length} áreas de servicio</Typography></Box><Chip label={directoryStatusLabel(profile.status)} color={profile.status === 'published' ? 'success' : 'default'} /></Stack>
          {shown && <Alert role={shown.kind === 'published' ? 'status' : 'alert'} severity={shown.kind === 'published' ? 'success' : shown.kind === 'age' ? 'warning' : 'error'} sx={{ mt: 2 }}>
            {shown.message}
            {shown.kind === 'age' && <Box mt={1}><Button variant="contained" size="small" disabled={busy} onClick={() => declareAdultAndPublish.mutate(profile)}>Soy mayor de edad: publicar</Button></Box>}
            {shown.kind === 'published' && profile.kind === 'brand' && storeLink && <Box mt={1}><Button component={RouterLink} to={SELLER_STORE_PATH} variant="contained" size="small">Volver a mi tienda</Button></Box>}
          </Alert>}
        </CardContent><CardActions disableSpacing sx={{ flexWrap: 'wrap', gap: 1, px: 2, pb: 2 }}><Button component={RouterLink} to={`/directorio/${profile.slug}`}>Vista pública</Button>{profile.capabilities['edit'] && <Button startIcon={<EditIcon />} onClick={() => onEdit(profile)}>Editar</Button>}{profile.status !== 'published' && profile.capabilities['publish'] && <Button startIcon={<PublishIcon />} disabled={busy} onClick={() => status.mutate({ profile, value: 'published' })}>Publicar</Button>}{profile.status === 'published' && profile.capabilities['publish'] && <Button disabled={busy} onClick={() => status.mutate({ profile, value: 'paused' })}>Pausar</Button>}{profile.capabilities['edit'] && <Button startIcon={<VerifiedIcon />} disabled={verification.isPending} onClick={() => verification.mutate(profile.id)}>Solicitar verificación TDF</Button>}</CardActions></Card>;
      })}
    </Box>
  </Stack>;
}

function ClassifiedPanel({ classifieds, loading, taxonomies, onCreate, onRefresh }: { classifieds: ManagedClassified[]; loading: boolean; taxonomies?: DirectoryTaxonomies; onCreate: () => void; onRefresh: () => Promise<unknown> }) {
  const { t } = useTranslation();
  const [selected, setSelected] = useState<string | null>(null);
  const status = useMutation({ mutationFn: ({ id, value }: { id: string; value: string }) => Directory.setClassifiedStatus(id, value), onSuccess: onRefresh });
  if (loading) return <CircularProgress aria-label={t('auditAccessibility.loadingClassifieds')} />;
  return <Stack spacing={2}>
    <Button variant="contained" startIcon={<AddIcon />} onClick={onCreate} sx={{ alignSelf: 'flex-start' }}>Publicar anuncio</Button>
    {classifieds.length === 0 && <Alert severity="info">Todavía no tienes anuncios. Publica lo que buscas (una banda, un venue, un tecladista) o lo que ofreces; los anuncios básicos son gratuitos.</Alert>}
    {classifieds.map((item) => <Paper key={item.id} variant="outlined" sx={{ p: 2.5, borderRadius: 3 }} data-testid="managed-classified">
      <Stack direction={{ xs: 'column', md: 'row' }} justifyContent="space-between" gap={2}>
        <Box>
          <Stack direction="row" gap={1} alignItems="center" flexWrap="wrap">
            <Chip size="small" color={item.intent === 'seeking' ? 'secondary' : 'info'} label={t(`marketplace.intent.${item.intent}`)} />
            <Typography variant="h5" fontWeight={800}>{item.title}</Typography>
          </Stack>
          <Typography color="text.secondary">{item.sourceProfileId ? 'Anuncio automático de tu perfil de artista: se actualiza, pausa y reactiva con el perfil.' : `Vence: ${item.expiresAt ? new Date(item.expiresAt).toLocaleDateString() : 'al publicar +30 días'}`}</Typography>
          {!item.sourceProfileId && <Typography variant="body2" color="text.secondary" mt={0.5}>{t('marketplace.board.slots', { remaining: item.slotsRemaining, total: item.slots })} · {t('marketplace.managed.offers', { count: item.offerCount, open: item.openOfferCount })}</Typography>}
        </Box>
        <Stack direction="row" gap={1} alignItems="center" flexWrap="wrap">
          <Chip label={directoryStatusLabel(item.status)} color={item.status === 'published' ? 'success' : 'default'} />
          {!item.sourceProfileId && item.status === 'draft' && <Button onClick={() => status.mutate({ id: item.id, value: 'published' })}>Publicar</Button>}
          {!item.sourceProfileId && item.status === 'published' && <Button startIcon={<CheckCircleIcon />} onClick={() => status.mutate({ id: item.id, value: 'filled' })}>Marcar cubierto</Button>}
          {!item.sourceProfileId && <Button onClick={() => setSelected(selected === item.id ? null : item.id)}>{selected === item.id ? 'Ocultar ofertas' : `Ofertas (${item.offerCount})`}</Button>}
        </Stack>
      </Stack>
      {selected === item.id && <OffersBoard classified={item} currencies={taxonomies?.currencies} />}
    </Paper>)}
  </Stack>;
}

function InvitationPanel() {
  const { t } = useTranslation();
  const invitations = useQuery({ queryKey: ['directory', 'invitations'], queryFn: Directory.invitations });
  if (invitations.isLoading) return <CircularProgress aria-label={t('auditAccessibility.loadingInvitations')} />;
  if (invitations.isError) return <Alert severity="error">No se pudieron cargar tus invitaciones.</Alert>;
  if (!invitations.data?.length) return <Alert severity="info">Todavía no tienes invitaciones enviadas o recibidas.</Alert>;
  return <Stack spacing={2}>{invitations.data.map((invitation) => <InvitationCard key={invitation.id} invitation={invitation} />)}</Stack>;
}

function InvitationCard({ invitation }: { invitation: DirectoryInvitation }) {
  const client = useQueryClient();
  const [conversationMessage, setConversationMessage] = useState('Hola, acepté la invitación y quisiera continuar la conversación en TDF.');
  const mine = invitation.participantRole === 'sender' ? invitation.senderProfile : invitation.targetProfile;
  const other = invitation.participantRole === 'sender' ? invitation.targetProfile : invitation.senderProfile;
  const transition = useMutation({
    mutationFn: (status: string) => Directory.setInvitationStatus(invitation.id, status),
    onSuccess: () => client.invalidateQueries({ queryKey: ['directory', 'invitations'] }),
  });
  const conversation = useMutation({
    mutationFn: async () => {
      await Directory.contact({
        senderProfileId: mine.id,
        targetProfileId: other.id,
        contextKind: 'invitation',
        contextId: invitation.id,
        message: conversationMessage.trim(),
      }, `directory-invitation-contact-${invitation.id}`);
      return Directory.setInvitationStatus(invitation.id, 'conversation_open');
    },
    onSuccess: () => client.invalidateQueries({ queryKey: ['directory', 'invitations'] }),
  });
  const pendingTarget = invitation.participantRole === 'target' && invitation.status === 'pending';
  const pendingSender = invitation.participantRole === 'sender' && invitation.status === 'pending';
  const canConverse = invitation.status === 'accepted';
  return <Paper variant="outlined" sx={{ p: 2.5, borderRadius: 3 }}><Stack spacing={1.5}>
    <Stack direction={{ xs: 'column', sm: 'row' }} justifyContent="space-between" gap={1}>
      <Box><Typography variant="h6" fontWeight={800}>{invitation.participantRole === 'sender' ? `Invitaste a ${other.name}` : `${other.name} te invitó`}</Typography><Typography color="text.secondary">Actúas como {mine.name}{invitation.classified ? ` · ${invitation.classified.title}` : ' · invitación general'}</Typography></Box>
      <Chip label={directoryStatusLabel(invitation.status)} color={invitation.status === 'accepted' || invitation.status === 'conversation_open' ? 'success' : 'default'} />
    </Stack>
    <MarkdownText>{invitation.message}</MarkdownText>
    {canConverse && <TextField label="Mensaje para abrir la conversación" value={conversationMessage} onChange={(event) => setConversationMessage(event.target.value)} multiline minRows={2} inputProps={{ minLength: 1, maxLength: 5000 }} />}
    {(Boolean(transition.error) || Boolean(conversation.error)) && <Alert severity="error">{friendlyErrorMessage(transition.error ?? conversation.error)}</Alert>}
    <Stack direction="row" gap={1} flexWrap="wrap">
      {pendingTarget && <><Button onClick={() => transition.mutate('accepted')}>Aceptar</Button><Button onClick={() => transition.mutate('declined')}>Rechazar</Button><Button color="error" onClick={() => transition.mutate('blocked')}>Bloquear</Button></>}
      {pendingSender && <Button onClick={() => transition.mutate('withdrawn')}>Retirar</Button>}
      {canConverse && <Button variant="contained" onClick={() => conversation.mutate()} disabled={!conversationMessage.trim() || conversation.isPending}>Abrir conversación</Button>}
    </Stack>
  </Stack></Paper>;
}

interface ProfessionFormDetail { headline: string; yearsExperience: string; rateMin: string; rateMax: string; currencyId: string }

function ProfileDialog({ profile, presetKind, open, onClose, taxonomies, onSaved }: { profile?: ManagedDirectoryProfile; presetKind?: DirectoryProfileUpsert['profileKind'] | null; open: boolean; onClose: () => void; taxonomies?: DirectoryTaxonomies; onSaved: () => void }) {
  const [name, setName] = useState('');
  const [kind, setKind] = useState<DirectoryProfileUpsert['profileKind']>('person');
  const [bio, setBio] = useState('');
  const [experience, setExperience] = useState('');
  const [credits, setCredits] = useState('');
  const [equipment, setEquipment] = useState('');
  const [availabilityStatus, setAvailabilityStatus] = useState<NonNullable<DirectoryProfileUpsert['availabilityStatus']>>('ask');
  const [professions, setProfessions] = useState<string[]>([]);
  const [professionDetails, setProfessionDetails] = useState<Record<string, ProfessionFormDetail>>({});
  const [instruments, setInstruments] = useState<string[]>([]);
  const [instrumentLevels, setInstrumentLevels] = useState<Record<string, NonNullable<DirectoryProfileUpsert['instrumentDetails']>[number]['proficiency']>>({});
  const [genres, setGenres] = useState<string[]>([]);
  const [services, setServices] = useState<string[]>([]);
  const [languages, setLanguages] = useState<string[]>([]);
  const [languageLevels, setLanguageLevels] = useState<Record<string, NonNullable<DirectoryProfileUpsert['languages']>[number]['proficiency']>>({});
  const [cityIds, setCityIds] = useState<string[]>([]);
  const [primaryCityId, setPrimaryCityId] = useState('');
  const [serviceRadiusKm, setServiceRadiusKm] = useState('');
  const [onsite, setOnsite] = useState(true);
  const [remote, setRemote] = useState(false);
  const [availableToTravel, setAvailableToTravel] = useState(false);
  const [travelRadiusKm, setTravelRadiusKm] = useState('');
  const [rateMin, setRateMin] = useState('');
  const [rateMax, setRateMax] = useState('');
  const [currencyId, setCurrencyId] = useState('');
  const [portfolio, setPortfolio] = useState<DirectoryPortfolioItem[]>([]);
  const [coverImageUrl, setCoverImageUrl] = useState('');
  const [links, setLinks] = useState<DirectoryProfileLink[]>([]);
  const preservedServiceAreas = profile?.serviceAreas.filter((area) => !area.cityId) ?? [];
  const preservedPrimaryArea = preservedServiceAreas.find((area) => area.primaryLocation);

  useEffect(() => {
    if (!open) return;
    const defaultCurrencyId = profile?.rates?.currencyId ?? taxonomies?.currencies.find((item) => item.code === 'USD')?.id ?? taxonomies?.currencies[0]?.id ?? '';
    const defaultMinorUnits = taxonomies?.currencies.find((item) => item.id === defaultCurrencyId)?.minorUnits ?? 2;
    const profileCities = profile?.serviceAreas.flatMap((area) => area.cityId ? [area.cityId] : []) ?? [];
    const primary = profile?.serviceAreas.find((area) => area.primaryLocation)?.cityId ?? profileCities[0] ?? (profile ? '' : taxonomies?.cities[0]?.id ?? '');
    setName(profile?.name ?? '');
    setKind(profile?.kind ?? presetKind ?? 'person');
    setBio(profile?.bio ?? '');
    setExperience(profile?.experienceSummary ?? '');
    setCredits(profile?.creditsSummary ?? '');
    setEquipment(profile?.equipmentSummary ?? '');
    setAvailabilityStatus(profile?.availabilityStatus ?? 'ask');
    setProfessions(profile?.professionIds ?? []);
    setProfessionDetails(Object.fromEntries((profile?.professionDetails ?? []).map((detail) => {
      const detailCurrency = detail.currencyId ?? defaultCurrencyId;
      const minorUnits = taxonomies?.currencies.find((item) => item.id === detailCurrency)?.minorUnits ?? 2;
      return [detail.professionId, {
        headline: detail.headline ?? '',
        yearsExperience: detail.yearsExperience === undefined ? '' : String(detail.yearsExperience),
        rateMin: minorToMoney(detail.rateMinMinor, minorUnits),
        rateMax: minorToMoney(detail.rateMaxMinor, minorUnits),
        currencyId: detailCurrency,
      }];
    })));
    setInstruments(profile?.instrumentIds ?? []);
    setInstrumentLevels(Object.fromEntries((profile?.instrumentDetails ?? []).map((detail) => [detail.instrumentId, detail.proficiency ?? 'professional'])));
    setGenres(profile?.genreIds ?? []);
    setServices(profile?.serviceOfferingIds ?? []);
    setLanguages((profile?.languages ?? []).map((language) => language.languageId));
    setLanguageLevels(Object.fromEntries((profile?.languages ?? []).map((language) => [language.languageId, language.proficiency ?? 'professional'])));
    setCityIds(profile ? profileCities : primary ? [primary] : []);
    setPrimaryCityId(primary);
    setServiceRadiusKm(profile?.serviceAreas.find((area) => area.primaryLocation)?.serviceRadiusKm?.toString() ?? '');
    setOnsite(profile?.onsite ?? true);
    setRemote(profile?.remote ?? false);
    setAvailableToTravel(profile?.availableToTravel ?? false);
    setTravelRadiusKm(profile?.travelRadiusKm?.toString() ?? '');
    setRateMin(minorToMoney(profile?.rates?.minMinor ?? undefined, defaultMinorUnits));
    setRateMax(minorToMoney(profile?.rates?.maxMinor ?? undefined, defaultMinorUnits));
    setCurrencyId(defaultCurrencyId);
    setPortfolio(profile?.portfolio.map((item) => ({ ...item })) ?? []);
    setCoverImageUrl(profile?.coverImageUrl ?? '');
    setLinks(profile?.links.map((item) => ({ ...item })) ?? []);
  }, [open, profile, presetKind, taxonomies]);

  const setSelectedProfessions = (ids: string[]) => {
    setProfessions(ids);
    setProfessionDetails((current) => Object.fromEntries(ids.map((id) => [id, current[id] ?? { headline: '', yearsExperience: '', rateMin: '', rateMax: '', currencyId }])));
  };
  const setSelectedInstruments = (ids: string[]) => {
    setInstruments(ids);
    setInstrumentLevels((current) => Object.fromEntries(ids.map((id) => [id, current[id] ?? 'professional'])));
  };
  const setSelectedLanguages = (ids: string[]) => {
    setLanguages(ids);
    setLanguageLevels((current) => Object.fromEntries(ids.map((id) => [id, current[id] ?? 'professional'])));
  };
  const setSelectedCities = (ids: string[]) => {
    setCityIds(ids);
    if (!ids.includes(primaryCityId)) setPrimaryCityId(ids[0] ?? '');
  };
  const selectedCurrency = taxonomies?.currencies.find((item) => item.id === currencyId);
  const minMinor = moneyToMinor(rateMin, selectedCurrency?.minorUnits);
  const maxMinor = moneyToMinor(rateMax, selectedCurrency?.minorUnits);
  const validationError = profileFormError({ name, cityIds, primaryCityId, hasPreservedPrimaryArea: Boolean(preservedPrimaryArea), onsite, remote, availableToTravel, rateMin, rateMax, portfolio, links, coverImageUrl });
  const mutation = useMutation({ mutationFn: () => {
    const primaryCity = taxonomies?.cities.find((item) => item.id === primaryCityId);
    const primaryArea = primaryCity?.countryId ? { countryId: primaryCity.countryId, cityId: primaryCity.id } : preservedPrimaryArea;
    if (!primaryArea?.countryId) throw new Error('Selecciona una ciudad principal válida.');
    const cityServiceAreas: NonNullable<DirectoryProfileUpsert['serviceAreas']> = cityIds.map((cityId) => {
      const city = taxonomies?.cities.find((item) => item.id === cityId);
      if (!city?.countryId) throw new Error('Una de las ciudades seleccionadas no tiene país.');
      return {
        countryId: city.countryId,
        cityId,
        serviceRadiusKm: serviceRadiusKm ? Number(serviceRadiusKm) : undefined,
        primaryLocation: cityId === primaryCityId,
        onsite,
      };
    });
    const retainedServiceAreas: NonNullable<DirectoryProfileUpsert['serviceAreas']> = preservedServiceAreas.map((area) => ({
      ...area,
      primaryLocation: primaryCity ? false : area.primaryLocation,
    }));
    const body: DirectoryProfileUpsert = {
      profileKind: kind,
      publicName: name.trim(),
      slug: profile?.slug ?? slugify(name),
      bio: bio.trim() || undefined,
      experienceSummary: experience.trim(),
      creditsSummary: credits.trim(),
      portfolio,
      links,
      equipmentSummary: equipment.trim(),
      rateMinMinor: minMinor,
      rateMaxMinor: maxMinor,
      currencyId: minMinor !== undefined || maxMinor !== undefined ? currencyId : undefined,
      clearRates: Boolean(profile?.rates && minMinor === undefined && maxMinor === undefined),
      availabilityStatus,
      professionIds: professions,
      professionDetails: professions.map((professionId) => {
        const detail = professionDetails[professionId] ?? { headline: '', yearsExperience: '', rateMin: '', rateMax: '', currencyId };
        const detailCurrency = taxonomies?.currencies.find((item) => item.id === detail.currencyId);
        return {
          professionId,
          headline: detail.headline.trim() || undefined,
          yearsExperience: detail.yearsExperience ? Number(detail.yearsExperience) : undefined,
          rateMinMinor: moneyToMinor(detail.rateMin, detailCurrency?.minorUnits),
          rateMaxMinor: moneyToMinor(detail.rateMax, detailCurrency?.minorUnits),
          currencyId: detail.rateMin || detail.rateMax ? detail.currencyId : undefined,
        };
      }),
      instrumentIds: instruments,
      instrumentDetails: instruments.map((instrumentId) => ({ instrumentId, proficiency: instrumentLevels[instrumentId] ?? 'professional' })),
      genreIds: genres,
      serviceOfferingIds: services,
      languages: languages.map((languageId) => ({ languageId, proficiency: languageLevels[languageId] ?? 'professional' })),
      serviceAreas: [...cityServiceAreas, ...retainedServiceAreas],
      countryId: primaryArea.countryId,
      cityId: primaryCity?.id,
      onsite,
      remote,
      availableToTravel,
      travelRadiusKm: availableToTravel && travelRadiusKm ? Number(travelRadiusKm) : undefined,
      // An empty string clears a previously designated cover.
      coverImageUrl: coverImageUrl.trim() || (profile?.coverImageUrl ? '' : undefined),
    };
    return profile ? Directory.updateProfile(profile.id, body) : Directory.createProfile(body);
  }, onSuccess: onSaved });
  const discardGuard = useDiscardChangesGuard({
    open,
    snapshot: JSON.stringify({ name, kind, bio, experience, credits, equipment, availabilityStatus, professions, professionDetails, instruments, instrumentLevels, genres, services, languages, languageLevels, cityIds, primaryCityId, serviceRadiusKm, onsite, remote, availableToTravel, travelRadiusKm, rateMin, rateMax, currencyId, portfolio, coverImageUrl, links }),
    onClose,
    busy: mutation.isPending,
  });
  return <><Dialog open={open} onClose={discardGuard.handleDialogClose} fullWidth maxWidth="lg" {...discardGuard.interactionProps}><DialogTitle>{profile ? 'Editar perfil público' : 'Crear perfil público'}</DialogTitle><DialogContent><Stack spacing={2.5} pt={1}>
    <Typography variant="h6" fontWeight={800}>Identidad pública</Typography>
    <TextField label="Nombre público" value={name} onChange={(event) => setName(event.target.value)} required inputProps={{ maxLength: 160 }} />
    <FormControl><InputLabel id="directory-profile-kind-label">Tipo</InputLabel><Select labelId="directory-profile-kind-label" label="Tipo" value={kind} onChange={(event) => setKind(event.target.value as DirectoryProfileUpsert['profileKind'])}>{[['person','Persona'],['artist','Artista'],['band','Banda'],['project','Proyecto'],['organization','Organización'],['company','Empresa'],['venue','Venue'],['studio','Estudio'],['agency','Agencia'],['label','Sello'],['distributor','Distribuidora'],['school','Escuela'],['brand','Marca']].map(([value,label]) => <MenuItem key={value} value={value} disabled={Boolean(profile) && !profileKindChangeAllowed(profile?.kind ?? '', value ?? '')}>{label}</MenuItem>)}</Select><FormHelperText>{profile ? PROFILE_KIND_LOCKED_HELP : 'Elige con cuidado: para vender en TDF como marca, el tipo debe ser «Marca».'}</FormHelperText></FormControl>
    <TextField label="Biografía" multiline minRows={4} value={bio} onChange={(event) => setBio(event.target.value)} inputProps={{ maxLength: 10000 }} helperText={`Cuenta qué haces. Para publicar el perfil escribe al menos ${PUBLISH_MIN_BIO_LENGTH} caracteres (llevas ${bio.trim().length}).`} />
    <TextField label="Experiencia" multiline minRows={3} value={experience} onChange={(event) => setExperience(event.target.value)} inputProps={{ maxLength: 5000 }} />
    <TextField label="Créditos y discografía" multiline minRows={3} value={credits} onChange={(event) => setCredits(event.target.value)} inputProps={{ maxLength: 5000 }} />
    <TextField label="Equipos disponibles" multiline minRows={2} value={equipment} onChange={(event) => setEquipment(event.target.value)} inputProps={{ maxLength: 5000 }} />
    <Divider />
    <Typography variant="h6" fontWeight={800}>Especialidades</Typography>
    <TaxonomyMultiSelect label="Profesiones" items={taxonomies?.professions ?? []} values={professions} onChange={setSelectedProfessions} />
    {professions.map((id) => {
      const detail = professionDetails[id] ?? { headline: '', yearsExperience: '', rateMin: '', rateMax: '', currencyId };
      const update = (next: Partial<ProfessionFormDetail>) => setProfessionDetails((current) => ({ ...current, [id]: { ...detail, ...next } }));
      return <Paper key={id} variant="outlined" sx={{ p: 2 }}><Stack spacing={1.5}><Typography fontWeight={800}>{taxonomies?.professions.find((item) => item.id === id)?.name ?? 'Profesión'}</Typography><TextField label="Descripción de este rol" value={detail.headline} onChange={(event) => update({ headline: event.target.value })} inputProps={{ maxLength: 160 }} /><Stack direction={{ xs: 'column', md: 'row' }} gap={1.5}><TextField fullWidth label="Años de experiencia" type="number" value={detail.yearsExperience} onChange={(event) => update({ yearsExperience: event.target.value })} inputProps={{ min: 0, max: 100, step: 0.5 }} /><TextField fullWidth label="Tarifa mínima" type="number" value={detail.rateMin} onChange={(event) => update({ rateMin: event.target.value })} inputProps={{ min: 0, step: '0.01' }} /><TextField fullWidth label="Tarifa máxima" type="number" value={detail.rateMax} onChange={(event) => update({ rateMax: event.target.value })} inputProps={{ min: 0, step: '0.01' }} /><CurrencySelect currencies={taxonomies?.currencies ?? []} value={detail.currencyId} onChange={(value) => update({ currencyId: value })} /></Stack></Stack></Paper>;
    })}
    <TaxonomyMultiSelect label="Instrumentos" items={taxonomies?.instruments ?? []} values={instruments} onChange={setSelectedInstruments} />
    {instruments.map((id) => <Stack key={id} direction={{ xs: 'column', sm: 'row' }} gap={2} alignItems={{ sm: 'center' }}><Typography sx={{ minWidth: 180 }}>{taxonomies?.instruments.find((item) => item.id === id)?.name ?? 'Instrumento'}</Typography><FormControl fullWidth><InputLabel id={`directory-instrument-level-${id}`}>Nivel</InputLabel><Select labelId={`directory-instrument-level-${id}`} label="Nivel" value={instrumentLevels[id] ?? 'professional'} onChange={(event) => setInstrumentLevels((current) => ({ ...current, [id]: event.target.value as typeof instrumentLevels[string] }))}>{[['beginner','Principiante'],['intermediate','Intermedio'],['advanced','Avanzado'],['professional','Profesional'],['virtuoso','Virtuoso']].map(([value,label]) => <MenuItem key={value} value={value}>{label}</MenuItem>)}</Select></FormControl></Stack>)}
    <TaxonomyMultiSelect label="Géneros" items={taxonomies?.genres ?? []} values={genres} onChange={setGenres} />
    <TaxonomyMultiSelect label="Servicios" items={taxonomies?.serviceOfferings ?? []} values={services} onChange={setServices} />
    <TaxonomyMultiSelect label="Idiomas" items={taxonomies?.languages ?? []} values={languages} onChange={setSelectedLanguages} />
    {languages.map((id) => <Stack key={id} direction={{ xs: 'column', sm: 'row' }} gap={2} alignItems={{ sm: 'center' }}><Typography sx={{ minWidth: 180 }}>{taxonomies?.languages.find((item) => item.id === id)?.name ?? 'Idioma'}</Typography><FormControl fullWidth><InputLabel id={`directory-language-level-${id}`}>Dominio</InputLabel><Select labelId={`directory-language-level-${id}`} label="Dominio" value={languageLevels[id] ?? 'professional'} onChange={(event) => setLanguageLevels((current) => ({ ...current, [id]: event.target.value as typeof languageLevels[string] }))}>{[['basic','Básico'],['conversational','Conversacional'],['professional','Profesional'],['native','Nativo']].map(([value,label]) => <MenuItem key={value} value={value}>{label}</MenuItem>)}</Select></FormControl></Stack>)}
    <Divider />
    <Typography variant="h6" fontWeight={800}>Disponibilidad y cobertura</Typography>
    <FormControl><InputLabel id="directory-availability-label">Disponibilidad</InputLabel><Select labelId="directory-availability-label" label="Disponibilidad" value={availabilityStatus} onChange={(event) => setAvailabilityStatus(event.target.value as typeof availabilityStatus)}>{[['available','Disponible'],['limited','Limitada'],['unavailable','No disponible'],['ask','Consultar']].map(([value,label]) => <MenuItem key={value} value={value}>{label}</MenuItem>)}</Select></FormControl>
    <TaxonomyMultiSelect label="Ciudades y áreas de servicio" items={taxonomies?.cities ?? []} values={cityIds} onChange={setSelectedCities} required={!preservedPrimaryArea} />
    {preservedServiceAreas.length > 0 && <Alert severity="info">Las áreas regionales o nacionales existentes que este selector todavía no edita se conservarán al guardar.</Alert>}
    <FormControl required={!preservedPrimaryArea}><InputLabel id="directory-primary-city-label">Ciudad principal</InputLabel><Select labelId="directory-primary-city-label" label="Ciudad principal" value={primaryCityId} onChange={(event) => setPrimaryCityId(event.target.value)}>{cityIds.map((id) => <MenuItem key={id} value={id}>{taxonomies?.cities.find((item) => item.id === id)?.name ?? id}</MenuItem>)}</Select></FormControl>
    <TextField label="Radio de servicio presencial (km)" type="number" value={serviceRadiusKm} onChange={(event) => setServiceRadiusKm(event.target.value)} inputProps={{ min: 0, max: 20000 }} />
    <Stack direction={{ xs: 'column', sm: 'row' }} gap={1}><FormControlLabel control={<Switch checked={onsite} onChange={(event) => setOnsite(event.target.checked)} />} label="Presencial" /><FormControlLabel control={<Switch checked={remote} onChange={(event) => setRemote(event.target.checked)} />} label="Remoto" /><FormControlLabel control={<Switch checked={availableToTravel} onChange={(event) => setAvailableToTravel(event.target.checked)} />} label="Disponible para viajar" /></Stack>
    {availableToTravel && <TextField label="Radio de viaje (km)" type="number" value={travelRadiusKm} onChange={(event) => setTravelRadiusKm(event.target.value)} inputProps={{ min: 0, max: 20000 }} />}
    <Stack direction={{ xs: 'column', sm: 'row' }} gap={2}><TextField fullWidth label="Tarifa general mínima" type="number" value={rateMin} onChange={(event) => setRateMin(event.target.value)} inputProps={{ min: 0, step: '0.01' }} /><TextField fullWidth label="Tarifa general máxima" type="number" value={rateMax} onChange={(event) => setRateMax(event.target.value)} inputProps={{ min: 0, step: '0.01' }} /><CurrencySelect currencies={taxonomies?.currencies ?? []} value={currencyId} onChange={setCurrencyId} /></Stack>
    <Divider />
    <TextField label="Imagen de portada (URL)" value={coverImageUrl} onChange={(event) => setCoverImageUrl(event.target.value)} inputProps={{ maxLength: 2048 }} helperText="Se muestra en las tarjetas de búsqueda y en tu anuncio de artista. Si la dejas vacía usamos tu imagen principal, avatar o logo, o la primera imagen del portafolio." />
    <Stack direction="row" justifyContent="space-between" alignItems="center"><Typography variant="h6" fontWeight={800}>Portafolio</Typography><Button startIcon={<AddIcon />} onClick={() => setPortfolio((current) => [...current, { itemType: 'other', title: '', url: '' }])}>Agregar</Button></Stack>
    {portfolio.length === 0 && <Typography color="text.secondary">Agrega audio, video, imágenes, releases o créditos mediante enlaces HTTP(S) o rutas internas de TDF.</Typography>}
    {portfolio.map((item, index) => <Paper key={index} variant="outlined" sx={{ p: 2 }}><Stack spacing={1.5}><Stack direction={{ xs: 'column', sm: 'row' }} gap={1.5}><FormControl sx={{ minWidth: 160 }}><InputLabel id={`directory-portfolio-type-${index}`}>Tipo</InputLabel><Select labelId={`directory-portfolio-type-${index}`} label="Tipo" value={item.itemType} onChange={(event) => setPortfolio((current) => current.map((value, i) => i === index ? { ...value, itemType: event.target.value as DirectoryPortfolioItem['itemType'] } : value))}>{['audio','video','image','release','credit','document','other'].map((value) => <MenuItem key={value} value={value}>{value}</MenuItem>)}</Select></FormControl><TextField fullWidth label="URL HTTP(S) o ruta TDF" value={item.url} onChange={(event) => setPortfolio((current) => current.map((value, i) => i === index ? { ...value, url: event.target.value } : value))} /><TextField fullWidth label="Título" value={item.title} onChange={(event) => setPortfolio((current) => current.map((value, i) => i === index ? { ...value, title: event.target.value } : value))} inputProps={{ maxLength: 160 }} /></Stack><TextField label="Descripción" value={item.description ?? ''} onChange={(event) => setPortfolio((current) => current.map((value, i) => i === index ? { ...value, description: event.target.value || undefined } : value))} inputProps={{ maxLength: 1000 }} /><Button color="error" sx={{ alignSelf: 'flex-start' }} onClick={() => setPortfolio((current) => current.filter((_, i) => i !== index))}>Quitar</Button></Stack></Paper>)}
    <Stack direction="row" justifyContent="space-between" alignItems="center"><Typography variant="h6" fontWeight={800}>Enlaces y redes</Typography><Button startIcon={<AddIcon />} onClick={() => setLinks((current) => [...current, { label: '', url: '' }])}>Agregar</Button></Stack>
    {links.map((item, index) => <Paper key={index} variant="outlined" sx={{ p: 2 }}><Stack direction={{ xs: 'column', sm: 'row' }} gap={1.5}><TextField fullWidth label="Etiqueta" value={item.label} onChange={(event) => setLinks((current) => current.map((value, i) => i === index ? { ...value, label: event.target.value } : value))} inputProps={{ maxLength: 80 }} /><TextField fullWidth label="URL HTTP(S) o ruta TDF" value={item.url} onChange={(event) => setLinks((current) => current.map((value, i) => i === index ? { ...value, url: event.target.value } : value))} /><Button color="error" onClick={() => setLinks((current) => current.filter((_, i) => i !== index))}>Quitar</Button></Stack></Paper>)}
    <Alert severity="info">Las coordenadas residenciales y direcciones exactas no forman parte de este formulario ni de los DTO públicos. Solo se publica la ciudad y el sector que decidas indicar.</Alert>
  </Stack></DialogContent>
    {/* Outside the scrolling form, so a refusal shows next to the button that was pressed. */}
    {(validationError ?? mutation.error) && <Stack spacing={1} sx={{ px: 3, pt: 1 }}>{validationError && <Alert severity="warning">{validationError}</Alert>}{mutation.error && <Alert severity="error">{profileSaveErrorMessage(mutation.error)}</Alert>}</Stack>}
    <DialogActions><Button onClick={discardGuard.requestClose}>Cancelar</Button><Button variant="contained" onClick={() => mutation.mutate()} disabled={Boolean(validationError) || mutation.isPending}>{profile ? 'Guardar cambios' : 'Crear borrador'}</Button></DialogActions></Dialog>{discardGuard.discardDialog}</>;
}

function CurrencySelect({ currencies, value, onChange }: { currencies: DirectoryTaxonomyItem[]; value: string; onChange: (value: string) => void }) {
  const labelId = useId();
  return <FormControl sx={{ minWidth: 150 }}><InputLabel id={labelId}>Moneda</InputLabel><Select labelId={labelId} label="Moneda" value={value} onChange={(event) => onChange(event.target.value)}>{currencies.map((item) => <MenuItem key={item.id} value={item.id}>{item.code} · {item.symbol ?? item.name}</MenuItem>)}</Select></FormControl>;
}

const isHttpUrl = (value: string) => {
  const trimmed = value.trim();
  if ([...trimmed].some((character) => character === '\\' || /\s/u.test(character) || character.charCodeAt(0) === 127)) return false;
  if (trimmed.startsWith('/') && !trimmed.startsWith('//')) return true;
  try {
    const parsed = new URL(trimmed);
    return (parsed.protocol === 'http:' || parsed.protocol === 'https:') && !parsed.username && !parsed.password;
  } catch {
    return false;
  }
};

// Cover images are rendered on the HTTPS site, which refuses cross-origin
// http images; the server applies the same rule.
const isRenderableImageUrl = (value: string) =>
  isHttpUrl(value) && !value.trim().toLowerCase().startsWith('http:');

export function profileFormError(input: { name: string; cityIds: string[]; primaryCityId: string; hasPreservedPrimaryArea?: boolean; onsite: boolean; remote: boolean; availableToTravel: boolean; rateMin: string; rateMax: string; portfolio: DirectoryPortfolioItem[]; links: DirectoryProfileLink[]; coverImageUrl?: string }): string | null {
  if (input.coverImageUrl?.trim() && !isRenderableImageUrl(input.coverImageUrl)) return 'La imagen de portada necesita una URL HTTPS o ruta interna válida sin credenciales.';
  if (!input.name.trim()) return 'Indica un nombre público.';
  if ((!input.cityIds.length || !input.primaryCityId || !input.cityIds.includes(input.primaryCityId)) && !input.hasPreservedPrimaryArea) return 'Selecciona al menos una ciudad y marca la principal.';
  if (!input.onsite && !input.remote && !input.availableToTravel) return 'Selecciona al menos una modalidad de trabajo.';
  if ([input.rateMin, input.rateMax].some((value) => value && (!Number.isFinite(Number(value)) || Number(value) < 0))) return 'Las tarifas deben ser números no negativos.';
  if (input.rateMax && !input.rateMin) return 'Indica la tarifa mínima antes de la máxima.';
  if (input.rateMin && input.rateMax && Number(input.rateMax) < Number(input.rateMin)) return 'La tarifa máxima no puede ser menor que la mínima.';
  if (input.portfolio.some((item) => !item.title.trim() || !isHttpUrl(item.url))) return 'Cada elemento del portafolio necesita título y una URL HTTP(S) o ruta interna válida sin credenciales.';
  if (input.links.some((item) => !item.label.trim() || !isHttpUrl(item.url))) return 'Cada enlace necesita etiqueta y una URL HTTP(S) o ruta interna válida sin credenciales.';
  return null;
}

function ClassifiedDialog({ open, onClose, profiles, taxonomies, onCreated }: { open: boolean; onClose: () => void; profiles: ManagedDirectoryProfile[]; taxonomies?: DirectoryTaxonomies; onCreated: () => void }) {
  const [profileId, setProfileId] = useState('');
  const [categoryId, setCategoryId] = useState('');
  const [title, setTitle] = useState('');
  const [description, setDescription] = useState('');
  const [professionIds, setProfessionIds] = useState<string[]>([]);
  const [instrumentIds, setInstrumentIds] = useState<string[]>([]);
  const [genreIds, setGenreIds] = useState<string[]>([]);
  const [cityIds, setCityIds] = useState<string[]>([]);
  const [remote, setRemote] = useState(false);
  const [availableToTravel, setAvailableToTravel] = useState(false);
  const [startsAt, setStartsAt] = useState('');
  const [endsAt, setEndsAt] = useState('');
  const [experienceLevel, setExperienceLevel] = useState('any');
  const [compensationTypeId, setCompensationTypeId] = useState('');
  const [budgetMin, setBudgetMin] = useState('');
  const [budgetMax, setBudgetMax] = useState('');
  const [currencyId, setCurrencyId] = useState('');
  const [budgetNegotiable, setBudgetNegotiable] = useState(false);
  const [serviceOfferingId, setServiceOfferingId] = useState('');
  // ADR 0134 marketplace fields
  const [slots, setSlots] = useState('1');
  const [priceMode, setPriceMode] = useState<PriceMode | ''>('');
  const [offerDeadlineAt, setOfferDeadlineAt] = useState('');
  const [durationMinutes, setDurationMinutes] = useState('');
  const [capacity, setCapacity] = useState('');
  const [equipmentProvided, setEquipmentProvided] = useState('');
  const selectedCategory = taxonomies?.classifiedCategories.find((item) => item.id === categoryId);
  const categoryIntent = typeof selectedCategory?.metadata?.['intent'] === 'string' ? selectedCategory.metadata['intent'] : 'seeking';
  const required = taxonomyRequirements(selectedCategory);
  const selectedCompensation = taxonomies?.compensationTypes.find((item) => item.id === compensationTypeId);
  const budgetMode = typeof selectedCompensation?.metadata?.['budget'] === 'string' ? selectedCompensation.metadata['budget'] : undefined;
  const preferredCurrencyId = taxonomies?.currencies.find((item) => item.code === 'USD')?.id;
  const fallbackCurrencyId = taxonomies?.currencies[0]?.id;
  const selectedCurrencyId = firstNonEmptyString(
    currencyId,
    preferredCurrencyId,
    fallbackCurrencyId,
  );
  const selectedCurrency = taxonomies?.currencies.find((item) => item.id === selectedCurrencyId);
  const countryIds = useMemo(() => Array.from(new Set(cityIds.flatMap((id) => {
    const countryId = taxonomies?.cities.find((city) => city.id === id)?.countryId;
    return countryId ? [countryId] : [];
  }))), [cityIds, taxonomies?.cities]);
  const validationError = classifiedFormError({ required, cityIds, remote, availableToTravel, professionIds, instrumentIds, genreIds, startsAt, endsAt, compensationTypeId, budgetMode, budgetMin, budgetMax, serviceOfferingId });
  const mutation = useMutation({ mutationFn: () => {
    if (validationError) throw new Error(validationError);
    const minMinor = moneyToMinor(budgetMin, selectedCurrency?.minorUnits);
    const maxMinor = moneyToMinor(budgetMax, selectedCurrency?.minorUnits);
    return Directory.createClassified({
      authorProfileId: profileId,
      categoryId,
      title: title.trim(),
      slug: slugify(`${title}-${Date.now().toString(36)}`),
      description: description.trim(),
      professionIds,
      instrumentIds,
      genreIds,
      countryIds,
      cityIds,
      metropolitanAreaIds: [],
      onsite: cityIds.length > 0,
      remote,
      availableToTravel,
      startsAt: toIso(startsAt),
      endsAt: toIso(endsAt),
      experienceLevel,
      compensationTypeId: compensationTypeId || undefined,
      budgetMinMinor: minMinor,
      budgetMaxMinor: budgetMode === 'exact' && minMinor !== undefined ? minMinor : maxMinor,
      currencyId: minMinor !== undefined || maxMinor !== undefined ? selectedCurrencyId : undefined,
      budgetNegotiable: budgetNegotiable || selectedCompensation?.code === 'negotiable',
      serviceOfferingId: serviceOfferingId || undefined,
      slots: Math.min(100, Math.max(1, Number(slots) || 1)),
      priceMode: priceMode || undefined,
      offerDeadlineAt: toIso(offerDeadlineAt),
      terms: buildClassifiedTerms({ durationMinutes, capacity, equipmentProvided }),
    });
  }, onSuccess: onCreated });
  const basicsValid = Boolean(profileId && categoryId && title.trim().length >= 5 && description.trim().length >= 20);
  const showBudget = Boolean(compensationTypeId && budgetMode !== 'forbidden');
  const discardGuard = useDiscardChangesGuard({
    open,
    snapshot: JSON.stringify({ profileId, categoryId, title, description, professionIds, instrumentIds, genreIds, cityIds, remote, availableToTravel, startsAt, endsAt, experienceLevel, compensationTypeId, budgetMin, budgetMax, currencyId, budgetNegotiable, serviceOfferingId, slots, priceMode, offerDeadlineAt, durationMinutes, capacity, equipmentProvided }),
    onClose,
    busy: mutation.isPending,
  });
  return <><Dialog open={open} onClose={discardGuard.handleDialogClose} fullWidth maxWidth="md" {...discardGuard.interactionProps}><DialogTitle>Nueva oportunidad o clasificado</DialogTitle><DialogContent><Stack spacing={2} pt={1}><FormControl><InputLabel>Perfil que publica</InputLabel><Select label="Perfil que publica" value={profileId} onChange={(event) => setProfileId(event.target.value)}>{profiles.map((profile) => <MenuItem key={profile.id} value={profile.id}>{profile.name}</MenuItem>)}</Select></FormControl><FormControl><InputLabel>Categoría</InputLabel><Select label="Categoría" value={categoryId} onChange={(event) => setCategoryId(event.target.value)}>{(taxonomies?.classifiedCategories ?? []).filter((item) => !item.derived).map((item) => <MenuItem key={item.id} value={item.id}>{item.name}</MenuItem>)}</Select></FormControl>{required.size > 0 && <Alert severity="info">Esta categoría requiere: {Array.from(required).map(requirementLabel).join(', ')}.</Alert>}<TextField label="Título" value={title} onChange={(event) => setTitle(event.target.value)} required inputProps={{ minLength: 5, maxLength: 160 }} /><TextField label="Descripción" value={description} onChange={(event) => setDescription(event.target.value)} multiline minRows={6} required inputProps={{ minLength: 20, maxLength: 10000 }} /><TaxonomyMultiSelect label="Profesiones buscadas" items={taxonomies?.professions ?? []} values={professionIds} onChange={setProfessionIds} required={required.has('professionIds')} /><TaxonomyMultiSelect label="Instrumentos buscados" items={taxonomies?.instruments ?? []} values={instrumentIds} onChange={setInstrumentIds} required={required.has('instrumentIds')} /><TaxonomyMultiSelect label="Géneros" items={taxonomies?.genres ?? []} values={genreIds} onChange={setGenreIds} required={required.has('genreIds')} /><TaxonomyMultiSelect label="Ciudades" items={taxonomies?.cities ?? []} values={cityIds} onChange={setCityIds} required={required.has('locations')} /><Stack direction={{ xs: 'column', sm: 'row' }} gap={1}><FormControlLabel control={<Switch checked={remote} onChange={(event) => setRemote(event.target.checked)} />} label="Acepta remoto" /><FormControlLabel control={<Switch checked={availableToTravel} onChange={(event) => setAvailableToTravel(event.target.checked)} />} label="Disponible para viajar" /></Stack><Stack direction={{ xs: 'column', sm: 'row' }} gap={2}><TextField fullWidth label="Inicio" type="datetime-local" value={startsAt} onChange={(event) => setStartsAt(event.target.value)} InputLabelProps={{ shrink: true }} required={required.has('dateRange')} /><TextField fullWidth label="Fin" type="datetime-local" value={endsAt} onChange={(event) => setEndsAt(event.target.value)} InputLabelProps={{ shrink: true }} required={required.has('dateRange')} /></Stack><FormControl><InputLabel>Experiencia requerida</InputLabel><Select label="Experiencia requerida" value={experienceLevel} onChange={(event) => setExperienceLevel(event.target.value)}>{[['any','Cualquier nivel'],['beginner','Principiante'],['intermediate','Intermedio'],['advanced','Avanzado'],['professional','Profesional']].map(([value,label]) => <MenuItem key={value} value={value}>{label}</MenuItem>)}</Select></FormControl><FormControl required={required.has('compensationTypeId')}><InputLabel>Compensación</InputLabel><Select label="Compensación" value={compensationTypeId} onChange={(event) => { setCompensationTypeId(event.target.value); setBudgetMin(''); setBudgetMax(''); }}>{(taxonomies?.compensationTypes ?? []).map((item) => <MenuItem key={item.id} value={item.id}>{item.name}</MenuItem>)}</Select></FormControl>{showBudget && <Stack direction={{ xs: 'column', sm: 'row' }} gap={2}><FormControl sx={{ minWidth: 150 }}><InputLabel>Moneda</InputLabel><Select label="Moneda" value={selectedCurrencyId} onChange={(event) => setCurrencyId(event.target.value)}>{(taxonomies?.currencies ?? []).map((item) => <MenuItem key={item.id} value={item.id}>{item.code} · {item.symbol ?? item.name}</MenuItem>)}</Select></FormControl><TextField label={budgetMode === 'exact' ? 'Monto' : 'Presupuesto mínimo'} type="number" value={budgetMin} onChange={(event) => setBudgetMin(event.target.value)} inputProps={{ min: 0, step: '0.01' }} required={required.has('budget')} />{budgetMode !== 'exact' && <TextField label="Presupuesto máximo" type="number" value={budgetMax} onChange={(event) => setBudgetMax(event.target.value)} inputProps={{ min: 0, step: '0.01' }} required={budgetMode === 'range'} />}<FormControlLabel control={<Switch checked={budgetNegotiable} onChange={(event) => setBudgetNegotiable(event.target.checked)} />} label="Negociable" /></Stack>}<FormControl required={required.has('serviceOfferingId')}><InputLabel>Servicio vinculado</InputLabel><Select label="Servicio vinculado" value={serviceOfferingId} onChange={(event) => setServiceOfferingId(event.target.value)}><MenuItem value="">Sin servicio comercial</MenuItem>{(taxonomies?.serviceOfferings ?? []).map((item) => <MenuItem key={item.id} value={item.id}>{item.name}</MenuItem>)}</Select></FormControl><Divider /><Typography fontWeight={700}>{categoryIntent === 'offering' ? 'Condiciones de lo que ofreces' : 'Cómo recibirás ofertas'}</Typography><Stack direction={{ xs: 'column', sm: 'row' }} gap={2}><TextField label={categoryIntent === 'offering' ? 'Compromisos que aceptas' : 'Cupos (ofertas que aceptarás)'} type="number" value={slots} onChange={(event) => setSlots(event.target.value)} inputProps={{ min: 1, max: 100 }} sx={{ minWidth: 220 }} helperText="Al cubrir los cupos el anuncio se marca como cubierto." /><FormControl sx={{ minWidth: 220 }}><InputLabel id="classified-price-mode">Modo de precio</InputLabel><Select labelId="classified-price-mode" label="Modo de precio" value={priceMode} onChange={(event) => setPriceMode(event.target.value as PriceMode | '')}><MenuItem value="">Según presupuesto</MenuItem><MenuItem value="open">Abierto: solo recibo ofertas</MenuItem><MenuItem value="suggested" disabled={!showBudget}>Sugerido: precio de referencia negociable</MenuItem><MenuItem value="fixed" disabled={!showBudget}>Fijo: las ofertas aceptan el precio</MenuItem></Select></FormControl><TextField fullWidth label="Fecha límite para ofertar" type="datetime-local" value={offerDeadlineAt} onChange={(event) => setOfferDeadlineAt(event.target.value)} InputLabelProps={{ shrink: true }} helperText="Opcional; por defecto, el vencimiento del anuncio." /></Stack><Stack direction={{ xs: 'column', sm: 'row' }} gap={2}><TextField fullWidth label="Duración estimada (minutos)" type="number" value={durationMinutes} onChange={(event) => setDurationMinutes(event.target.value)} inputProps={{ min: 0, step: 15 }} /><TextField fullWidth label="Aforo o tamaño esperado" type="number" value={capacity} onChange={(event) => setCapacity(event.target.value)} inputProps={{ min: 0 }} /></Stack><TextField label={categoryIntent === 'offering' ? 'Qué incluye (equipo, montaje, traslado)' : 'Equipo provisto o requerido'} value={equipmentProvided} onChange={(event) => setEquipmentProvided(event.target.value)} inputProps={{ maxLength: 500 }} /><Typography variant="caption" color="text.secondary">El anuncio vence 30 días después de publicarse. Quienes respondan verán el modo de precio y podrán ofertar o contraofertar según corresponda; tú comparas las ofertas y eliges.</Typography>{basicsValid && validationError && <Alert severity="warning">{validationError}</Alert>}{mutation.error && <Alert severity="error">{friendlyErrorMessage(mutation.error)}</Alert>}</Stack></DialogContent><DialogActions><Button onClick={discardGuard.requestClose}>Cancelar</Button><Button variant="contained" onClick={() => mutation.mutate()} disabled={!basicsValid || Boolean(validationError) || mutation.isPending}>Guardar borrador</Button></DialogActions></Dialog>{discardGuard.discardDialog}</>;
}

function TaxonomyMultiSelect({ label, items, values, onChange, required = false }: { label: string; items: DirectoryTaxonomyItem[]; values: string[]; onChange: (values: string[]) => void; required?: boolean }) {
  const labelId = `directory-${slugify(label)}-label`;
  return <FormControl required={required}><InputLabel id={labelId}>{label}</InputLabel><Select labelId={labelId} multiple label={label} value={values} onChange={(event) => onChange(typeof event.target.value === 'string' ? event.target.value.split(',') : event.target.value)} renderValue={(selected) => selected.map((id) => items.find((item) => item.id === id)?.name ?? id).join(', ')}>{items.map((item) => <MenuItem key={item.id} value={item.id}>{item.name}</MenuItem>)}</Select></FormControl>;
}

export function taxonomyRequirements(item?: DirectoryTaxonomyItem): Set<string> {
  const raw = item?.requirements?.['required'];
  return new Set(Array.isArray(raw) ? raw.filter((value): value is string => typeof value === 'string') : []);
}

const REQUIREMENT_LABELS: Record<string, string> = {
  instrumentIds: 'instrumento', genreIds: 'género', professionIds: 'profesión', locations: 'ubicación',
  locationsOrRemote: 'ubicación o remoto', dateRange: 'periodo', compensationTypeId: 'compensación',
  budget: 'presupuesto', serviceOfferingId: 'servicio', expiresAt: 'vencimiento de 30 días',
};

const requirementLabel = (value: string) => REQUIREMENT_LABELS[value] ?? value;
const toIso = (value: string): string | undefined => value ? new Date(value).toISOString() : undefined;
export const moneyToMinor = (value: string, minorUnits = 2): number | undefined => {
  if (!value.trim()) return undefined;
  const amount = Number(value);
  return Number.isFinite(amount) && amount >= 0 ? Math.round(amount * (10 ** minorUnits)) : undefined;
};
export const minorToMoney = (value: number | null | undefined, minorUnits = 2): string =>
  value == null ? '' : String(value / (10 ** minorUnits));

export function classifiedFormError(input: { required: Set<string>; cityIds: string[]; remote: boolean; availableToTravel: boolean; professionIds: string[]; instrumentIds: string[]; genreIds: string[]; startsAt: string; endsAt: string; compensationTypeId: string; budgetMode?: string; budgetMin: string; budgetMax: string; serviceOfferingId: string }): string | null {
  const { required } = input;
  if (!input.cityIds.length && !input.remote && !input.availableToTravel) return 'Selecciona una ciudad, trabajo remoto o disponibilidad para viajar.';
  if (required.has('professionIds') && !input.professionIds.length) return 'Selecciona al menos una profesión.';
  if (required.has('instrumentIds') && !input.instrumentIds.length) return 'Selecciona al menos un instrumento.';
  if (required.has('genreIds') && !input.genreIds.length) return 'Selecciona al menos un género.';
  if (required.has('locations') && !input.cityIds.length) return 'Selecciona al menos una ciudad.';
  if (required.has('locationsOrRemote') && !input.cityIds.length && !input.remote) return 'Selecciona una ciudad o activa trabajo remoto.';
  if (required.has('dateRange') && (!input.startsAt || !input.endsAt)) return 'Indica el inicio y el fin de la oportunidad.';
  if (input.startsAt && input.endsAt && new Date(input.endsAt) < new Date(input.startsAt)) return 'La fecha de fin no puede preceder al inicio.';
  if (required.has('compensationTypeId') && !input.compensationTypeId) return 'Selecciona el tipo de compensación.';
  if (required.has('budget') && !input.budgetMin) return 'Indica el presupuesto.';
  if (input.budgetMode === 'range' && (!input.budgetMin || !input.budgetMax)) return 'Indica el rango completo de presupuesto.';
  if (input.budgetMin && input.budgetMax && Number(input.budgetMax) < Number(input.budgetMin)) return 'El presupuesto máximo no puede ser menor que el mínimo.';
  if (required.has('serviceOfferingId') && !input.serviceOfferingId) return 'Selecciona el servicio que ofrece el anuncio.';
  return null;
}

function buildClassifiedTerms(input: { durationMinutes: string; capacity: string; equipmentProvided: string }): Record<string, unknown> | undefined {
  const terms: Record<string, unknown> = {};
  if (input.durationMinutes.trim() && Number(input.durationMinutes) >= 0) terms['durationMinutes'] = Number(input.durationMinutes);
  if (input.capacity.trim() && Number(input.capacity) >= 0) terms['capacity'] = Number(input.capacity);
  if (input.equipmentProvided.trim()) terms['equipmentProvided'] = input.equipmentProvided.trim();
  return Object.keys(terms).length ? terms : undefined;
}

function OpportunityActionPanel({ profiles, classifieds, taxonomies, applyId, applySlug, contactId, inviteId, contextKind, onDone }: { profiles: ManagedDirectoryProfile[]; classifieds: ManagedClassified[]; taxonomies?: DirectoryTaxonomies; applyId: string | null; applySlug: string | null; contactId: string | null; inviteId: string | null; contextKind: 'profile' | 'classified' | 'application' | 'invitation'; onDone: () => void }) {
  const [profileId, setProfileId] = useState('');
  const [message, setMessage] = useState('');
  const [classifiedId, setClassifiedId] = useState('');
  const eligibleClassifieds = classifieds.filter((classified) => classified.authorProfileId === profileId && classified.status === 'published');
  useEffect(() => {
    if (classifiedId && !eligibleClassifieds.some((classified) => classified.id === classifiedId)) setClassifiedId('');
  }, [classifiedId, eligibleClassifieds]);
  const mutation = useMutation({ mutationFn: () => {
    if (contactId) return Directory.contact({ senderProfileId: profileId, targetProfileId: contactId, contextKind, contextId: contactId, message: message.trim() });
    if (inviteId) return Directory.invite({ senderProfileId: profileId, targetProfileId: inviteId, classifiedId: classifiedId || undefined, message: message.trim() });
    throw new Error('Abre un perfil o clasificado público para iniciar esta acción.');
  }, onSuccess: onDone });
  if (!applyId && !contactId && !inviteId) return <Alert severity="info">Abre un perfil o anuncio desde <Button component={RouterLink} to="/buscar">la búsqueda</Button> para ofertar, contactar o invitar.</Alert>;
  if (applyId) return <OfferForm classifiedId={applyId} classifiedSlug={applySlug} profiles={profiles} taxonomies={taxonomies} onDone={onDone} />;
  return <Paper variant="outlined" sx={{ p: 3, borderRadius: 3 }}><Stack component="form" spacing={2} onSubmit={(event: FormEvent) => { event.preventDefault(); mutation.mutate(); }}><Typography variant="h5" fontWeight={800}>{inviteId ? 'Invitar a una oportunidad' : 'Iniciar conversación'}</Typography><FormControl><InputLabel>Actuar como perfil</InputLabel><Select label="Actuar como perfil" value={profileId} onChange={(event) => setProfileId(event.target.value)}><MenuItem value="" disabled>Selecciona explícitamente un perfil</MenuItem>{profiles.map((profile) => <MenuItem key={profile.id} value={profile.id}>{profile.name}</MenuItem>)}</Select></FormControl>{inviteId && <FormControl><InputLabel>Oportunidad</InputLabel><Select label="Oportunidad" value={classifiedId} onChange={(event) => setClassifiedId(event.target.value)}><MenuItem value="">Invitación general</MenuItem>{eligibleClassifieds.map((classified) => <MenuItem key={classified.id} value={classified.id}>{classified.title}</MenuItem>)}</Select></FormControl>}<TextField label="Mensaje" multiline minRows={5} value={message} onChange={(event) => setMessage(event.target.value)} required inputProps={{ minLength: 10, maxLength: 5000 }} helperText="No incluyas teléfono ni correo si aún no quieres compartirlos." />{mutation.error && <Alert severity="error">{friendlyErrorMessage(mutation.error)}</Alert>}<Button type="submit" variant="contained" disabled={!profileId || message.trim().length < 10 || mutation.isPending}>{mutation.isPending ? 'Enviando…' : inviteId ? 'Enviar invitación' : 'Abrir conversación'}</Button></Stack></Paper>;
}
