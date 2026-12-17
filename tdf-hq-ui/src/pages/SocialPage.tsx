import UserProfileLink from '../components/UserProfileLink';
import { useTranslation } from 'react-i18next';
import { friendlyErrorMessage } from '../api/errorMessage';
import SocialWorkspace from '../features/social/SocialWorkspace';
import { logger } from '../utils/logger';
import { useEffect, useMemo, useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import {
  Alert,
  Box,
  Button,
  Card,
  CardContent,
  Chip,
  CircularProgress,
  Divider,
  Stack,
  Tab,
  Tabs,
  TextField,
  Tooltip,
  Typography,
} from '@mui/material';
import PersonAddAltIcon from '@mui/icons-material/PersonAddAlt';
import PersonOffIcon from '@mui/icons-material/PersonOff';
import ChatBubbleOutlineIcon from '@mui/icons-material/ChatBubbleOutline';
import RefreshIcon from '@mui/icons-material/Refresh';
import QrCodeScannerIcon from '@mui/icons-material/QrCodeScanner';
import ContentCopyIcon from '@mui/icons-material/ContentCopy';
import LinkIcon from '@mui/icons-material/Link';
import OpenInNewIcon from '@mui/icons-material/OpenInNew';
import { Link as RouterLink } from 'react-router-dom';
import { Fans } from '../api/fans';
import { EmptyState } from '../components/PageShell';
import GroupIcon from '@mui/icons-material/Group';
import { SocialAPI } from '../api/social';
import { suggestionReasonLabel } from '../features/social/suggestionReason';
import type { PartyFollowDTO, SocialPartyProfileDTO } from '../api/types';
import type { PartySelectorOption } from '../api/partySelector';
import { UserSelector } from '../components/party-selector/PartySelector';
import { useSession } from '../session/SessionContext';
import { buildVCardSharePayload, parseVCardPayload } from '../utils/vcard';
import { useDocumentTitle } from '../hooks/useDocumentTitle';
import ConfirmDialog from '../components/ConfirmDialog';

type TabKey = 'friends' | 'following' | 'followers';

function formatParty(byId: Map<number, SocialPartyProfileDTO>, partyId: number) {
  const party = byId.get(partyId);
  if (!party) return 'Perfil no disponible';
  return party.sppDisplayName;
}

const parsePositivePartyId = (value: string): number | null => {
  const raw = value.trim();
  if (!raw || !/^\d+$/.test(raw)) return null;
  const parsed = Number.parseInt(raw, 10);
  return Number.isSafeInteger(parsed) && parsed > 0 ? parsed : null;
};

export default function SocialPage() {
  const { session } = useSession();
  return import.meta.env.VITE_SOCIAL_V2_ENABLED === 'true'
    ? <SocialWorkspace key={session?.partyId ?? 'anonymous'} />
    : <LegacySocialPage key={session?.partyId ?? 'anonymous'} />;
}

function LegacySocialPage() {
  const { t } = useTranslation();
  useDocumentTitle('Conexiones');
  const qc = useQueryClient();
  const { session } = useSession();
  const [activeTab, setActiveTab] = useState<TabKey>('friends');
  const [friendCandidate, setFriendCandidate] = useState<PartySelectorOption | null>(null);
  const [shareName, setShareName] = useState('');
  const [shareEmail, setShareEmail] = useState('');
  const [sharePhone, setSharePhone] = useState('');
  const [shareQr, setShareQr] = useState<string | null>(null);
  const [shareQrError, setShareQrError] = useState<string | null>(null);
  const [payloadInput, setPayloadInput] = useState('');
  const [copyMessage, setCopyMessage] = useState<string | null>(null);
  const [feedback, setFeedback] = useState<{ kind: 'success' | 'error'; message: string } | null>(null);

  const sharePayload = useMemo(
    () => buildVCardSharePayload({
      name: shareName,
      email: shareEmail,
      phone: sharePhone,
      partyId: session?.partyId ?? undefined,
    }),
    [shareEmail, shareName, sharePhone, session?.partyId],
  );

  useEffect(() => {
    let cancelled = false;
    setShareQr(null);
    setShareQrError(null);
    void import('qrcode').then(({ toDataURL }) =>
      toDataURL(sharePayload, { width: 240, margin: 2 }),
    ).then((url) => {
      if (!cancelled) setShareQr(url);
    }).catch(() => {
      if (!cancelled) setShareQrError('No pudimos generar el QR.');
    });
    return () => { cancelled = true; };
  }, [sharePayload]);

  const parsedPayload = useMemo(() => {
    const trimmed = payloadInput.trim();
    if (!trimmed) return null;
    const parsed = parseVCardPayload(trimmed);
    if (parsed) return parsed;
    const numeric = parsePositivePartyId(trimmed);
    if (numeric !== null) {
      return {
        kind: 'vcard-exchange',
        partyId: numeric,
        name: null,
        email: null,
        phone: null,
        ts: Date.now(),
      };
    }
    return null;
  }, [payloadInput]);

  useEffect(() => {
    if (!feedback) return;
    const id = window.setTimeout(() => setFeedback(null), 3500);
    return () => window.clearTimeout(id);
  }, [feedback]);

  const profileUrl = useMemo(() => {
    if (typeof window === 'undefined' || !session?.partyId) return null;
    return `${window.location.origin}/perfil/${session.partyId}`;
  }, [session?.partyId]);

  const followersQuery = useQuery({
    queryKey: ['social-followers', session?.partyId],
    queryFn: SocialAPI.listFollowers,
  });
  const followingQuery = useQuery({
    queryKey: ['social-following', session?.partyId],
    queryFn: SocialAPI.listFollowing,
  });
  const friendsQuery = useQuery({
    queryKey: ['social-friends', session?.partyId],
    queryFn: SocialAPI.listFriends,
  });
  const suggestionsQuery = useQuery({
    queryKey: ['social-suggestions', session?.partyId],
    queryFn: SocialAPI.listSuggestions,
  });
  const myProfileQuery = useQuery({
    queryKey: ['fan-profile', 'social-share', session?.partyId],
    queryFn: Fans.getProfile,
    enabled: Boolean(session?.partyId),
    staleTime: 5 * 60 * 1000,
  });

  const profileIds = useMemo(() => {
    const ids = new Set<number>();
    if (session?.partyId) ids.add(session.partyId);
    followersQuery.data?.forEach((row) => ids.add(row.pfFollowerId));
    followingQuery.data?.forEach((row) => ids.add(row.pfFollowingId));
    friendsQuery.data?.forEach((row) => {
      ids.add(row.pfFollowerId);
      ids.add(row.pfFollowingId);
    });
    suggestionsQuery.data?.forEach((row) => ids.add(row.sfPartyId));
    return Array.from(ids);
  }, [
    followersQuery.data,
    followingQuery.data,
    friendsQuery.data,
    session?.partyId,
    suggestionsQuery.data,
  ]);

  const profilesQuery = useQuery({
    queryKey: ['social-profiles', session?.partyId, profileIds],
    queryFn: () => SocialAPI.listProfiles(profileIds),
    enabled: profileIds.length > 0,
    staleTime: 5 * 60 * 1000,
  });

  const byId = useMemo(() => {
    const map = new Map<number, SocialPartyProfileDTO>();
    (profilesQuery.data ?? []).forEach((profile) => {
      map.set(profile.sppPartyId, profile);
    });
    return map;
  }, [profilesQuery.data]);


  useEffect(() => {
    const profileDisplayName = myProfileQuery.data?.fpDisplayName?.trim();
    const defaultName =
      (profileDisplayName !== '' ? profileDisplayName : undefined) ?? session?.displayName ?? '';
    const defaultEmail = session?.username?.includes('@') ? session.username : '';
    setShareName((prev) => (prev.trim() ? prev : defaultName));
    setShareEmail((prev) => (prev.trim() ? prev : defaultEmail));
  }, [myProfileQuery.data?.fpDisplayName, session?.displayName, session?.username]);

  const invalidateAll = () => {
    void qc.invalidateQueries({ queryKey: ['social-followers', session?.partyId] });
    void qc.invalidateQueries({ queryKey: ['social-following', session?.partyId] });
    void qc.invalidateQueries({ queryKey: ['social-friends', session?.partyId] });
    void qc.invalidateQueries({ queryKey: ['social-suggestions', session?.partyId] });
  };

  const addMutation = useMutation<void, Error, number | undefined, {
    previousFriends: PartyFollowDTO[] | undefined;
    previousFollowing: PartyFollowDTO[] | undefined;
    previousSuggestions: { sfPartyId: number; sfMutualCount: number }[] | undefined;
  }>({
    mutationFn: async (targetId) => {
      const numeric =
        (typeof targetId === 'number' && Number.isSafeInteger(targetId) && targetId > 0 ? targetId : null)
        ?? null;
      if (numeric === null) throw new Error('Selecciona una persona para conectar.');
      await SocialAPI.addFriend(numeric);
    },
    onMutate: async (targetId) => {
      const numeric =
        (typeof targetId === 'number' && Number.isSafeInteger(targetId) && targetId > 0 ? targetId : null)
        ?? null;
      if (numeric === null) return { previousFriends: undefined, previousFollowing: undefined, previousSuggestions: undefined };
      await qc.cancelQueries({ queryKey: ['social-friends', session?.partyId] });
      await qc.cancelQueries({ queryKey: ['social-following', session?.partyId] });
      await qc.cancelQueries({ queryKey: ['social-suggestions', session?.partyId] });
      const previousFriends = qc.getQueryData<PartyFollowDTO[]>(['social-friends', session?.partyId]);
      const previousFollowing = qc.getQueryData<PartyFollowDTO[]>(['social-following', session?.partyId]);
      const previousSuggestions = qc.getQueryData<{ sfPartyId: number; sfMutualCount: number }[]>(['social-suggestions', session?.partyId]);
      const now = new Date().toISOString();
      const myId = session?.partyId ?? 0;
      qc.setQueryData<PartyFollowDTO[]>(['social-friends', session?.partyId], (old) => [
        ...(old ?? []),
        { pfFollowerId: myId, pfFollowingId: numeric, pfViaNfc: false, pfStartedAt: now },
      ]);
      qc.setQueryData<PartyFollowDTO[]>(['social-following', session?.partyId], (old) => [
        ...(old ?? []),
        { pfFollowerId: myId, pfFollowingId: numeric, pfViaNfc: false, pfStartedAt: now },
      ]);
      qc.setQueryData<{ sfPartyId: number; sfMutualCount: number }[]>(
        ['social-suggestions', session?.partyId],
        (old) => (old ?? []).filter((s) => s.sfPartyId !== numeric),
      );
      return { previousFriends, previousFollowing, previousSuggestions };
    },
    onSuccess: () => {
      setFriendCandidate(null);
      setFeedback({ kind: 'success', message: 'Listo, conexión agregada.' });
    },
    onError: (err, _targetId, context) => {
      if (context?.previousFriends !== undefined) qc.setQueryData(['social-friends', session?.partyId], context.previousFriends);
      if (context?.previousFollowing !== undefined) qc.setQueryData(['social-following', session?.partyId], context.previousFollowing);
      if (context?.previousSuggestions !== undefined) qc.setQueryData(['social-suggestions', session?.partyId], context.previousSuggestions);
      setFeedback({ kind: 'error', message: friendlyErrorMessage(err) });
    },
    onSettled: () => {
      invalidateAll();
    },
  });

  const [pendingRemoval, setPendingRemoval] = useState<{ targetId: number; label: string; isFriend: boolean } | null>(null);
  const removeMutation = useMutation({
    mutationFn: (targetId: number) => SocialAPI.removeFriend(targetId),
    onMutate: async (targetId) => {
      await qc.cancelQueries({ queryKey: ['social-friends', session?.partyId] });
      await qc.cancelQueries({ queryKey: ['social-following', session?.partyId] });
      await qc.cancelQueries({ queryKey: ['social-followers', session?.partyId] });
      const previousFriends = qc.getQueryData<PartyFollowDTO[]>(['social-friends', session?.partyId]);
      const previousFollowing = qc.getQueryData<PartyFollowDTO[]>(['social-following', session?.partyId]);
      const previousFollowers = qc.getQueryData<PartyFollowDTO[]>(['social-followers', session?.partyId]);
      qc.setQueryData<PartyFollowDTO[]>(['social-friends', session?.partyId], (old) =>
        (old ?? []).filter((f) => f.pfFollowerId !== targetId && f.pfFollowingId !== targetId),
      );
      qc.setQueryData<PartyFollowDTO[]>(['social-following', session?.partyId], (old) =>
        (old ?? []).filter((f) => f.pfFollowingId !== targetId),
      );
      qc.setQueryData<PartyFollowDTO[]>(['social-followers', session?.partyId], (old) =>
        (old ?? []).filter((f) => f.pfFollowerId !== targetId),
      );
      return { previousFriends, previousFollowing, previousFollowers };
    },
    onSuccess: () => {
      setFeedback({ kind: 'success', message: 'Actualizamos tus conexiones.' });
    },
    onError: (err: Error, _targetId, context) => {
      if (context?.previousFriends !== undefined) qc.setQueryData(['social-friends', session?.partyId], context.previousFriends);
      if (context?.previousFollowing !== undefined) qc.setQueryData(['social-following', session?.partyId], context.previousFollowing);
      if (context?.previousFollowers !== undefined) qc.setQueryData(['social-followers', session?.partyId], context.previousFollowers);
      setFeedback({ kind: 'error', message: friendlyErrorMessage(err) });
    },
    onSettled: () => {
      invalidateAll();
    },
  });

  const exchangeMutation = useMutation<void, Error>({
    mutationFn: async () => {
      const target = parsedPayload?.partyId;
      if (!target) throw new Error('Ingresa un payload válido con partyId.');
      await SocialAPI.exchangeVCard(target);
    },
    onSuccess: () => {
      setPayloadInput('');
      invalidateAll();
      setFeedback({ kind: 'success', message: 'Intercambio registrado.' });
    },
    onError: (err) => setFeedback({ kind: 'error', message: friendlyErrorMessage(err) }),
  });

  const tabData: Record<TabKey, { data?: PartyFollowDTO[]; empty: string }> = {
    friends: { data: friendsQuery.data, empty: 'Aún no tienes amigos mutuos.' },
    following: { data: followingQuery.data, empty: 'No sigues a nadie todavía.' },
    followers: { data: followersQuery.data, empty: 'Aún no tienes seguidores.' },
  };

  const activeData = tabData[activeTab].data ?? [];

  const handleCopy = async (value: string | null) => {
    if (!value) return;
    if (typeof navigator === 'undefined' || !navigator.clipboard?.writeText) {
      setCopyMessage('Portapapeles no disponible');
      return;
    }
    try {
      await navigator.clipboard.writeText(value);
      setCopyMessage('Copiado');
      window.setTimeout(() => setCopyMessage(null), 1800);
    } catch (err) {
      logger.warn('No se pudo copiar', err);
      setCopyMessage('No se pudo copiar');
    }
  };

  return (
    <Box>
      <Stack spacing={2} sx={{ mb: 2 }}>
        <Stack direction="row" alignItems="center" spacing={1}>
          <Typography variant="h4" fontWeight={800}>Conexiones</Typography>
        </Stack>
        <Typography color="text.secondary">
          Administra seguidores, seguidos y amigos mutuos. Busca una cuenta TDF para agregar amigos.
        </Typography>
        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ xs: 'stretch', sm: 'center' }}>
          <Typography variant="body2" color="text.secondary" sx={{ flex: 1 }}>
            Explora eventos sociales y envía invitaciones desde la vista dedicada.
          </Typography>
          <Button
            variant="outlined"
            size="small"
            component={RouterLink}
            to="/social/eventos"
          >
            Ir a eventos
          </Button>
        </Stack>
        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ xs: 'stretch', sm: 'center' }}>
          <Box sx={{ minWidth: 260, flex: 1 }}><UserSelector
            value={friendCandidate}
            onChange={setFriendCandidate}
            field={{ label: 'Agregar amigo', helperText: 'Busca y selecciona una cuenta TDF.' }}
            search={{ context: 'social_connection', excludedPartyIds: session?.partyId ? [session.partyId] : [] }}
          /></Box>
          <Button
            variant="contained"
            startIcon={<PersonAddAltIcon />}
            onClick={() => addMutation.mutate(friendCandidate?.partyId)}
            disabled={!friendCandidate || addMutation.status === 'pending'}
          >
            Agregar
          </Button>
          <Button
            variant="outlined"
            startIcon={<RefreshIcon />}
            onClick={invalidateAll}
          >
            Refrescar
          </Button>
        </Stack>
        {(addMutation.error ?? feedback) && (
          <Alert severity={feedback?.kind === 'error' || addMutation.error ? 'error' : 'success'}>
            {addMutation.error ? friendlyErrorMessage(addMutation.error) : feedback?.message}
          </Alert>
        )}
      </Stack>

      <Stack direction={{ xs: 'column', md: 'row' }} spacing={2} sx={{ mb: 3 }}>
        <Card sx={{ flex: 1 }}>
          <CardContent>
            <Stack spacing={2}>
              <Stack direction="row" alignItems="center" justifyContent="space-between" flexWrap="wrap" gap={1}>
                <Typography variant="h6" fontWeight={800}>Comparte tu contacto</Typography>
                {profileUrl && (
                  <Button
                    size="small"
                    variant="outlined"
                    startIcon={<OpenInNewIcon />}
                    component="a"
                    href={profileUrl}
                    target="_blank"
                    rel="noreferrer"
                  >
                    Ver perfil público
                  </Button>
                )}
              </Stack>
              <Typography color="text.secondary">
                Genera un QR con tus datos básicos para intercambiar contactos rápidamente.
              </Typography>
              <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                <TextField
                  label="Nombre para mostrar"
                  value={shareName}
                  onChange={(e) => setShareName(e.target.value)}
                  fullWidth
                />
                <TextField
                  label="Correo"
                  value={shareEmail}
                  onChange={(e) => setShareEmail(e.target.value)}
                  fullWidth
                />
              </Stack>
              <TextField
                type="tel"
                label="Teléfono / WhatsApp"
                value={sharePhone}
                onChange={(e) => setSharePhone(e.target.value)}
                fullWidth
                helperText={session?.partyId
                  ? 'Tu identidad TDF se incorpora automáticamente al QR.'
                  : 'Inicia sesión para incorporar tu identidad TDF al QR.'}
              />
              <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2} alignItems="center">
                <Box
                  sx={{
                    width: 168,
                    height: 168,
                    borderRadius: 2,
                    border: '1px dashed',
                    borderColor: 'divider',
                    bgcolor: 'background.paper',
                    display: 'flex',
                    alignItems: 'center',
                    justifyContent: 'center',
                    p: 1,
                  }}
                >
                  {shareQr ? (
                    <Box component="img" src={shareQr} alt="QR de contacto" sx={{ width: '100%', height: '100%' }} />
                  ) : shareQrError ? (
                    <Typography variant="caption" color="error">{shareQrError}</Typography>
                  ) : (
                    <CircularProgress size={20} aria-label={t('auditAccessibility.generatingContactQr')} />
                  )}
                </Box>
                <Stack spacing={1} flex={1}>
                  <Typography variant="body2" color="text.secondary">
                    Escanea este QR o comparte el payload para agregar contactos rápidamente.
                  </Typography>
                  <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                    <Button
                      variant="outlined"
                      startIcon={<ContentCopyIcon />}
                      onClick={() => {
                        void handleCopy(sharePayload);
                      }}
                    >
                      Copiar payload
                    </Button>
                    {profileUrl && (
                      <Button
                        variant="text"
                        startIcon={<LinkIcon />}
                        onClick={() => {
                          void handleCopy(profileUrl);
                        }}
                      >
                        Copiar link de perfil
                      </Button>
                    )}
                  </Stack>
                  {copyMessage && (
                    <Typography variant="caption" color="text.secondary">
                      {copyMessage}
                    </Typography>
                  )}
                </Stack>
              </Stack>
            </Stack>
          </CardContent>
        </Card>

        <Card sx={{ width: { md: 360, xs: '100%' } }}>
          <CardContent>
            <Stack spacing={2}>
              <Typography variant="h6" fontWeight={800}>Registrar intercambio</Typography>
              <Typography color="text.secondary">
                Pega el texto leído desde un QR (o un party ID) y lo enviaremos como intercambio vCard.
              </Typography>
              <TextField
                label="Payload escaneado o ID"
                value={payloadInput}
                onChange={(e) => setPayloadInput(e.target.value)}
                multiline
                minRows={4}
              />
              {parsedPayload ? (
                <Stack
                  spacing={0.5}
                  sx={{
                    bgcolor: 'rgba(148,163,184,0.08)',
                    borderRadius: 1.5,
                    p: 1.25,
                    border: '1px solid',
                    borderColor: 'divider',
                  }}
                >
                  {parsedPayload.partyId && (
                    <Typography variant="body2" fontWeight={700}>
                      ID destino: {parsedPayload.partyId}
                    </Typography>
                  )}
                  {parsedPayload.name && <Typography variant="body2">Nombre: {parsedPayload.name}</Typography>}
                  {parsedPayload.email && <Typography variant="body2">Correo: {parsedPayload.email}</Typography>}
                  {parsedPayload.phone && <Typography variant="body2">Teléfono: {parsedPayload.phone}</Typography>}
                </Stack>
              ) : (
                <Typography variant="body2" color="text.secondary">
                  Esperando un payload válido...
                </Typography>
              )}
              <Button
                variant="contained"
                startIcon={<QrCodeScannerIcon />}
                onClick={() => exchangeMutation.mutate()}
                disabled={!parsedPayload?.partyId || exchangeMutation.status === 'pending'}
              >
                {exchangeMutation.status === 'pending' ? 'Enviando...' : 'Registrar intercambio'}
              </Button>
              {exchangeMutation.error && <Alert severity="error">{friendlyErrorMessage(exchangeMutation.error)}</Alert>}
            </Stack>
          </CardContent>
        </Card>
      </Stack>

      <Card sx={{ mb: 2 }}>
        <CardContent>
          <Stack spacing={1.5}>
              <Stack direction="row" alignItems="center" justifyContent="space-between">
                <Typography variant="h6" fontWeight={800}>Sugerencias de amigos</Typography>
                <Button
                  size="small"
                  variant="text"
                  startIcon={<RefreshIcon />}
                  onClick={() => {
                    void suggestionsQuery.refetch();
                  }}
                  disabled={suggestionsQuery.isFetching}
                >
                  Actualizar
                </Button>
              </Stack>
            {suggestionsQuery.error ? (
              <Alert severity="error">No pudimos cargar sugerencias. Intenta de nuevo.</Alert>
            ) : suggestionsQuery.isLoading ? (
              <Stack direction="row" spacing={1.5} alignItems="center">
                <CircularProgress size={18} aria-label={t('auditAccessibility.loadingSuggestions')} />
                <Typography color="text.secondary">Buscando conexiones...</Typography>
              </Stack>
            ) : (suggestionsQuery.data?.length ?? 0) === 0 ? (
              <EmptyState
                icon={<GroupIcon />}
                title="Sin sugerencias"
                description="No tenemos sugerencias todavía. Conecta con más personas y vuelve a intentar."
              />
            ) : (
              <Stack divider={<Divider flexItem />} spacing={1}>
                {suggestionsQuery.data?.map((suggestion) => {
                  const label = formatParty(byId, suggestion.sfPartyId);
                  return (
                    <Stack key={`suggestion-${suggestion.sfPartyId}`} direction="row" justifyContent="space-between" alignItems="center">
                      <Box>
                        <UserProfileLink partyId={suggestion.sfPartyId}><Typography variant="subtitle1" fontWeight={700}>{label}</Typography></UserProfileLink>
                        <Typography variant="body2" color="text.secondary">
                          ID #{suggestion.sfPartyId}
                        </Typography>
                        <Chip
                          label={suggestionReasonLabel(suggestion)}
                          size="small"
                          color="info"
                          sx={{ mt: 0.5 }}
                        />
                      </Box>
                      <Button
                        variant="contained"
                        size="small"
                        startIcon={<PersonAddAltIcon />}
                        onClick={() => addMutation.mutate(suggestion.sfPartyId)}
                        disabled={addMutation.status === 'pending'}
                      >
                        Conectar
                      </Button>
                    </Stack>
                  );
                })}
              </Stack>
            )}
          </Stack>
        </CardContent>
      </Card>

      <Card>
        <CardContent>
          <Tabs
            value={activeTab}
            onChange={(_e, val: TabKey) => setActiveTab(val)}
            sx={{ mb: 2 }}
          >
            <Tab label={`Amigos (${friendsQuery.data?.length ?? 0})`} value="friends" />
            <Tab label={`Siguiendo (${followingQuery.data?.length ?? 0})`} value="following" />
            <Tab label={`Seguidores (${followersQuery.data?.length ?? 0})`} value="followers" />
          </Tabs>

          {(followersQuery.isLoading || followingQuery.isLoading || friendsQuery.isLoading || profilesQuery.isLoading) ? (
            <Stack direction="row" alignItems="center" spacing={1.5} sx={{ py: 2 }}>
              <CircularProgress size={20} aria-label={t('auditAccessibility.loadingNetwork')} />
              <Typography>Cargando red social...</Typography>
            </Stack>
          ) : (
            <>
              {activeData.length === 0 ? (
                <EmptyState
                  icon={<GroupIcon />}
                  title="Vacío"
                  description={tabData[activeTab].empty}
                />
              ) : (
                <Stack divider={<Divider flexItem />} spacing={1}>
                  {activeData.map((row) => {
                    const targetId = activeTab === 'followers' ? row.pfFollowerId : row.pfFollowingId;
                    const label = formatParty(byId, targetId);
                    const since = new Date(row.pfStartedAt).toLocaleString();
                    const isFriend = friendsQuery.data?.some((f) => f.pfFollowingId === targetId) ?? false;
                    const chatHref = `/chat?partyId=${targetId}`;
                    return (
                      <Stack key={`${activeTab}-${row.pfFollowerId}-${row.pfFollowingId}`} direction="row" justifyContent="space-between" alignItems="center">
                        <Box>
                          <UserProfileLink partyId={targetId}><Typography variant="subtitle1" fontWeight={700}>{label}</Typography></UserProfileLink>
                          <Typography variant="body2" color="text.secondary">
                            ID #{targetId} · Desde {since}
                          </Typography>
                          {row.pfViaNfc && (
                            <Chip label="Intercambio NFC" size="small" color="info" sx={{ mt: 0.5 }} />
                          )}
                        </Box>
                        <Stack direction="row" spacing={1}>
                          <Tooltip title={isFriend ? 'Abrir chat' : 'Disponible solo para amigos mutuos'} disableInteractive>
                            <span>
                              <Button
                                variant="contained"
                                size="small"
                                startIcon={<ChatBubbleOutlineIcon />}
                                component={RouterLink}
                                to={chatHref}
                                disabled={!isFriend}
                              >
                                Chatear
                              </Button>
                            </span>
                          </Tooltip>
                          {activeTab !== 'followers' && (
                            <Button
                              variant="outlined"
                              size="small"
                              startIcon={<PersonOffIcon />}
                              onClick={() => setPendingRemoval({ targetId, label, isFriend })}
                              disabled={removeMutation.status === 'pending'}
                            >
                              {isFriend ? 'Eliminar amigo' : 'Dejar de seguir'}
                            </Button>
                          )}
                          <Button
                            variant="text"
                            size="small"
                            startIcon={<OpenInNewIcon />}
                            component="a"
                            href={`/perfil/${targetId}`}
                            target="_blank"
                            rel="noreferrer"
                          >
                            Ver perfil
                          </Button>
                        </Stack>
                      </Stack>
                    );
                  })}
                </Stack>
              )}
            </>
          )}
        </CardContent>
      </Card>
      <ConfirmDialog
        open={Boolean(pendingRemoval)}
        severity="danger"
        title={pendingRemoval?.isFriend ? '¿Eliminar de tus amigos?' : '¿Dejar de seguir?'}
        description={pendingRemoval?.isFriend
          ? `${pendingRemoval.label} dejará de estar entre tus amigos y ya no podrán chatear. Puedes volver a seguirle después.`
          : `Dejarás de seguir a ${pendingRemoval?.label ?? 'este contacto'}. Puedes volver a seguirle después.`}
        confirmLabel={pendingRemoval?.isFriend ? 'Eliminar amigo' : 'Dejar de seguir'}
        cancelLabel="Volver"
        onClose={() => setPendingRemoval(null)}
        onConfirm={() => {
          if (pendingRemoval) removeMutation.mutate(pendingRemoval.targetId);
          setPendingRemoval(null);
        }}
      />
    </Box>
  );
}
