import MarkdownText from '../components/MarkdownText';
import { useTranslation } from 'react-i18next';
import { useEffect, useMemo, useRef, useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import {
  Alert,
  Autocomplete,
  Avatar,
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
  Divider,
  IconButton,
  List,
  ListItem,
  ListItemButton,
  ListItemText,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import ChatBubbleOutlineIcon from '@mui/icons-material/ChatBubbleOutline';
import SendIcon from '@mui/icons-material/Send';
import AddCommentIcon from '@mui/icons-material/AddComment';
import RefreshIcon from '@mui/icons-material/Refresh';
import FiberManualRecordIcon from '@mui/icons-material/FiberManualRecord';
import { Link as RouterLink, useLocation, useNavigate } from 'react-router-dom';
import { EmptyState } from '../components/PageShell';
import { ChatAPI } from '../api/chat';
import ChatNotificationChannels from '../components/ChatNotificationChannels';
import { Meta } from '../api/meta';
import { SocialAPI } from '../api/social';
import LazyPaginatedList from '../components/LazyPaginatedList';
import type { ChatMessageDTO, ChatThreadDTO } from '../api/types';
import { useSession } from '../session/SessionContext';
import { countUnreadThreads, isThreadUnread, loadChatReadMap, markThreadSeen, subscribeToChatReadState } from '../utils/chatReadState';
import { friendlyErrorMessage } from '../api/errorMessage';

// Read receipts stop email/phone reminders, so a transient failure is retried
// after 1, 2, 4, 8 and 16 seconds before waiting for the next new message.
const READ_RECEIPT_RETRY_BASE_MS = 1_000;
const READ_RECEIPT_MAX_RETRIES = 5;

function formatTimestamp(value?: string | null) {
  if (!value) return '';
  const date = new Date(value);
  if (Number.isNaN(date.getTime())) return '';
  return date.toLocaleString();
}

function truncate(value: string, max: number) {
  const trimmed = value.trim();
  if (max >= trimmed.length) return trimmed;
  return `${trimmed.slice(0, max - 1)}…`;
}

interface FriendOption {
  partyId: number;
  label: string;
  subtitle: string;
}

type DraftByThread = Record<string, string>;

const SELF_CHAT_LABEL = 'Mensajes guardados';
const SELECTED_THREAD_STORAGE_KEY = 'tdf-chat-selected-thread-v1';

type ChatPageDisplayContract = Readonly<{
  threadLastMessagePreviewChars: number;
}>;

// Invariant: thread previews fit one list row and remain shorter than the full
// message bubble rendered in the active conversation pane.
const CHAT_PAGE_DISPLAY_CONTRACTS = {
  threadLastMessagePreviewChars: 8 * 8,
} as const satisfies ChatPageDisplayContract;

const parsePositiveInt = (raw: string | null | undefined): number | null => {
  const trimmed = raw?.trim() ?? '';
  if (!/^\d+$/.test(trimmed)) return null;
  const parsed = Number(trimmed);
  return Number.isSafeInteger(parsed) && parsed > 0 ? parsed : null;
};

const selectedThreadKey = (partyId: number | null) => `${SELECTED_THREAD_STORAGE_KEY}:party:${partyId ?? 0}`;

const loadSelectedThreadId = (partyId: number | null): number | null => {
  if (typeof window === 'undefined') return null;
  try {
    return parsePositiveInt(window.localStorage.getItem(selectedThreadKey(partyId)));
  } catch {
    return null;
  }
};

const storeSelectedThreadId = (threadId: number | null, partyId: number | null) => {
  if (typeof window === 'undefined') return;
  try {
    if (!threadId) {
      window.localStorage.removeItem(selectedThreadKey(partyId));
      return;
    }
    window.localStorage.setItem(selectedThreadKey(partyId), String(threadId));
  } catch {
    // ignore storage issues
  }
};

interface ThreadListItemProps {
  thread: ChatThreadDTO;
  isSelf: boolean;
  selected: boolean;
  unread: boolean;
  onSelect: (threadId: number) => void;
}

function ThreadListItem({ thread, isSelf, selected, unread, onSelect }: ThreadListItemProps) {
  const displayName = thread.ctOtherDisplayName.trim() ? thread.ctOtherDisplayName : 'Perfil no disponible';

  return (
    <ListItem disablePadding>
      <ListItemButton
        selected={selected}
        tabIndex={0}
        onClick={(event) => {
          event.currentTarget.focus();
          onSelect(thread.ctThreadId);
        }}
        sx={{ px: 2, py: 1.25 }}
      >
        <ListItemText
          primary={
            <Stack direction="row" spacing={1} alignItems="baseline" justifyContent="space-between">
              <Typography fontWeight={700} sx={{ mr: 1 }} noWrap>
                {isSelf ? SELF_CHAT_LABEL : displayName}
                {unread && <FiberManualRecordIcon sx={{ ml: 1, fontSize: 10, color: 'error.main', verticalAlign: 'middle' }} />}
              </Typography>
              <Typography variant="caption" color="text.secondary" noWrap>
                {formatTimestamp(thread.ctLastMessageAt ?? thread.ctUpdatedAt)}
              </Typography>
            </Stack>
          }
          secondary={thread.ctLastMessage
            ? truncate(thread.ctLastMessage, CHAT_PAGE_DISPLAY_CONTRACTS.threadLastMessagePreviewChars)
            : 'Sin mensajes aún'}
          secondaryTypographyProps={{ noWrap: true }}
        />
      </ListItemButton>
    </ListItem>
  );
}

interface MessageBubbleProps {
  message: ChatMessageDTO;
  myPartyId: number | null;
}

function MessageBubble({ message, myPartyId }: MessageBubbleProps) {
  const mine = myPartyId !== null && message.cmSenderPartyId === myPartyId;

  return (
    <Box
      sx={{
        display: 'flex',
        flexDirection: 'column',
        alignItems: mine ? 'flex-end' : 'flex-start',
      }}
    >
      <Box
        sx={{
          px: 2,
          py: 1.25,
          borderRadius: 2,
          maxWidth: '78%',
          bgcolor: mine ? 'primary.main' : 'rgba(148,163,184,0.14)',
          color: mine ? 'primary.contrastText' : 'text.primary',
          border: mine ? '1px solid rgba(0,0,0,0.08)' : '1px solid rgba(148,163,184,0.25)',
          whiteSpace: 'pre-wrap',
          wordBreak: 'break-word',
        }}
      >
        <MarkdownText variant="body2">{message.cmBody}</MarkdownText>
      </Box>
      <Typography variant="caption" color="text.secondary" sx={{ mt: 0.25, textAlign: mine ? 'right' : 'left' }}>
        {formatTimestamp(message.cmCreatedAt)}
      </Typography>
    </Box>
  );
}

export default function ChatPage() {
  const { session } = useSession();
  return <ChatWorkspace key={session?.partyId ?? 'signed-out'} />;
}

function ChatWorkspace() {
  const { t } = useTranslation();
  const qc = useQueryClient();
  const { session } = useSession();
  const location = useLocation();
  const navigate = useNavigate();
  const myPartyId = session?.partyId ?? null;
  const requestedThread = new URLSearchParams(location.search).get('threadId');
  const [selectedThreadId, setSelectedThreadId] = useState(() => requestedThread === null
    ? loadSelectedThreadId(myPartyId) : parsePositiveInt(requestedThread));
  const [draftByThread, setDraftByThread] = useState({} as DraftByThread);
  const [newChatOpen, setNewChatOpen] = useState(false);
  const [newChatInput, setNewChatInput] = useState('');
  const [newChatSelection, setNewChatSelection] = useState(null as FriendOption | null);
  const [newChatError, setNewChatError] = useState(null as string | null);
  const [bannerError, setBannerError] = useState(null as string | null);
  const [unavailableNotification, setUnavailableNotification] = useState(false);
  const [sendError, setSendError] = useState(null as string | null);
  const messagesViewportRef = useRef(null as HTMLDivElement | null);
  const [selectionNavigation, setSelectionNavigation] = useState(0);
  const revealedNavigationRef = useRef(null as number | null);
  const requestParamConsumed = useRef<string | null>(null);
  // Highest message id already reported read to the server, per account and conversation.
  const serverReadRef = useRef(new Map<string, number>());
  // A failed read receipt is retried on a timer: unchanged polls keep the same
  // data references, so nothing else would run the receipt effect again.
  const readRetryRef = useRef({ key: '', attempts: 0, timer: null as ReturnType<typeof setTimeout> | null });
  const [readRetryVersion, setReadRetryVersion] = useState(0);
  useEffect(() => () => {
    if (readRetryRef.current.timer) clearTimeout(readRetryRef.current.timer);
  }, []);
  const [readVersion, setReadVersion] = useState(0);

  useEffect(() => subscribeToChatReadState(() => setReadVersion((v) => v + 1), myPartyId ?? 0), [myPartyId]);

  const healthQuery = useQuery({
    queryKey: ['health'],
    queryFn: Meta.health,
    staleTime: 30_000,
    refetchInterval: 30_000,
  });

  const friendsQuery = useQuery({
    queryKey: ['social-friends', myPartyId],
    queryFn: SocialAPI.listFriends,
    enabled: Boolean(session?.partyId),
    staleTime: 15_000,
  });

  const friendProfilesQuery = useQuery({
    queryKey: ['social-friend-profiles', myPartyId, friendsQuery.data?.map((row) => row.pfFollowingId).sort((a, b) => a - b).join(',')],
    queryFn: () => SocialAPI.listProfiles((friendsQuery.data ?? []).map((row) => row.pfFollowingId)),
    enabled: Boolean(friendsQuery.data?.length),
    staleTime: 5 * 60_000,
  });

  const ordinaryThreadsQuery = useQuery({
    queryKey: ['chat-threads', myPartyId],
    queryFn: ChatAPI.listThreads,
    enabled: Boolean(myPartyId) && requestedThread === null,
    // Consent can change during the session provider's 30-second cache window.
    staleTime: 0,
    refetchOnMount: 'always',
    refetchInterval: 10_000,
  });

  const notificationThreadsQuery = useQuery({
    // Every navigation gets its own response, even when ChatWorkspace stays
    // mounted. Neither old cache writes nor a prior in-flight request authorize it.
    queryKey: ['chat-notification-authorization', myPartyId, location.key, requestedThread],
    queryFn: async () => {
      await qc.cancelQueries({ queryKey: ['chat-threads', myPartyId], exact: true });
      return ChatAPI.listThreads();
    },
    enabled: Boolean(myPartyId) && requestedThread !== null,
    staleTime: 0,
    gcTime: 0,
    refetchOnMount: 'always',
    refetchInterval: 10_000,
  });
  const threadsQuery = requestedThread === null ? ordinaryThreadsQuery : notificationThreadsQuery;
  const notificationAuthorizationPending = requestedThread !== null
    && (!threadsQuery.isFetchedAfterMount || !threadsQuery.isSuccess || threadsQuery.isFetching);
  const threads = useMemo(
    () => threadsQuery.isError || notificationAuthorizationPending ? [] : threadsQuery.data ?? [],
    [notificationAuthorizationPending, threadsQuery.data, threadsQuery.isError],
  );
  const readMap = useMemo(() => {
    void readVersion;
    return loadChatReadMap(myPartyId ?? 0);
  }, [myPartyId, readVersion]);

  const friendOptions: FriendOption[] = useMemo(() => {
    const profilesById = new Map((friendProfilesQuery.data ?? []).map((profile) => [profile.sppPartyId, profile]));
    const ids = new Set((friendsQuery.data ?? []).map((row) => row.pfFollowingId));
    return Array.from(ids)
      .map((partyId) => {
        const profile = profilesById.get(partyId);
        const label = profile?.sppDisplayName ?? 'Perfil no disponible';
        return { partyId, label, subtitle: 'Amigo mutuo' };
      })
      .sort((a, b) => a.label.localeCompare(b.label));
  }, [friendProfilesQuery.data, friendsQuery.data]);

  useEffect(() => {
    // A notification must not briefly open/mark another conversation as seen.
    if (requestedThread !== null || unavailableNotification) return;
    const first = threads[0];
    if (!first) return;
    if (selectedThreadId && threads.some((t) => t.ctThreadId === selectedThreadId)) return;
    setSelectedThreadId(first.ctThreadId);
  }, [requestedThread, selectedThreadId, threads, unavailableNotification]);

  const selectedThread: ChatThreadDTO | null = useMemo(() => {
    if (!selectedThreadId || unavailableNotification) return null;
    if (requestedThread !== null && parsePositiveInt(requestedThread) !== selectedThreadId) return null;
    return threads.find((t) => t.ctThreadId === selectedThreadId) ?? null;
  }, [requestedThread, selectedThreadId, threads, unavailableNotification]);

  const messagesQuery = useQuery({
    queryKey: ['chat-messages', myPartyId, selectedThreadId],
    queryFn: () => ChatAPI.listMessages(selectedThreadId!, { limit: 80 }),
    enabled: selectedThread !== null && Boolean(myPartyId)
      && (requestedThread === null || parsePositiveInt(requestedThread) === selectedThreadId),
    refetchInterval: 3_000,
  });

  const activeProfileQuery = useQuery({
    queryKey: ['social-profile', myPartyId, selectedThread?.ctOtherPartyId],
    queryFn: () => SocialAPI.getProfile(selectedThread!.ctOtherPartyId),
    enabled: selectedThread !== null && selectedThread.ctOtherPartyId !== myPartyId && !messagesQuery.isError,
    staleTime: 5 * 60_000,
  });

  // A denied/error message refetch also withdraws its cached sidebar preview and
  // the shared navigation badge. The next thread poll can recover transient errors.
  useEffect(() => {
    if (!messagesQuery.isError || !selectedThreadId) return;
    qc.setQueryData<ChatThreadDTO[]>(['chat-threads', myPartyId], (cached) =>
      cached?.filter((thread) => thread.ctThreadId !== selectedThreadId));
  }, [messagesQuery.isError, myPartyId, qc, selectedThreadId]);

  const messages: ChatMessageDTO[] = useMemo(
    () => messagesQuery.isError || !selectedThread ? [] : messagesQuery.data ?? [],
    [messagesQuery.data, messagesQuery.isError, selectedThread],
  );

  const visibleThreads = useMemo(
    () => messagesQuery.isError ? threads.filter((thread) => thread.ctThreadId !== selectedThreadId) : threads,
    [messagesQuery.isError, selectedThreadId, threads],
  );
  const unreadCount = useMemo(() => countUnreadThreads(visibleThreads, readMap, myPartyId), [myPartyId, readMap, visibleThreads]);
  const conversationAllowed = selectedThread !== null && !messagesQuery.isError && !threadsQuery.isError;

  useEffect(() => {
    if (!selectedThreadId) return;
    const viewport = messagesViewportRef.current;
    if (!viewport) return;
    // Explicit selection may reveal the conversation below the mobile list.
    // Do it instantly and only once; incoming messages must not move ancestors.
    if (revealedNavigationRef.current !== selectionNavigation && conversationAllowed && !messagesQuery.isPending) {
      revealedNavigationRef.current = selectionNavigation;
      viewport.scrollIntoView({ block: 'end', behavior: 'instant' });
    }
    // Follow messages without moving a conversation-list pointer target.
    viewport.scrollTo({ top: viewport.scrollHeight, behavior: 'smooth' });
  }, [conversationAllowed, messages.length, messagesQuery.isPending, selectedThreadId, selectionNavigation]);

  useEffect(() => {
    storeSelectedThreadId(selectedThreadId, myPartyId);
  }, [myPartyId, selectedThreadId]);

  useEffect(() => {
    if (!selectedThreadId) return;
    if (!messagesQuery.data || messagesQuery.isError || !selectedThread || selectedThread.ctOtherPartyId === myPartyId) return;
    const lastMessageAt = messages[messages.length - 1]?.cmCreatedAt ?? selectedThread?.ctLastMessageAt ?? selectedThread?.ctUpdatedAt;
    if (!lastMessageAt) return;
    markThreadSeen(selectedThreadId, lastMessageAt, myPartyId ?? 0);
    // Server-side receipt: stops email/phone reminders for what was already seen and
    // clears this conversation's bell notices. Best effort; the local mark above stays.
    const lastMessageId = messages[messages.length - 1]?.cmId;
    const readKey = `${myPartyId ?? 0}:${selectedThreadId}`;
    if (!lastMessageId || (serverReadRef.current.get(readKey) ?? 0) >= lastMessageId) return;
    serverReadRef.current.set(readKey, lastMessageId);
    const attemptKey = `${readKey}:${lastMessageId}`;
    ChatAPI.markThreadRead(selectedThreadId, lastMessageId).then(
      () => {
        if (readRetryRef.current.key === attemptKey) {
          if (readRetryRef.current.timer) clearTimeout(readRetryRef.current.timer);
          readRetryRef.current = { key: '', attempts: 0, timer: null };
        }
        void qc.invalidateQueries({ queryKey: ['notification-count'] });
        void qc.invalidateQueries({ queryKey: ['notifications'] });
      },
      () => {
        serverReadRef.current.delete(readKey);
        const previous = readRetryRef.current;
        if (previous.timer) clearTimeout(previous.timer);
        const attempts = previous.key === attemptKey ? previous.attempts + 1 : 1;
        const timer = attempts <= READ_RECEIPT_MAX_RETRIES
          ? setTimeout(
            () => setReadRetryVersion((version) => version + 1),
            Math.min(30_000, READ_RECEIPT_RETRY_BASE_MS * 2 ** (attempts - 1)),
          )
          : null;
        readRetryRef.current = { key: attemptKey, attempts, timer };
      },
    );
  }, [qc, myPartyId, readRetryVersion, messages, messagesQuery.data, messagesQuery.isError, selectedThread, selectedThread?.ctLastMessageAt, selectedThread?.ctUpdatedAt, selectedThreadId]);

  const createThreadMutation = useMutation({
    mutationFn: (otherPartyId: number) => ChatAPI.getOrCreateDmThread(otherPartyId),
    onSuccess: async (thread) => {
      setNewChatOpen(false);
      setNewChatInput('');
      setNewChatSelection(null);
      setNewChatError(null);
      setBannerError(null);
      setUnavailableNotification(false);
      await qc.invalidateQueries({ queryKey: ['chat-threads', myPartyId] });
      setSelectionNavigation((version) => version + 1);
      setSelectedThreadId(thread.ctThreadId);
    },
    onError: (err) => setNewChatError(friendlyErrorMessage(err)),
  });

  useEffect(() => {
    if (requestParamConsumed.current === location.key) return;
    if (typeof window === 'undefined') return;
    const params = new URLSearchParams(location.search);
    const rawThread = params.get('threadId');
    if (rawThread !== null) {
      // Wait for a fresh authorized list; a link never opens or creates a thread.
      if (notificationAuthorizationPending) return;
      requestParamConsumed.current = location.key;
      qc.setQueryData(['chat-threads', myPartyId], threads);
      navigate('/chat', { replace: true });
      const numeric = parsePositiveInt(rawThread);
      if (numeric === null || !threads.some((thread) => thread.ctThreadId === numeric)) {
        setUnavailableNotification(true);
        setSelectedThreadId(null);
        setBannerError('La conversación de esta notificación no está disponible.');
        return;
      }
      setBannerError(null);
      setUnavailableNotification(false);
      setSelectionNavigation((version) => version + 1);
      setSelectedThreadId(numeric);
      return;
    }
    const rawParty = params.get('partyId');
    if (!rawParty) return;
    requestParamConsumed.current = location.key;
    navigate('/chat', { replace: true });
    const numeric = parsePositiveInt(rawParty);
    if (numeric == null) {
      setBannerError('El enlace de chat no identifica un perfil disponible.');
      return;
    }
    createThreadMutation.mutate(numeric, {
      onError: (err) => setBannerError(friendlyErrorMessage(err)),
    });
  }, [createThreadMutation, location.key, location.search, myPartyId, navigate, notificationAuthorizationPending, qc, threads]);

  const sendMutation = useMutation({
    mutationFn: ({ threadId, body }: { threadId: number; body: string }) => ChatAPI.sendMessage(threadId, body),
    onSuccess: async (_message, variables) => {
      setDraftByThread((prev) => {
        return { ...prev, [String(variables.threadId)]: '' };
      });
      setSendError(null);
      setBannerError(null);
      await qc.invalidateQueries({ queryKey: ['chat-messages', myPartyId, variables.threadId] });
      await qc.invalidateQueries({ queryKey: ['chat-threads', myPartyId] });
    },
    onError: (err) => setSendError(friendlyErrorMessage(err)),
  });

  const draft = useMemo(() => {
    if (!selectedThreadId) return '';
    return draftByThread[String(selectedThreadId)] ?? '';
  }, [draftByThread, selectedThreadId]);
  const composerAriaLabel = selectedThreadId
    ? 'Escribe un mensaje'
    : 'Selecciona una conversación para escribir un mensaje';

  const updateDraft = (next: string) => {
    if (!selectedThreadId) return;
    setDraftByThread((prev) => ({ ...prev, [String(selectedThreadId)]: next }));
  };

  const handleStartChat = () => {
    setNewChatOpen(true);
    setNewChatError(null);
    setNewChatInput('');
    setNewChatSelection(null);
  };

  const handleCreateChat = () => {
    const numeric = newChatSelection?.partyId;
    if (numeric == null) {
      setNewChatError('Selecciona un amigo mutuo.');
      return;
    }
    createThreadMutation.mutate(numeric);
  };

  const handleSend = () => {
    if (!selectedThreadId || !conversationAllowed) {
      setSendError('Selecciona una conversación.');
      return;
    }
    const body = draft.trim();
    if (!body) {
      setSendError('Escribe un mensaje.');
      return;
    }
    if (sendMutation.isPending) return;
    sendMutation.mutate({ threadId: selectedThreadId, body });
  };

  const threadsLoading = threadsQuery.isLoading;
  const threadsError = threadsQuery.isError ? friendlyErrorMessage(threadsQuery.error) : null;
  const messagesLoading = messagesQuery.isLoading;
  const messagesError = messagesQuery.isError ? friendlyErrorMessage(messagesQuery.error) : null;

  const healthChip = useMemo(() => {
    if (healthQuery.isLoading) return <Chip size="small" label="API…" variant="outlined" />;
    if (healthQuery.isError) return <Chip size="small" label="API offline" color="error" variant="outlined" />;
    const status = healthQuery.data?.status ?? 'unknown';
    if (status === 'ok') return <Chip size="small" label="API online" color="success" variant="outlined" />;
    return <Chip size="small" label="API degradada" color="warning" variant="outlined" />;
  }, [healthQuery.data?.status, healthQuery.isError, healthQuery.isLoading]);

  return (
    <Box>
      <Stack direction={{ xs: 'column', md: 'row' }} spacing={2} alignItems={{ xs: 'stretch', md: 'center' }} sx={{ mb: 2 }}>
        <Box sx={{ flex: 1 }}>
          <Stack direction="row" spacing={1} alignItems="center" flexWrap="wrap" useFlexGap>
            <Typography variant="h4" fontWeight={800}>Chat</Typography>
            {healthChip}
            {unreadCount > 0 && <Chip size="small" label={`${unreadCount} sin leer`} color="error" variant="outlined" />}
          </Stack>
          <Typography color="text.secondary">
            Escríbete a ti mismo o conversa con tus amigos mutuos.
          </Typography>
        </Box>
        <Stack direction="row" spacing={1}>
          <Button
            variant="outlined"
            startIcon={<AddCommentIcon />}
            tabIndex={0}
            onClick={(event) => {
              event.currentTarget.focus();
              handleStartChat();
            }}
          >
            Nuevo chat
          </Button>
          <Button
            variant="text"
            startIcon={<RefreshIcon />}
            tabIndex={0}
            onClick={(event) => {
              event.currentTarget.focus();
              void qc.invalidateQueries({ queryKey: ['chat-threads', myPartyId] });
            }}
          >
            Refrescar
          </Button>
          <Button
            variant="text"
            startIcon={<ChatBubbleOutlineIcon />}
            tabIndex={0}
            onClick={(event) => {
              event.currentTarget.focus();
              navigate('/social');
            }}
          >
            Conexiones
          </Button>
          <ChatNotificationChannels />
        </Stack>
      </Stack>

      {bannerError && (
        <Alert
          severity="error"
          sx={{ mb: 2 }}
          action={(
            <Button
              color="inherit"
              size="small"
              tabIndex={0}
              onClick={(event) => {
                event.currentTarget.focus();
                setBannerError(null);
              }}
            >
              Cerrar
            </Button>
          )}
        >
          {bannerError}
        </Alert>
      )}

      <Stack direction={{ xs: 'column', md: 'row' }} spacing={2} sx={{ minHeight: 520 }}>
        <Card sx={{ width: { xs: '100%', md: 360 }, flexShrink: 0 }}>
          <CardContent sx={{ p: 0 }}>
            <Box sx={{ px: 2, py: 1.5 }}>
              <Typography fontWeight={700}>Conversaciones</Typography>
            </Box>
            <Divider />
            {threadsLoading ? (
              <Box sx={{ p: 2, display: 'flex', justifyContent: 'center' }}>
                <CircularProgress size={24} aria-label={t('auditAccessibility.loadingConversations')} />
              </Box>
            ) : threadsError ? (
              <Box sx={{ p: 2 }}>
                <Alert
                  severity="error"
                  action={(
                    <Button
                      color="inherit"
                      size="small"
                      tabIndex={0}
                      onClick={(event) => {
                        event.currentTarget.focus();
                        void threadsQuery.refetch();
                      }}
                    >
                      Reintentar
                    </Button>
                  )}
                >
                  {threadsError}
                </Alert>
              </Box>
            ) : threads.length === 0 ? (
              <Box sx={{ p: 2 }}>
                <EmptyState
                  icon={<ChatBubbleOutlineIcon />}
                  title="Sin conversaciones"
                  description={'No tienes conversaciones todavía. Crea una con "Nuevo chat".'}
                />
              </Box>
            ) : (
              <LazyPaginatedList
                items={visibleThreads}
                loading={threadsQuery.isFetching}
                pagination={{ itemLabel: 'conversaciones', initialRowsPerPage: 10 }}
                renderItems={(visibleThreads) => (
                  <List dense disablePadding>
                    {visibleThreads.map((t) => {
                      const unread = isThreadUnread(t, readMap, myPartyId);
                      return (
                        <ThreadListItem
                          key={t.ctThreadId}
                          thread={t}
                          isSelf={t.ctOtherPartyId === myPartyId}
                          selected={t.ctThreadId === selectedThreadId}
                          unread={unread}
                          onSelect={(threadId) => {
                            setUnavailableNotification(false);
                            setBannerError(null);
                            setSelectionNavigation((version) => version + 1);
                            setSelectedThreadId(threadId);
                            setSendError(null);
                          }}
                        />
                      );
                    })}
                  </List>
                )}
              />
            )}
          </CardContent>
        </Card>

        <Card sx={{ flex: 1, minWidth: 0 }}>
          {/* A bounded card keeps the message viewport as the scroll owner on mobile too. */}
          <CardContent sx={{ display: 'flex', flexDirection: 'column', height: 600 }}>
            <Box sx={{ mb: 1 }}>
              {selectedThread && conversationAllowed ? (() => {
                if (selectedThread.ctOtherPartyId === myPartyId) {
                  return <Typography fontWeight={800}>{SELF_CHAT_LABEL}</Typography>;
                }
                const threadDisplayName = selectedThread.ctOtherDisplayName.trim();
                const displayName = threadDisplayName === '' ? 'Perfil no disponible' : threadDisplayName;
                const profile = activeProfileQuery.data;
                const fetchedProfileName = profile?.sppDisplayName?.trim();
                const profileName = fetchedProfileName === '' || fetchedProfileName === undefined
                  ? displayName
                  : fetchedProfileName;
                const avatarUrl = profile?.sppAvatarUrl?.trim();

                return (
                  <Button
                    component={RouterLink}
                    to={`/perfil/${selectedThread.ctOtherPartyId}`}
                    color="inherit"
                    aria-label={`Abrir perfil de ${profileName}`}
                    sx={{
                      p: 0,
                      minWidth: 0,
                      textTransform: 'none',
                      justifyContent: 'flex-start',
                      borderRadius: 1,
                      '&:hover': { bgcolor: 'action.hover' },
                    }}
                  >
                    <Stack direction="row" spacing={1.25} alignItems="center">
                      <Avatar
                        src={avatarUrl === '' ? undefined : avatarUrl}
                        alt={profileName}
                        sx={{ width: 40, height: 40, bgcolor: 'primary.dark' }}
                      >
                        {profileName[0]?.toUpperCase() ?? '?'}
                      </Avatar>
                      <Typography fontWeight={800} noWrap>
                        {profileName}
                      </Typography>
                    </Stack>
                  </Button>
                );
              })() : (
                <Typography fontWeight={800} noWrap>Selecciona una conversación</Typography>
              )}
              {selectedThread && conversationAllowed && (
                <Typography variant="caption" color="text.secondary">
                  Conversación activa
                </Typography>
              )}
            </Box>
            <Divider sx={{ mb: 2 }} />

            <Box ref={messagesViewportRef} sx={{ flex: 1, overflowY: 'auto', pr: 1, minHeight: 240 }}>
              {messagesLoading ? (
                <Box sx={{ display: 'flex', justifyContent: 'center', py: 4 }}>
                  <CircularProgress size={24} aria-label={t('auditAccessibility.loadingMessages')} />
                </Box>
              ) : messagesError ? (
                <Alert
                  severity="error"
                  action={(
                    <Button
                      color="inherit"
                      size="small"
                      tabIndex={0}
                      onClick={(event) => {
                        event.currentTarget.focus();
                        void messagesQuery.refetch();
                      }}
                    >
                      Reintentar
                    </Button>
                  )}
                >
                  {messagesError}
                </Alert>
              ) : selectedThreadId && messages.length === 0 ? (
                <EmptyState
                  icon={<ChatBubbleOutlineIcon />}
                  title="Sin mensajes"
                  description="Aún no hay mensajes. Escribe el primero."
                />
              ) : (
                <Stack spacing={1.5}>
                  {messages.map((message) => (
                    <MessageBubble key={message.cmId} message={message} myPartyId={myPartyId} />
                  ))}
                  <div />
                </Stack>
              )}
            </Box>

            <Divider sx={{ my: 2 }} />
            {sendError && (
              <Alert severity="error" sx={{ mb: 1 }}>
                {sendError}
              </Alert>
            )}
            <Stack direction="row" spacing={1} alignItems="flex-end">
              <TextField
                fullWidth
                multiline
                minRows={1}
                maxRows={4}
                aria-label={composerAriaLabel}
                placeholder={selectedThreadId ? 'Escribe un mensaje…' : 'Selecciona una conversación…'}
                value={draft}
                disabled={!conversationAllowed || sendMutation.isPending}
                inputProps={{ 'aria-label': composerAriaLabel }}
                onChange={(e) => updateDraft(e.target.value)}
                onKeyDown={(e) => {
                  if (e.key === 'Enter' && !e.shiftKey) {
                    e.preventDefault();
                    handleSend();
                  }
                }}
              />
              <IconButton
                color="primary"
                aria-label="Enviar mensaje"
                tabIndex={0}
                onClick={(event) => {
                  event.currentTarget.focus();
                  handleSend();
                }}
                disabled={!conversationAllowed || sendMutation.isPending || !draft.trim()}
              >
                <SendIcon />
              </IconButton>
            </Stack>
          </CardContent>
        </Card>
      </Stack>

      <Dialog open={newChatOpen} onClose={() => setNewChatOpen(false)} maxWidth="xs" fullWidth>
        <DialogTitle>Nuevo chat</DialogTitle>
        <DialogContent>
          <Stack spacing={2} sx={{ mt: 1 }}>
            {myPartyId !== null && (
              <Button
                variant="outlined"
                onClick={() => createThreadMutation.mutate(myPartyId)}
                disabled={createThreadMutation.isPending}
              >
                {SELF_CHAT_LABEL}
              </Button>
            )}
            <Typography variant="body2" color="text.secondary">
              Busca un amigo mutuo para iniciar un chat. Si no aparece, revisa <strong>Conexiones</strong>.
            </Typography>
            <Autocomplete
              options={friendOptions}
              value={newChatSelection}
              onChange={(_e, value) => setNewChatSelection(value)}
              inputValue={newChatInput}
              onInputChange={(_e, value) => setNewChatInput(value)}
              getOptionLabel={(option) => option.label}
              renderOption={(props, option) => (
                <li {...props} key={option.partyId}>
                  <Stack sx={{ width: '100%' }}>
                    <Typography fontWeight={700} noWrap>
                      {option.label}
                    </Typography>
                    <Typography variant="caption" color="text.secondary" noWrap>
                      {option.subtitle}
                    </Typography>
                  </Stack>
                </li>
              )}
              renderInput={(params) => (
                <TextField
                  {...params}
                  label="Amigo"
                  placeholder={friendOptions.length ? 'Buscar por nombre…' : 'Agrega amigos en Conexiones'}
                  disabled={createThreadMutation.isPending}
                />
              )}
              noOptionsText={friendsQuery.isLoading ? 'Cargando amigos…' : 'No tienes amigos mutuos aún.'}
              loading={friendsQuery.isLoading || friendProfilesQuery.isLoading}
            />
            {friendOptions.length === 0 && !friendsQuery.isLoading && (
              <Alert
                severity="info"
                action={
                  <Button
                    color="inherit"
                    size="small"
                    tabIndex={0}
                    onClick={(event) => {
                      event.currentTarget.focus();
                      navigate('/social');
                    }}
                  >
                    Ir
                  </Button>
                }
              >
                Todavía no tienes amigos mutuos.
              </Alert>
            )}
            {newChatError && <Alert severity="error">{newChatError}</Alert>}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button
            tabIndex={0}
            onClick={(event) => {
              event.currentTarget.focus();
              setNewChatOpen(false);
            }}
            disabled={createThreadMutation.isPending}
          >
            Cancelar
          </Button>
          <Button
            variant="contained"
            tabIndex={0}
            onClick={(event) => {
              event.currentTarget.focus();
              handleCreateChat();
            }}
            disabled={createThreadMutation.isPending}
          >
            Crear
          </Button>
        </DialogActions>
      </Dialog>
    </Box>
  );
}
