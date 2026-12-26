import { useEffect, useRef, useState } from 'react';
import {
  Alert,
  Avatar,
  Box,
  Button,
  Chip,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  List,
  ListItem,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import PersonAddAltIcon from '@mui/icons-material/PersonAddAlt';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Link as RouterLink } from 'react-router-dom';
import { friendlyErrorMessage } from '../../api/errorMessage';
import { searchPartiesForSelector, type PartySelectorOption } from '../../api/partySelector';
import { SocialAPI } from '../../api/social';

// People search (COMMUNITY-PEOPLE-SEARCH-001): any signed-in person finds any
// other account by name from every screen and can add it as a friend there.

export const PEOPLE_SEARCH_MIN_CHARACTERS = 2;
export const PEOPLE_SEARCH_DEBOUNCE_MS = 300;
const PEOPLE_SEARCH_LIMIT = 8;

const normalizeQuery = (value: string) => value.trim().replace(/\s+/gu, ' ');
const initials = (name: string) =>
  name.split(/\s+/).filter(Boolean).slice(0, 2).map((part) => part[0]).join('').toUpperCase() || '?';

/** The text to search for once typing pauses; empty while it is too short. */
export function usePeopleSearchQuery(value: string, delay = PEOPLE_SEARCH_DEBOUNCE_MS): string {
  const normalized = normalizeQuery(value);
  const [settled, setSettled] = useState('');
  useEffect(() => {
    if (normalized.length < PEOPLE_SEARCH_MIN_CHARACTERS) {
      setSettled('');
      return undefined;
    }
    const timer = window.setTimeout(() => setSettled(normalized), delay);
    return () => window.clearTimeout(timer);
  }, [normalized, delay]);
  // Never show the previous text's results while the new text is still settling.
  return settled === normalized ? settled : '';
}

interface PeopleSearchResultsProps {
  /** The signed-in person; nothing is requested or shown without one. */
  viewerPartyId: number | null | undefined;
  /** Text to search for; nothing is requested below two characters. */
  query: string;
  /** Called when a result is opened, so a surrounding dialog can close. */
  onOpenProfile?: () => void;
  /** Shown above the list when there is at least one person. */
  heading?: string;
  /** Say so when nobody matches (a dialog does; an embedded strip stays silent). */
  announceEmpty?: boolean;
}

/** Accounts that match a name, each with its profile link and an add-friend action. */
export function PeopleSearchResults({ viewerPartyId, query: rawQuery, onOpenProfile, heading, announceEmpty = false }: PeopleSearchResultsProps) {
  const query = normalizeQuery(rawQuery);
  const qc = useQueryClient();
  const viewerId = viewerPartyId ?? null;
  const enabled = viewerId !== null && query.length >= PEOPLE_SEARCH_MIN_CHARACTERS;
  const [failure, setFailure] = useState<{ partyId: number; message: string } | null>(null);

  const people = useQuery({
    queryKey: ['people-search', viewerId, query],
    queryFn: ({ signal }) => searchPartiesForSelector({
      query,
      context: 'social_connection',
      kind: 'person',
      accountOnly: true,
      limit: PEOPLE_SEARCH_LIMIT,
      signal,
    }),
    enabled,
    staleTime: 30_000,
    retry: false,
  });
  const friends = useQuery({
    queryKey: ['social-friends', viewerId],
    queryFn: SocialAPI.listFriends,
    enabled,
    staleTime: 30_000,
  });
  const addFriend = useMutation({
    mutationFn: (person: PartySelectorOption) => SocialAPI.addFriend(person.partyId),
    onMutate: () => setFailure(null),
    onError: (error, person) => setFailure({
      partyId: person.partyId,
      message: friendlyErrorMessage(error, 'No pudimos agregar a esta persona. Inténtalo otra vez.'),
    }),
    onSettled: () => {
      for (const key of ['social-friends', 'social-following', 'social-followers', 'social-suggestions']) {
        void qc.invalidateQueries({ queryKey: [key, viewerId] });
      }
      for (const key of ['friends', 'social-following', 'social-followers']) {
        void qc.invalidateQueries({ queryKey: [key], exact: true });
      }
    },
  });

  if (!enabled) return null;
  if (people.isPending) {
    return <Typography role="status" variant="body2" color="text.secondary">Buscando personas…</Typography>;
  }
  if (people.isError) {
    // An embedded strip stays out of the way of the page's own results.
    if (!announceEmpty) return null;
    return (
      <Alert severity="error" action={<Button color="inherit" onClick={() => { void people.refetch(); }}>Reintentar</Button>}>
        {friendlyErrorMessage(people.error, 'No pudimos buscar personas. Inténtalo otra vez.')}
      </Alert>
    );
  }
  const items = people.data.items.filter((person) => person.partyId !== viewerId);
  if (items.length === 0) {
    return announceEmpty
      ? <Typography role="status" variant="body2" color="text.secondary">No encontramos personas con ese nombre.</Typography>
      : null;
  }
  const friendIds = new Set((friends.data ?? []).map((row) => row.pfFollowingId));
  const addedId = addFriend.isSuccess ? addFriend.variables.partyId : null;

  return (
    <Box component="section" aria-label={heading ?? 'Personas en TDF'}>
      {heading && <Typography component="h3" variant="subtitle1" fontWeight={700} mb={0.5}>{heading}</Typography>}
      <List disablePadding>
        {items.map((person) => {
          const isFriend = friendIds.has(person.partyId) || addedId === person.partyId;
          const adding = addFriend.isPending && addFriend.variables.partyId === person.partyId;
          return (
            <ListItem key={person.partyId} disableGutters sx={{ gap: 1.5, flexWrap: 'wrap', py: 0.75 }}>
              <Box
                component={RouterLink}
                to={`/perfil/${person.partyId}`}
                onClick={onOpenProfile}
                aria-label={`Ver perfil de ${person.displayName}`}
                sx={{
                  display: 'flex', alignItems: 'center', gap: 1.25, minWidth: 0, flex: '1 1 200px', minHeight: 44,
                  color: 'inherit', textDecoration: 'none', borderRadius: 1,
                  '&:hover': { textDecoration: 'underline' },
                  '&:focus-visible': { outline: '2px solid', outlineColor: 'primary.main', outlineOffset: 2 },
                }}
              >
                <Avatar src={person.avatarUrl ?? undefined} alt="" imgProps={{ loading: 'lazy', referrerPolicy: 'no-referrer' }} sx={{ width: 40, height: 40 }}>
                  {initials(person.displayName)}
                </Avatar>
                <Typography noWrap fontWeight={600}>{person.displayName}</Typography>
              </Box>
              {isFriend ? (
                <Chip size="small" color="success" label="Ya son amigos" />
              ) : (
                <Button
                  size="small"
                  variant="outlined"
                  startIcon={<PersonAddAltIcon />}
                  disabled={addFriend.isPending}
                  aria-busy={adding || undefined}
                  aria-label={`Agregar a ${person.displayName} como amigo`}
                  onClick={() => addFriend.mutate(person)}
                  sx={{ minHeight: 36, textTransform: 'none' }}
                >
                  {adding ? 'Agregando…' : 'Agregar amigo'}
                </Button>
              )}
              {failure?.partyId === person.partyId && (
                <Alert severity="error" sx={{ flexBasis: '100%' }}>{failure.message}</Alert>
              )}
            </ListItem>
          );
        })}
      </List>
      {people.data.nextCursor !== null && (
        <Typography variant="caption" color="text.secondary">
          Hay más personas con ese nombre. Escribe algo más para encontrarla.
        </Typography>
      )}
    </Box>
  );
}

/** The search itself: one field and its results. */
export function PeopleSearchDialog({ viewerPartyId, open, onClose }: { viewerPartyId: number; open: boolean; onClose: () => void }) {
  const [text, setText] = useState('');
  const query = usePeopleSearchQuery(text);
  const inputRef = useRef<HTMLInputElement | null>(null);
  const typed = normalizeQuery(text);
  const close = () => {
    setText('');
    onClose();
  };
  return (
    <Dialog
      open={open}
      onClose={close}
      fullWidth
      maxWidth="sm"
      aria-labelledby="people-search-title"
      TransitionProps={{ onEntered: () => inputRef.current?.focus() }}
    >
      <DialogTitle id="people-search-title">Buscar personas</DialogTitle>
      <DialogContent>
        <Stack spacing={1.5} sx={{ pt: 0.5 }}>
          <TextField
            fullWidth
            type="search"
            label="Nombre de la persona"
            value={text}
            onChange={(event) => setText(event.target.value)}
            inputRef={inputRef}
            inputProps={{ maxLength: 120, enterKeyHint: 'search' }}
            helperText="Encuentra a cualquier persona con cuenta en TDF y agrégala como amigo."
          />
          {typed.length < PEOPLE_SEARCH_MIN_CHARACTERS ? (
            <Typography variant="body2" color="text.secondary">Escribe al menos dos letras del nombre.</Typography>
          ) : query === '' ? (
            <Typography role="status" variant="body2" color="text.secondary">Buscando personas…</Typography>
          ) : (
            <PeopleSearchResults viewerPartyId={viewerPartyId} query={query} onOpenProfile={close} announceEmpty />
          )}
        </Stack>
      </DialogContent>
      <DialogActions sx={{ px: 3, pb: 2, justifyContent: 'space-between', flexWrap: 'wrap', gap: 1 }}>
        <Button
          component={RouterLink}
          to={typed ? `/buscar?q=${encodeURIComponent(typed)}` : '/buscar'}
          onClick={close}
          sx={{ textTransform: 'none' }}
        >
          Buscar artistas, bandas y eventos
        </Button>
        <Button onClick={close}>Cerrar</Button>
      </DialogActions>
    </Dialog>
  );
}
