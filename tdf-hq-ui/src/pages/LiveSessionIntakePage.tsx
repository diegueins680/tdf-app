import { useEffect, useMemo, useRef, useState } from 'react';
import {
  Alert,
  Autocomplete,
  Box,
  Button,
  Chip,
  Dialog,
  DialogTitle,
  DialogContent,
  DialogActions,
  Grid,
  IconButton,
  Paper,
  Stack,
  TextField,
  Typography,
  Checkbox,
  FormControlLabel,
} from '@mui/material';
import AddIcon from '@mui/icons-material/Add';
import DeleteIcon from '@mui/icons-material/Delete';
import UploadFileIcon from '@mui/icons-material/UploadFile';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Parties } from '../api/parties';
import { friendlyErrorMessage } from '../api/errorMessage';
import type { PartySelectorOption } from '../api/partySelector';
import { PartySelector } from '../components/party-selector/PartySelector';
import { submitLiveSessionIntake } from '../api/liveSessions';
import { Catalogs, type CatalogItem } from '../api/catalogs';
import { toLocalDateInputValue } from '../utils/dateOnly';
import EnrollmentSuccessDialog from '../components/EnrollmentSuccessDialog';
import { useSession } from '../session/SessionContext';
import { buildAccessibleModuleSet } from '../utils/accessControl';
import { useLocalePreferences } from '../contexts/LocalePreferencesContext';
import { LegalDisclosure } from '../components/legal/LegalDisclosure';

interface MusicianEntry {
  id: string;
  partyId?: number;
  name: string;
  email: string;
  phone: string;
  instrumentId: string;
  instagram: string;
  notes?: string;
  mode: 'existing' | 'new';
}

const emptyMusician = (): MusicianEntry => ({
  id: crypto.randomUUID(),
  name: '',
  email: '',
  phone: '',
  instrumentId: '',
  instagram: '',
  mode: 'new',
});

interface SongEntry {
  id: string;
  title: string;
  bpm: string;
  songKey: string;
  lyrics: string;
}

const parseBpm = (value: string): number | null => {
  const trimmed = value.trim();
  if (!/^\d+$/.test(trimmed)) return null;
  const parsed = Number(trimmed);
  if (!Number.isSafeInteger(parsed) || parsed <= 0) return null;
  return parsed;
};

const emptySong = (): SongEntry => ({
  id: crypto.randomUUID(),
  title: '',
  bpm: '',
  songKey: '',
  lyrics: '',
});

const asNullableString = (value?: string | null): string | null => {
  if (value == null) return null;
  const trimmed = value.trim();
  return trimmed.length > 0 ? trimmed : null;
};

export interface LiveSessionIntakeFormProps {
  variant?: 'internal' | 'public';
  accessCode?: string;
  draftOwner?: number;
  canReuseContacts?: boolean;
  /** Email from this form's verified account, never the ambient staff session. */
  contactEmailDefault?: string;
}

export function LiveSessionIntakeForm({ variant = 'internal', accessCode, draftOwner, canReuseContacts = false, contactEmailDefault = '' }: LiveSessionIntakeFormProps) {
  const [submissionKey, setSubmissionKey] = useState<string>(() => crypto.randomUUID());
  const qc = useQueryClient();
  const authority = useRef({ accessCode, generation: 0 });
  if (authority.current.accessCode !== accessCode) {
    authority.current = { accessCode, generation: authority.current.generation + 1 };
  }
  const submissionGeneration = useRef(-1);
  const submissionPending = useRef(false);
  const [abandonOpen, setAbandonOpen] = useState(false);

  const { locale } = useLocalePreferences();
  const { data: musicCatalogs, isLoading: musicCatalogsLoading } = useQuery({
    queryKey: ['catalogs', 'live-session-intake', locale],
    queryFn: () => Catalogs.listPublicBatch(
      ['genres', 'instruments'],
      { locale, page: 1, pageSize: 500 },
    ),
    staleTime: 5 * 60 * 1000,
  });
  const [bandName, setBandName] = useState('');
  const [bandDescription, setBandDescription] = useState('');
  const [primaryGenreId, setPrimaryGenreId] = useState('');
  const initialContactEmail = useRef(contactEmailDefault);
  const [contactEmail, setContactEmail] = useState(contactEmailDefault);
  const [contactPhone, setContactPhone] = useState('');
  const [sessionDate, setSessionDate] = useState(() => toLocalDateInputValue());
  const [availableDates, setAvailableDates] = useState('');
  const [acceptedTerms, setAcceptedTerms] = useState(false);
  const [musicians, setMusicians] = useState<MusicianEntry[]>([emptyMusician()]);
  const [setlist, setSetlist] = useState<SongEntry[]>([emptySong()]);
  const [riderFile, setRiderFile] = useState<File | null>(null);
  const [showSuccessDialog, setShowSuccessDialog] = useState(false);
  const termsVersion = 'TDF Live Sessions v2';
  const draftKey = draftOwner && draftOwner > 0 ? `live-session-draft:${variant}:${draftOwner}` : null;

  useEffect(() => {
    if (typeof window === 'undefined' || !draftKey) return;
    try {
      const raw = window.localStorage.getItem(draftKey);
      if (!raw) return;
      const parsed = JSON.parse(raw) as Partial<{
        submissionKey: string;
        bandName: string;
        bandDescription: string;
        primaryGenreId: string;
        contactEmail: string;
        contactPhone: string;
        sessionDate: string;
        availableDates: string;
        musicians: MusicianEntry[];
        setlist: SongEntry[];
      }>;
      if (typeof parsed.submissionKey === 'string' && /^[A-Za-z0-9_-]{16,128}$/.test(parsed.submissionKey)) {
        setSubmissionKey(parsed.submissionKey);
      }
      setBandName(parsed.bandName ?? '');
      setBandDescription(parsed.bandDescription ?? '');
      setPrimaryGenreId(parsed.primaryGenreId ?? '');
      setContactEmail(parsed.contactEmail ?? initialContactEmail.current);
      setContactPhone(parsed.contactPhone ?? '');
      setSessionDate(parsed.sessionDate ?? toLocalDateInputValue());
      setAvailableDates(parsed.availableDates ?? '');
      if (Array.isArray(parsed.musicians) && parsed.musicians.length > 0) {
        setMusicians(parsed.musicians.map((musician) => ({
          ...musician,
          instrumentId: typeof musician.instrumentId === 'string' ? musician.instrumentId : '',
        })));
      }
      if (Array.isArray(parsed.setlist) && parsed.setlist.length > 0) {
        setSetlist(parsed.setlist);
      }
    } catch {
      // ignore bad drafts
    }
  }, [draftKey]);

  useEffect(() => {
    if (typeof window === 'undefined' || !draftKey) return;
    const payload = {
      submissionKey,
      bandName,
      bandDescription,
      primaryGenreId,
      contactEmail,
      contactPhone,
      sessionDate,
      availableDates,
      musicians,
      setlist,
    };
    try {
      window.localStorage.setItem(draftKey, JSON.stringify(payload));
    } catch {
      // ignore storage errors
    }
  }, [
    submissionKey,
    draftKey,
    bandName,
    bandDescription,
    primaryGenreId,
    contactEmail,
    contactPhone,
    sessionDate,
    availableDates,
    musicians,
    setlist,
  ]);

  const genreOptions = useMemo<CatalogItem[]>(
    () => musicCatalogs?.catalogs.find((page) => page.catalog.code === 'genres')?.items ?? [],
    [musicCatalogs?.catalogs],
  );
  const instrumentOptions = useMemo<CatalogItem[]>(
    () => musicCatalogs?.catalogs.find((page) => page.catalog.code === 'instruments')?.items ?? [],
    [musicCatalogs?.catalogs],
  );
  const selectedGenreOption = useMemo(
    () => genreOptions.find((option) => option.id === primaryGenreId) ?? null,
    [genreOptions, primaryGenreId],
  );

  const mutation = useMutation({
    mutationFn: async () => {
      const generation = authority.current.generation;
      submissionGeneration.current = generation;
      setShowSuccessDialog(false);
      if (variant === 'public' && !accessCode) throw new Error('Valida tu código antes de enviar.');
      if (!bandName.trim()) {
        throw new Error('Ingresa el nombre de la banda.');
      }

      const ensuredMusicians = [];

      for (const entry of musicians) {
        if (!entry.name.trim() && !entry.partyId) continue;

        const partyId = variant === 'internal' && canReuseContacts ? entry.partyId : undefined;

        const instagramNote = asNullableString(entry.instagram)
          ? `Instagram: ${entry.instagram.trim().startsWith('@') ? entry.instagram.trim() : `@${entry.instagram.trim()}`}`
          : null;
        const phoneNote = entry.phone.trim() ? `Teléfono: ${entry.phone.trim()}` : null;
        const mergedNotes = [asNullableString(entry.notes), instagramNote, phoneNote].filter(Boolean).join(' · ') || null;

        ensuredMusicians.push({
          partyId,
          name: entry.name,
          email: asNullableString(entry.email),
          instrumentId: asNullableString(entry.instrumentId),
          notes: mergedNotes,
          isExisting: Boolean(partyId),
        });
      }

      await submitLiveSessionIntake({
        bandName,
        bandDescription: asNullableString(bandDescription),
        primaryGenreId: asNullableString(primaryGenreId),
        contactEmail: asNullableString(contactEmail),
        contactPhone: asNullableString(contactPhone),
        sessionDate: asNullableString(sessionDate),
        availabilityNotes: asNullableString(availableDates),
        acceptedTerms: true,
        termsVersion,
        musicians: ensuredMusicians,
        setlist: setlist
          .map((song, idx) => {
            const bpmValue = parseBpm(song.bpm);
            return {
              title: song.title.trim(),
              bpm: bpmValue,
              songKey: asNullableString(song.songKey),
              lyrics: asNullableString(song.lyrics),
              sortOrder: idx,
            };
          })
          .filter((song) => song.title.length > 0),
        riderFile,
      }, variant === 'public' ? accessCode : undefined, submissionKey);
      return generation;
    },
    onSettled: () => { submissionPending.current = false; },
    onSuccess: (generation) => {
      if (generation !== authority.current.generation) return;
      void qc.invalidateQueries({ queryKey: ['parties'] });
      setSubmissionKey(crypto.randomUUID());
      setAcceptedTerms(false);
      setShowSuccessDialog(true);
    },
  });

  const abandonDraft = () => {
    if (submissionPending.current || mutation.isPending) return;
    if (draftKey) window.localStorage.removeItem(draftKey);
    setSubmissionKey(crypto.randomUUID());
    setBandName(''); setBandDescription(''); setPrimaryGenreId('');
    setContactEmail(''); setContactPhone(''); setAvailableDates('');
    setSessionDate(toLocalDateInputValue());
    setMusicians([emptyMusician()]); setSetlist([emptySong()]);
    setRiderFile(null); setAcceptedTerms(false); setShowSuccessDialog(false);
    setAbandonOpen(false); mutation.reset();
    window.history.back();
  };

  const handleMusicianChange = (id: string, patch: Partial<MusicianEntry>) => {
    setMusicians((prev) => prev.map((m) => (m.id === id ? { ...m, ...patch } : m)));
  };

  const handleAddMusician = () => setMusicians((prev) => [...prev, emptyMusician()]);
  const handleRemoveMusician = (id: string) => setMusicians((prev) => prev.filter((m) => m.id !== id));

  const handleSelectParty = async (id: string, party: PartySelectorOption | null) => {
    const current = musicians.find((m) => m.id === id);

    if (!party) {
      handleMusicianChange(id, { partyId: undefined, mode: 'new', name: '', email: '', phone: '', instagram: '', notes: '' });
      return;
    }

    const basePatch: Partial<MusicianEntry> = {
      partyId: party.partyId,
      mode: 'existing',
      name: party.displayName ?? current?.name ?? '',
      email: current?.email ?? '',
      phone: current?.phone ?? '',
      instagram: current?.instagram ?? '',
      notes: current?.notes ?? '',
    };

    handleMusicianChange(id, basePatch);

    try {
      const full = await Parties.getOne(party.partyId);
      handleMusicianChange(id, {
        email: full.primaryEmail ?? basePatch.email,
        phone: full.primaryPhone ?? full.whatsapp ?? basePatch.phone,
        instagram: full.instagram ?? basePatch.instagram,
        notes: full.notes ?? basePatch.notes,
      });
    } catch (err) {
      console.error('No se pudo cargar datos completos del contacto', err);
    }
  };

  const handleSongChange = (id: string, patch: Partial<SongEntry>) => {
    setSetlist((prev) => prev.map((song) => (song.id === id ? { ...song, ...patch } : song)));
  };

  const handleAddSong = () => setSetlist((prev) => [...prev, emptySong()]);
  const handleRemoveSong = (id: string) => setSetlist((prev) => prev.filter((song) => song.id !== id));

  const riderLabel = riderFile ? `${riderFile.name} (${Math.round(riderFile.size / 1024)} KB)` : 'Subir rider técnico (PDF, DOCX)';

  return (
    <Stack
      spacing={3}
      sx={{
        minWidth: 0,
        // Native inputs (notably type="date" on Android Chrome) keep an
        // intrinsic min-content width inside the flex InputBase; let them
        // shrink to the field so nothing overflows its Paper at 360px.
        '& .MuiInputBase-root': { maxWidth: '100%' },
        '& .MuiInputBase-input': { minWidth: 0 },
      }}
    >
      <EnrollmentSuccessDialog open={showSuccessDialog && submissionGeneration.current === authority.current.generation} onClose={() => setShowSuccessDialog(false)} />
      <Box>
        <Typography variant="h4" fontWeight={700} gutterBottom>
          {variant === 'public' ? 'Aplicar a TDF Live Sessions' : 'Live Session — Datos de banda'}
        </Typography>
        <Typography variant="body1" color="text.secondary">
          Ingresa la información del proyecto, los músicos y adjunta el rider técnico.
        </Typography>
      </Box>

      {mutation.isError && submissionGeneration.current === authority.current.generation && (
        <Alert severity="error">
          {friendlyErrorMessage(mutation.error, 'Ocurrió un error inesperado.')}
        </Alert>
      )}


      <Paper sx={{ px: { xs: 1.5, sm: 3 }, py: { xs: 2, sm: 3 }, minWidth: 0 }}>
        <Stack spacing={2} useFlexGap>
          <Typography variant="h6">Proyecto</Typography>
          <Grid container spacing={2}>
            <Grid item xs={12} md={6}>
              <TextField
                label="Nombre de la banda / artista"
                value={bandName}
                onChange={(e) => setBandName(e.target.value)}
                required
                fullWidth
              />
            </Grid>
            <Grid item xs={12} md={3}>
              <Autocomplete<CatalogItem, false, false, false>
                options={genreOptions}
                loading={musicCatalogsLoading}
                value={selectedGenreOption}
                onChange={(_, value) => setPrimaryGenreId(value?.id ?? '')}
                getOptionLabel={(option) => option.name}
                isOptionEqualToValue={(option, value) => option.id === value.id}
                renderInput={(params) => (
                  <TextField
                    {...params}
                    label="Género principal"
                    placeholder="Rock, Rap, Pop..."
                  />
                )}
                noOptionsText={musicCatalogsLoading ? 'Cargando géneros…' : 'No hay géneros publicados'}
              />
            </Grid>
            <Grid item xs={12} md={3}>
              <TextField
                label="Email de contacto"
                type="email"
                value={contactEmail}
                onChange={(e) => setContactEmail(e.target.value)}
                fullWidth
              />
            </Grid>
            <Grid item xs={12} md={3}>
              <TextField
                type="tel"
                label="Teléfono de contacto"
                value={contactPhone}
                onChange={(e) => setContactPhone(e.target.value)}
                fullWidth
              />
            </Grid>
            <Grid item xs={12} md={3}>
              <TextField
                label="Fecha tentativa"
                type="date"
                value={sessionDate}
                onChange={(e) => setSessionDate(e.target.value)}
                fullWidth
                InputLabelProps={{ shrink: true }}
                inputProps={{ style: { minWidth: 0, width: '100%' } }}
              />
            </Grid>
            <Grid item xs={12} md={9}>
              <TextField
                label="Fechas tentativas / disponibilidad"
                value={availableDates}
                onChange={(e) => setAvailableDates(e.target.value)}
                placeholder="Ej: 5-8 de mayo, 12 de mayo tarde, 18 de mayo noche"
                fullWidth
                multiline
                minRows={2}
              />
            </Grid>
            <Grid item xs={12}>
              <TextField
                label="Descripción / bio del proyecto"
                value={bandDescription}
                onChange={(e) => setBandDescription(e.target.value)}
                placeholder="Influencias, historia breve, concepto del show."
                fullWidth
                multiline
                minRows={3}
              />
            </Grid>
          </Grid>
        </Stack>
      </Paper>

      <Paper sx={{ px: { xs: 1.5, sm: 3 }, py: { xs: 2, sm: 3 }, minWidth: 0 }}>
        <Stack spacing={2} useFlexGap>
          <Stack direction="row" justifyContent="space-between" alignItems="center" spacing={1} useFlexGap flexWrap="wrap">
            <Typography variant="h6">Músicos</Typography>
            <Button startIcon={<AddIcon />} variant="outlined" onClick={handleAddMusician}>
              Agregar músico
            </Button>
          </Stack>

          <Stack spacing={2} useFlexGap>
            {musicians.map((musician, idx) => (
              <Paper
                key={musician.id}
                variant="outlined"
                sx={{ px: { xs: 1.5, sm: 2 }, py: 2, minWidth: 0, borderColor: 'divider', bgcolor: 'background.paper' }}
              >
                <Stack direction="row" justifyContent="space-between" alignItems="center" sx={{ mb: 1 }}>
                  <Typography variant="subtitle1" fontWeight={600}>
                    Músico #{idx + 1}
                  </Typography>
                  {musicians.length > 1 && (
                    <IconButton
                      onClick={() => handleRemoveMusician(musician.id)}
                      size="small"
                      aria-label={`Eliminar músico ${musician.name.trim() || `#${idx + 1}`}`}
                    >
                      <DeleteIcon />
                    </IconButton>
                  )}
                </Stack>

                <Grid container spacing={2}>
                  {variant === 'internal' && canReuseContacts && <Grid item xs={12} md={6}>
                    <PartySelector
                      value={musician.partyId ? {
                        partyId: musician.partyId, partyType: 'person', displayName: musician.name || 'Contacto asignado',
                        username: null, avatarUrl: null, secondaryLabel: 'Registro existente', accountStatus: 'no-account',
                      } : null}
                      onChange={(party) => { void handleSelectParty(musician.id, party); }}
                      field={{ label: 'Seleccionar contacto existente', helperText: 'Busca por nombre o @username.' }}
                      search={{ context: 'live_session', kind: 'person', accountOnly: false }}
                    />
                  </Grid>}
                  <Grid item xs={12} md={6}>
                    <TextField
                      label="Nombre completo"
                      value={musician.name}
                      onChange={(e) => handleMusicianChange(musician.id, { name: e.target.value })}
                      required
                      fullWidth
                    />
                  </Grid>
                  <Grid item xs={12} md={3}>
                    <TextField
                      label="Email"
                      type="email"
                      value={musician.email}
                      onChange={(e) => handleMusicianChange(musician.id, { email: e.target.value })}
                      fullWidth
                    />
                  </Grid>
                  <Grid item xs={12} md={3}>
                    <TextField
                      type="tel"
                      label="Teléfono"
                      value={musician.phone}
                      onChange={(e) => handleMusicianChange(musician.id, { phone: e.target.value })}
                      fullWidth
                    />
                  </Grid>
                  <Grid item xs={12} md={3}>
                    <TextField
                      label="Instagram"
                      value={musician.instagram}
                      onChange={(e) => handleMusicianChange(musician.id, { instagram: e.target.value })}
                      placeholder="@usuario"
                      fullWidth
                    />
                  </Grid>
                  <Grid item xs={12} md={3}>
                    <Autocomplete<CatalogItem, false, false, false>
                      options={instrumentOptions}
                      loading={musicCatalogsLoading}
                      value={instrumentOptions.find((option) => option.id === musician.instrumentId) ?? null}
                      onChange={(_, value) =>
                        handleMusicianChange(musician.id, { instrumentId: value?.id ?? '' })
                      }
                      getOptionLabel={(option) => option.name}
                      isOptionEqualToValue={(option, value) => option.id === value.id}
                      renderInput={(params) => (
                        <TextField
                          {...params}
                          label="Rol en sesión (instrumento)"
                          placeholder="Voz, guitarra, batería…"
                          fullWidth
                        />
                      )}
                      noOptionsText={musicCatalogsLoading ? 'Cargando instrumentos…' : 'No hay instrumentos publicados'}
                    />
                  </Grid>
                  <Grid item xs={12}>
                    <TextField
                      label="Notas"
                      value={musician.notes ?? ''}
                      onChange={(e) => handleMusicianChange(musician.id, { notes: e.target.value })}
                      fullWidth
                      multiline
                      minRows={2}
                    />
                  </Grid>
                  {musician.partyId ? (
                    <Grid item xs={12}>
                      <Chip label="Contacto existente" color="success" size="small" />
                    </Grid>
                  ) : (
                    <Grid item xs={12}>
                      <Chip label="Se creará un contacto para esta sesión" color="info" size="small" />
                    </Grid>
                  )}
                </Grid>
              </Paper>
            ))}
          </Stack>
        </Stack>
      </Paper>

      <Paper sx={{ px: { xs: 1.5, sm: 3 }, py: { xs: 2, sm: 3 }, minWidth: 0 }}>
        <Stack spacing={2} useFlexGap>
          <Stack direction="row" justifyContent="space-between" alignItems="center" spacing={1} useFlexGap flexWrap="wrap">
            <Typography variant="h6">Setlist y canciones</Typography>
            <Button startIcon={<AddIcon />} variant="outlined" onClick={handleAddSong}>
              Agregar canción
            </Button>
          </Stack>
          <Typography variant="body2" color="text.secondary">
            Define el setlist con BPM, tonalidad y letra. Los detalles de microfonía y ruteo pueden ir en el rider adjunto.
          </Typography>

          <Stack spacing={2} useFlexGap>
            {setlist.map((song, idx) => (
              <Paper
                key={song.id}
                variant="outlined"
                sx={{ px: { xs: 1.5, sm: 2 }, py: 2, minWidth: 0, borderColor: 'divider', bgcolor: 'background.paper' }}
              >
                <Stack direction="row" justifyContent="space-between" alignItems="center" sx={{ mb: 1 }}>
                  <Typography variant="subtitle1" fontWeight={600}>
                    Canción #{idx + 1}
                  </Typography>
                  {setlist.length > 1 && (
                    <IconButton
                      onClick={() => handleRemoveSong(song.id)}
                      size="small"
                      aria-label={`Eliminar canción ${song.title.trim() || `#${idx + 1}`}`}
                    >
                      <DeleteIcon />
                    </IconButton>
                  )}
                </Stack>

                <Grid container spacing={2}>
                  <Grid item xs={12} md={6}>
                    <TextField
                      label="Título"
                      value={song.title}
                      onChange={(e) => handleSongChange(song.id, { title: e.target.value })}
                      required
                      fullWidth
                    />
                  </Grid>
                  <Grid item xs={12} md={2}>
                    <TextField
                      label="BPM"
                      type="number"
                      value={song.bpm}
                      onChange={(e) => handleSongChange(song.id, { bpm: e.target.value })}
                      inputProps={{ min: 20, max: 260 }}
                      fullWidth
                    />
                  </Grid>
                  <Grid item xs={12} md={4}>
                    <TextField
                      label="Tonalidad"
                      value={song.songKey}
                      onChange={(e) => handleSongChange(song.id, { songKey: e.target.value })}
                      placeholder="Ej: C#m, Bb, F# menor"
                      fullWidth
                    />
                  </Grid>
                  <Grid item xs={12}>
                    <TextField
                      label="Letra"
                      value={song.lyrics}
                      onChange={(e) => handleSongChange(song.id, { lyrics: e.target.value })}
                      placeholder="Pega aquí la letra completa o notas clave."
                      fullWidth
                      multiline
                      minRows={2}
                    />
                  </Grid>
                </Grid>
              </Paper>
            ))}
          </Stack>
        </Stack>
      </Paper>

      <Paper sx={{ px: { xs: 1.5, sm: 3 }, py: { xs: 2, sm: 3 }, minWidth: 0 }}>
        <Stack spacing={2} useFlexGap>
          <Typography variant="h6">Términos y logística</Typography>
          <LegalDisclosure
            id="live-session-terms"
            title="Términos de participación"
            summary={`Versión ${termsVersion}`}
          >
            <Typography variant="body2" color="text.secondary">
              Participar en las TDF Live Sessions implica autorizar el uso de audio y video grabado durante la sesión para fines
              promocionales, respetar los horarios pactados y entregar información veraz del rider técnico y los músicos.
            </Typography>
            <Typography variant="body2" color="text.secondary">
              También confirmas que tienes los derechos para interpretar y grabar el material presentado y que aceptarás la agenda
              definitiva propuesta por TDF Records según disponibilidad de salas y staff.
            </Typography>
          </LegalDisclosure>
          <FormControlLabel
            control={
              <Checkbox
                checked={acceptedTerms}
                onChange={(e) => setAcceptedTerms(e.target.checked)}
                inputProps={{ 'aria-describedby': 'live-session-terms-button' }}
              />
            }
            label={
              <Box>
                <Typography variant="body2" fontWeight={600}>
                  Acepto los términos de participación ({termsVersion})
                </Typography>
                <Typography variant="caption" color="text.secondary">
                  Lee y acepta antes de enviar. Esto sirve como constancia de consentimiento.
                </Typography>
              </Box>
            }
            sx={{ alignItems: 'flex-start' }}
          />
        </Stack>
      </Paper>

      <Paper sx={{ px: { xs: 1.5, sm: 3 }, py: { xs: 2, sm: 3 }, minWidth: 0 }}>
        <Stack spacing={1.5} useFlexGap>
          <Typography variant="h6">Rider técnico</Typography>
          <Button
            component="label"
            startIcon={<UploadFileIcon />}
            variant="outlined"
            sx={{ alignSelf: 'flex-start' }}
          >
            {riderLabel}
            <input
              type="file"
              accept=".pdf,.doc,.docx,.xlsx,.xls,.csv"
              hidden
              onChange={(e) => {
                const file = e.target.files?.[0];
                if (file) setRiderFile(file);
              }}
            />
          </Button>
          {riderFile && (
            <Typography variant="body2" color="text.secondary">
              Tamaño: {Math.round(riderFile.size / 1024)} KB
            </Typography>
          )}
        </Stack>
      </Paper>

      <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2} justifyContent="flex-end">
        <Button variant="outlined" disabled={mutation.isPending} onClick={() => {
          if (!submissionPending.current) setAbandonOpen(true);
        }}>
          Cancelar
        </Button>
        <Button
          variant="contained"
          size="large"
          onClick={() => {
            if (submissionPending.current) return;
            submissionPending.current = true;
            mutation.mutate();
          }}
          disabled={mutation.isPending || !acceptedTerms}
        >
          {mutation.isPending ? 'Guardando…' : 'Enviar Live Session'}
        </Button>
      </Stack>
      <Dialog open={abandonOpen} onClose={() => { if (!submissionPending.current) setAbandonOpen(false); }}>
        <DialogTitle>¿Descartar este borrador?</DialogTitle>
        <DialogContent>
          Se borrará el formulario local. Si ya intentaste enviarlo, una solicitud anterior podría haberse guardado:
          comprueba su estado con TDF antes de iniciar otra. Esto no elimina solicitudes guardadas.
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setAbandonOpen(false)}>Seguir editando</Button>
          <Button onClick={abandonDraft} disabled={mutation.isPending}>Descartar borrador</Button>
        </DialogActions>
      </Dialog>
    </Stack>
  );
}

export default function LiveSessionIntakePage() {
  const { session } = useSession();
  return <LiveSessionIntakeForm key={session?.partyId ?? 'anonymous'} variant="internal" draftOwner={session?.partyId} canReuseContacts={buildAccessibleModuleSet(session?.roles, session?.modules).has('crm')} />;
}
