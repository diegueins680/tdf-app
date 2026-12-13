import { useContactCreation } from '../hooks/useContactCreation';
import { useEffect, useMemo, useRef, useState, type ChangeEvent, type MouseEvent } from 'react';
import { useForm } from 'react-hook-form';
import { zodResolver } from '@hookform/resolvers/zod';
import { z } from 'zod';
import { requiredString } from '../lib/schemas';
import { useQuery, useMutation, useQueryClient, type UseQueryResult } from '@tanstack/react-query';
import { Parties } from '../api/parties';
import type { PartyDTO, PartyCreate, PartyUpdate } from '../api/types';
import {
  Typography,
  Stack,
  Paper,
  TextField,
  Button,
  Dialog,
  DialogTitle,
  DialogContent,
  DialogActions,
  IconButton,
  Chip,
  Menu,
  MenuItem,
  Table,
  TableContainer,
  TableHead,
  TableRow,
  TableCell,
  TableBody,
  Tooltip,
  Alert,
  InputAdornment,
  Box,
} from '@mui/material';
import EditIcon from '@mui/icons-material/Edit';
import SchoolIcon from '@mui/icons-material/School';
import AddIcon from '@mui/icons-material/Add';
import MoreHorizIcon from '@mui/icons-material/MoreHoriz';
import SearchIcon from '@mui/icons-material/Search';
import PersonAddAltIcon from '@mui/icons-material/PersonAddAlt';
import ClearIcon from '@mui/icons-material/Clear';
import { useNavigate } from 'react-router-dom';
import { Admin } from '../api/admin';
import { useSession } from '../session/SessionContext';
import { canAccessPath } from '../utils/accessControl';
import PartyRelatedPopover from '../components/PartyRelatedPopover';
import PageShell, { EmptyState, SkeletonCards } from '../components/PageShell';
import LazyPaginatedList from '../components/LazyPaginatedList';
import { useDocumentTitle } from '../hooks/useDocumentTitle';
import { useDiscardChangesGuard } from '../components/useDiscardChangesGuard';
import { friendlyErrorMessage } from '../api/errorMessage';

interface CreatePartyDialogProps {
  open: boolean;
  onClose: () => void;
}

function normalizeSearch(text: string): string {
  return text.normalize('NFD').replace(/[\u0300-\u036f]/g, '').toLowerCase();
}

const normalizePartyContactValue = (value?: string | null) => {
  const trimmed = value?.trim();
  if (trimmed === undefined || trimmed === '') return null;
  return trimmed;
};

const getPartyContactSummary = (party: Pick<PartyDTO, 'primaryEmail' | 'instagram'>) => {
  const contactParts = [
    normalizePartyContactValue(party.primaryEmail),
    normalizePartyContactValue(party.instagram),
  ].filter((value): value is string => Boolean(value));

  return contactParts.length > 0 ? contactParts.join(' · ') : 'Falta correo e Instagram';
};

const getSingleContactPrimaryActionLabel = ({
  canManageRoles,
  party,
}: {
  canManageRoles: boolean;
  party: Pick<PartyDTO, 'hasUserAccount' | 'primaryEmail'>;
}) => {
  if (!hasPartyPrimaryEmail(party)) return 'Completar contacto';
  if (!party.hasUserAccount) return 'Crear usuario';
  return canManageRoles ? 'Revisar acceso' : 'Editar contacto';
};

const formatPartyCountLabel = (count: number) => `${count} contacto${count === 1 ? '' : 's'}`;
const hasPartyPrimaryEmail = (party?: Pick<PartyDTO, 'primaryEmail'> | null) =>
  normalizePartyContactValue(party?.primaryEmail) != null;

const createPartySchema = z.object({
  name: requiredString('Nombre'),
  email: z.string().trim().refine(
    (value) => value === '' || /^[^\s@]+@[^\s@]+\.[^\s@]+$/.test(value),
    'Escribe un correo válido o deja el campo vacío.',
  ),
  phone: z.string().trim(),
});
type CreatePartyFormData = z.infer<typeof createPartySchema>;

export function CreatePartyDialog({ open, onClose }: CreatePartyDialogProps) {
  const qc = useQueryClient();
  const [isOrg, setIsOrg] = useState(false);
  const contactCreation = useContactCreation();
  const creationPending = useRef(false);
  const requestClose = () => { if (!creationPending.current) onClose(); };
  useEffect(() => {
    if (!open) contactCreation.reset();
  }, [open, contactCreation]);
  const { register, handleSubmit, reset, formState: { errors } } = useForm<CreatePartyFormData>({
    resolver: zodResolver(createPartySchema),
    defaultValues: { name: '', email: '', phone: '' },
  });

  const mutation = useMutation<PartyDTO, Error, PartyCreate>({
    mutationFn: (body) => contactCreation.create(body),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['parties'] });
      contactCreation.reset();
      reset();
      onClose();
    },
    onSettled: () => { creationPending.current = false; },
  });

  const onSubmit = async () => {
    if (creationPending.current) return;
    creationPending.current = true;
    await handleSubmit((data) => {
      mutation.mutate({
        cDisplayName: data.name,
        cIsOrg: isOrg,
        ...(data.email === '' ? {} : { cPrimaryEmail: data.email }),
        ...(data.phone === '' ? {} : { cPrimaryPhone: data.phone }),
      });
    }, () => { creationPending.current = false; })();
  };

  return (
    <Dialog open={open} onClose={requestClose} fullWidth maxWidth="sm">
      <DialogTitle>Nuevo contacto</DialogTitle>
      <DialogContent>
        <Stack gap={2} sx={{ mt: 1 }}>
          <TextField
            {...register('name')}
            label="Nombre"
            required
            error={Boolean(errors.name)}
            helperText={errors.name?.message}
          />
          <TextField
            {...register('email')}
            label="Correo (opcional)"
            type="email"
            error={Boolean(errors.email)}
            helperText={errors.email?.message ?? 'Sirve como contacto principal y para crearle un usuario después.'}
          />
          <TextField
            {...register('phone')}
            label="Teléfono (opcional)"
            type="tel"
          />
          <Typography variant="body2" color="text.secondary">
            {`Tipo actual: ${isOrg ? 'Empresa' : 'Persona'}. Usa Persona para individuos y Empresa para bandas, sellos o negocios.`}
          </Typography>
          <Button
            variant="outlined"
            onClick={() => setIsOrg((prev) => !prev)}
            sx={{ alignSelf: 'flex-start' }}
          >
            {isOrg ? 'Cambiar a persona' : 'Cambiar a empresa'}
          </Button>
          {mutation.isError && mutation.error && (
            <Alert severity="error">{friendlyErrorMessage(mutation.error)}</Alert>
          )}
        </Stack>
      </DialogContent>
      <DialogActions>
        <Button onClick={requestClose} disabled={mutation.isPending}>Cancelar</Button>
        <Button
          onClick={() => {
            void onSubmit();
          }}
          variant="contained"
          disabled={mutation.isPending}
        >
          Crear
        </Button>
      </DialogActions>
    </Dialog>
  );
}

interface EditPartyDialogProps {
  party: PartyDTO | null;
  open: boolean;
  onClose: () => void;
}

function EditPartyDialog({ party, open, onClose }: EditPartyDialogProps) {
  const qc = useQueryClient();
  const [instagram, setInstagram] = useState(party?.instagram ?? '');
  const [phone, setPhone] = useState(party?.primaryPhone ?? '');
  const [displayName, setDisplayName] = useState(party?.displayName ?? '');
  const [email, setEmail] = useState(party?.primaryEmail ?? '');
  const [notes, setNotes] = useState(party?.notes ?? '');

  useEffect(() => {
    setInstagram(party?.instagram ?? '');
    setPhone(party?.primaryPhone ?? '');
    setDisplayName(party?.displayName ?? '');
    setEmail(party?.primaryEmail ?? '');
    setNotes(party?.notes ?? '');
  }, [party, open]);

  const mutation = useMutation<PartyDTO, Error, PartyUpdate>({
    mutationFn: (body) => {
      if (!party) {
        return Promise.reject(new Error('Contacto no disponible'));
      }
      return Parties.update(party.partyId, body);
    },
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['parties'] });
      onClose();
    },
  });
  const resetMutation = mutation.reset;

  useEffect(() => {
    resetMutation();
  }, [party, open, resetMutation]);

  const guard = useDiscardChangesGuard({
    open,
    snapshot: JSON.stringify({ instagram, phone, displayName, email, notes }),
    onClose,
    busy: mutation.isPending,
  });

  return (
    <>
    <Dialog open={open} onClose={guard.handleDialogClose} fullWidth maxWidth="sm" {...guard.interactionProps}>
      <DialogTitle>Editar {party?.displayName}</DialogTitle>
      <DialogContent>
        <Stack gap={2} sx={{ mt: 1 }}>
          <TextField label="Nombre para mostrar" value={displayName} onChange={(e) => setDisplayName(e.target.value)} />
          <TextField
            label="Correo"
            type="email"
            value={email}
            onChange={(e) => setEmail(e.target.value)}
            helperText="Se usa como contacto principal y para crear accesos de usuario. Guarda un correo aquí y luego aparecerá Crear usuario en Acciones."
          />
          <TextField label="Instagram" value={instagram} onChange={(e) => setInstagram(e.target.value)} />
          <TextField type="tel" label="Teléfono" value={phone} onChange={(e) => setPhone(e.target.value)} />
          <TextField
            label="Notas"
            value={notes}
            onChange={(e) => setNotes(e.target.value)}
            multiline
            minRows={3}
            helperText="Historial de seguimiento del contacto. Agrega nuevas entradas sin borrar las anteriores."
          />
          {mutation.isError && (
            <Alert severity="error">
              No se guardaron los cambios: {friendlyErrorMessage(mutation.error)}
            </Alert>
          )}
        </Stack>
      </DialogContent>
      <DialogActions>
        <Button onClick={guard.requestClose}>Cancelar</Button>
        <Button
          onClick={() => {
            // Send only the fields edited in this dialog: the backend keeps any omitted
            // field, so a save never restores stale values another editor changed meanwhile.
            const changes: PartyUpdate = {};
            if (displayName !== (party?.displayName ?? '')) changes.uDisplayName = displayName;
            // An empty string clears the stored email; null would be stripped from the request.
            if (email !== (party?.primaryEmail ?? '')) changes.uPrimaryEmail = email.trim();
            if (instagram !== (party?.instagram ?? '')) changes.uInstagram = instagram;
            if (phone !== (party?.primaryPhone ?? '')) changes.uPrimaryPhone = phone;
            if (notes !== (party?.notes ?? '')) changes.uNotes = notes;
            if (Object.keys(changes).length === 0) {
              onClose();
              return;
            }
            mutation.mutate(changes);
          }}
          variant="contained"
          disabled={mutation.isPending}
        >
          Guardar
        </Button>
      </DialogActions>
    </Dialog>
    {guard.discardDialog}
    </>
  );
}

interface CreateUserFromPartyDialogProps {
  party: PartyDTO | null;
  open: boolean;
  onClose: () => void;
}

function CreateUserFromPartyDialog({ party, open, onClose }: CreateUserFromPartyDialogProps) {
  const qc = useQueryClient();
  const [username, setUsername] = useState('');
  const [email, setEmail] = useState('');
  const [error, setError] = useState<string | null>(null);
  const [success, setSuccess] = useState<string | null>(null);
  const [loading, setLoading] = useState(false);

  useEffect(() => {
    setUsername('');
    setEmail(party?.primaryEmail ?? '');
    setError(null);
    setSuccess(null);
  }, [party, open]);

  const needsPrimaryEmail = !hasPartyPrimaryEmail(party);
  const trimmedEmail = email.trim();
  const usernameHelperText = trimmedEmail
    ? `Déjalo vacío para usar ${trimmedEmail} como usuario de acceso.`
    : 'Déjalo vacío y usaremos el correo del contacto cuando lo completes arriba.';

  const handleCreateUser = async () => {
    if (!party) return;
    const trimmedEmail = email.trim();
    if (!trimmedEmail) {
      setError('Necesitas ingresar un correo principal para crear el usuario.');
      return;
    }
    try {
      setLoading(true);
      setError(null);
      if (trimmedEmail !== (party.primaryEmail ?? '')) {
        await Parties.update(party.partyId, { uPrimaryEmail: trimmedEmail });
      }
      await Admin.createUser({
        partyId: party.partyId,
        username: username.trim() || undefined,
      });
      setSuccess('Se creó la cuenta y se envió la contraseña temporal por correo.');
      await qc.invalidateQueries({ queryKey: ['parties'] });
    } catch (err) {
      setError(friendlyErrorMessage(err, 'No se pudo crear el usuario'));
    } finally {
      setLoading(false);
    }
  };

  return (
    <Dialog open={open} onClose={onClose} fullWidth maxWidth="sm">
      <DialogTitle>
        {needsPrimaryEmail ? 'Completar correo y crear usuario' : 'Crear usuario'}
        {party?.displayName ? ` para ${party.displayName}` : ''}
      </DialogTitle>
      <DialogContent>
        <Stack gap={2} sx={{ mt: 1 }}>
          <TextField
            label="Correo del contacto"
            type="email"
            value={email}
            onChange={(e) => setEmail(e.target.value)}
            helperText={needsPrimaryEmail
              ? 'Este correo se guardará en el contacto y se usará para enviar la contraseña temporal.'
              : 'Se actualiza en el contacto antes de crear la cuenta.'}
            required
            fullWidth
          />
          <TextField
            label="Usuario (opcional)"
            value={username}
            onChange={(e) => setUsername(e.target.value)}
            helperText={usernameHelperText}
            placeholder={trimmedEmail || 'Se completará con el correo principal'}
            fullWidth
          />
          <Alert severity="info">
            La cuenta se crea sin asignaciones administrativas. Los roles se solicitan después en Roles y permisos
            mediante revisión y aprobación separada.
          </Alert>
          {error && <Alert severity="error">{error}</Alert>}
          {success && <Alert severity="success">{success}</Alert>}
          <Alert severity="info">
            El usuario recibirá un correo con una contraseña temporal y podrá iniciar sesión usando su correo o usuario.
          </Alert>
        </Stack>
      </DialogContent>
      <DialogActions>
        {success ? (
          <Button variant="contained" onClick={onClose}>
            Cerrar
          </Button>
        ) : (
          <>
            <Button onClick={onClose} disabled={loading}>
              Cancelar
            </Button>
            <Button variant="contained" onClick={() => void handleCreateUser()} disabled={loading}>
              {loading ? 'Creando...' : needsPrimaryEmail ? 'Guardar correo y crear usuario' : 'Crear usuario'}
            </Button>
          </>
        )}
      </DialogActions>
    </Dialog>
  );
}

export default function PartiesPage() {
  useDocumentTitle('CRM / Contactos');
  const navigate = useNavigate();
  const { session } = useSession();
  const partiesQuery: UseQueryResult<PartyDTO[], Error> = useQuery<PartyDTO[], Error>({
    queryKey: ['parties'],
    queryFn: Parties.list,
  });
  const parties = useMemo<PartyDTO[]>(() => partiesQuery.data ?? [], [partiesQuery.data]);
  const [editing, setEditing] = useState<PartyDTO | null>(null);
  const [createOpen, setCreateOpen] = useState(false);
  const [search, setSearch] = useState('');
  const [userDialogParty, setUserDialogParty] = useState<PartyDTO | null>(null);
  const [relatedParty, setRelatedParty] = useState<PartyDTO | null>(null);
  const [relatedAnchor, setRelatedAnchor] = useState<HTMLElement | null>(null);
  const [actionsMenuTarget, setActionsMenuTarget] = useState<{
    anchorEl: HTMLElement;
    party: PartyDTO;
  } | null>(null);
  const canManageRoles = canAccessPath('/configuracion/roles-permisos', session?.roles, session?.modules);
  const hasContacts = parties.length > 0;
  const trimmedSearch = search.trim();
  const showInitialLoadingState = partiesQuery.isLoading && partiesQuery.data == null;

  const filtered = useMemo(() => {
    const term = normalizeSearch(trimmedSearch);
    if (!term) return parties;
    return parties.filter((party) => {
      const haystack = normalizeSearch(
        [party.displayName, party.primaryEmail ?? '', party.instagram ?? ''].join(' '),
      );
      return haystack.includes(term);
    });
  }, [parties, trimmedSearch]);
  const showSearchField = !showInitialLoadingState && (parties.length > 1 || trimmedSearch !== '');
  const showClearSearchAction = showSearchField && trimmedSearch !== '';
  const showSearchEmptyState = !partiesQuery.isLoading && hasContacts && filtered.length === 0 && trimmedSearch !== '';
  const showSingleContactSummary = !partiesQuery.isLoading && filtered.length === 1;
  const singleContact = showSingleContactSummary ? (filtered[0] ?? null) : null;
  const showTableGuidance = !partiesQuery.isLoading && filtered.length > 0 && !showSingleContactSummary;
  const showSearchContextSummary = !partiesQuery.isLoading && hasContacts && filtered.length > 1 && trimmedSearch !== '';
  const visibleContactsWithUserAccountCount = filtered.filter((party) => party.hasUserAccount).length;
  const allVisibleContactsHaveUserAccount = canManageRoles
    && filtered.length > 1
    && visibleContactsWithUserAccountCount === filtered.length;
  const showMixedUserAccountGuidance = canManageRoles
    && visibleContactsWithUserAccountCount > 0
    && !allVisibleContactsHaveUserAccount;
  const sharedUserAccountGuidanceText = allVisibleContactsHaveUserAccount
    ? 'Todos los contactos visibles ya tienen usuario. Roles y accesos está disponible desde Acciones.'
    : '';
  const searchContextSummary = showSearchContextSummary
    ? [
        `Mostrando ${filtered.length} de ${formatPartyCountLabel(parties.length)} para "${trimmedSearch}".`,
        sharedUserAccountGuidanceText,
      ].filter(Boolean).join(' ')
    : '';
  const singleContactAccessGuidanceText = singleContact == null
    ? ''
    : singleContact.hasUserAccount
      ? (canManageRoles ? 'Acceso listo. Usa Acciones para revisar el usuario o abrir Roles y accesos.' : '')
      : hasPartyPrimaryEmail(singleContact)
        ? 'Todavía no tiene usuario. Usa Acciones para crearlo cuando haga falta.'
        : 'Completa el correo desde Acciones antes de crear el usuario.';
  const singleContactSummaryTitle = trimmedSearch === ''
    ? 'Primer contacto registrado'
    : `1 coincidencia para "${trimmedSearch}"`;
  const singleContactSummaryDescription = trimmedSearch === ''
    ? 'Revísalo aquí; haz clic en su nombre para ver relaciones. Cuando exista el segundo, volverán el buscador y la tabla para comparar contactos.'
    : 'La búsqueda dejó un solo contacto visible. Revísalo aquí; limpia o ajusta el buscador para volver a comparar contactos en la tabla.';
  const singleContactPrimaryActionLabel = singleContact == null
    ? 'Acciones'
    : getSingleContactPrimaryActionLabel({ canManageRoles, party: singleContact });
  const baseTableGuidanceText = 'Haz clic en el nombre para ver relaciones. Contacto reúne correo e Instagram en una sola columna. Abre Acciones para editar el contacto o crear la cuenta cuando haga falta.';
  const tableGuidanceText = [
    baseTableGuidanceText,
    showMixedUserAccountGuidance ? 'Roles y accesos aparece solo cuando ese contacto ya tiene usuario.' : '',
    sharedUserAccountGuidanceText,
  ].filter(Boolean).join(' ');

  const openActionsMenu = (event: MouseEvent<HTMLButtonElement>, party: PartyDTO) => {
    setActionsMenuTarget({ anchorEl: event.currentTarget, party });
  };

  const handleClearSearch = () => {
    setSearch('');
  };

  const closeActionsMenu = () => {
    setActionsMenuTarget(null);
  };

  const runPartyMenuAction = (action: (party: PartyDTO) => void) => {
    const party = actionsMenuTarget?.party;
    closeActionsMenu();
    if (party) {
      action(party);
    }
  };

  const missingPrimaryEmail = !hasPartyPrimaryEmail(actionsMenuTarget?.party);
  const editContactActionLabel = missingPrimaryEmail ? 'Completar contacto' : 'Editar contacto';

  return (
    <PageShell
      title="Contactos"
      subtitle="Gestiona personas, empresas y roles en un solo lugar."
      loading={showInitialLoadingState}
      actions={(
        <Button variant="contained" startIcon={<AddIcon />} onClick={() => setCreateOpen(true)}>
          Nuevo contacto
        </Button>
      )}
    >
      <Stack gap={3}>
      <Paper sx={{ p: 3 }}>
        <Stack
          direction={{ xs: 'column', md: 'row' }}
          justifyContent="space-between"
          alignItems={{ xs: 'stretch', md: 'center' }}
          spacing={2}
          sx={{ mb: 2 }}
        >
          {showSearchField && (
            <TextField
              aria-label="Buscar contactos"
              placeholder="Buscar por nombre, email o Instagram"
              value={search}
              onChange={(e: ChangeEvent<HTMLInputElement>) => setSearch(e.target.value)}
              inputProps={{ 'aria-label': 'Buscar contactos' }}
              InputProps={{
                startAdornment: (
                  <InputAdornment position="start">
                    <SearchIcon sx={{ color: 'text.secondary' }} />
                  </InputAdornment>
                ),
                endAdornment: showClearSearchAction ? (
                  <InputAdornment position="end">
                    <Tooltip title="Limpiar búsqueda">
                      <IconButton size="small" aria-label="Limpiar búsqueda" onClick={handleClearSearch}>
                        <ClearIcon fontSize="small" />
                      </IconButton>
                    </Tooltip>
                  </InputAdornment>
                ) : null,
              }}
              fullWidth
            />
          )}
        </Stack>

        {partiesQuery.error && <Alert severity="error">{friendlyErrorMessage(partiesQuery.error)}</Alert>}

        {showInitialLoadingState ? (
          <SkeletonCards
            count={3}
            label="Cargando contactos… El buscador y la tabla aparecerán cuando esta primera carga termine."
          />
        ) : !partiesQuery.error && !hasContacts ? (
          <EmptyState
            title="Sin contactos aún"
            description="Todavía no hay contactos. Crea el primero desde Nuevo contacto. El buscador y la tabla aparecerán cuando exista al menos un contacto. El tipo se elige dentro del formulario de alta."
          />
        ) : showSearchEmptyState ? (
          <EmptyState
            icon={<SearchIcon />}
            title="Sin resultados"
            description={`No hay contactos que coincidan con "${trimmedSearch}". Limpia la búsqueda desde el buscador para volver a ver toda la lista.`}
          />
        ) : showSingleContactSummary && singleContact ? (
          <Box
            sx={{
              border: '1px solid',
              borderColor: 'divider',
              borderRadius: 2,
              p: 2,
              bgcolor: 'background.default',
            }}
          >
            <Stack spacing={2}>
              <Stack spacing={0.75}>
                <Typography variant="subtitle1" fontWeight={700}>
                  {singleContactSummaryTitle}
                </Typography>
                <Typography variant="body2" color="text.secondary">
                  {singleContactSummaryDescription}
                </Typography>
              </Stack>

              <Stack spacing={1}>
                <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ xs: 'flex-start', sm: 'center' }}>
                  <Button
                    variant="text"
                    onClick={(event) => {
                      setRelatedParty(singleContact);
                      setRelatedAnchor(event.currentTarget);
                    }}
                    sx={{ p: 0, minWidth: 0, textTransform: 'none', justifyContent: 'flex-start' }}
                  >
                    <Typography fontWeight={600} sx={{ textDecoration: 'underline', textUnderlineOffset: 3 }}>
                      {singleContact.displayName}
                    </Typography>
                  </Button>
                  {singleContact.isOrg && <Chip label="Empresa" size="small" />}
                  {singleContact.hasUserAccount && <Chip label="Usuario creado" size="small" color="success" variant="outlined" />}
                </Stack>

                <Typography variant="body2">
                  Contacto: {getPartyContactSummary(singleContact)}
                </Typography>

                {singleContactAccessGuidanceText !== '' && (
                  <Typography variant="body2" color="text.secondary">
                    {singleContactAccessGuidanceText}
                  </Typography>
                )}
              </Stack>

              <Stack direction="row" spacing={1}>
                <Button
                  variant="outlined"
                  aria-label={`Abrir acciones para ${singleContact.displayName}`}
                  onClick={(event) => openActionsMenu(event, singleContact)}
                >
                  {singleContactPrimaryActionLabel}
                </Button>
              </Stack>
            </Stack>
          </Box>
        ) : (
          <>
            {showTableGuidance && (
              showSearchContextSummary ? (
                <Typography variant="caption" color="text.secondary" sx={{ display: 'block', mb: 1.5 }}>
                  {searchContextSummary}
                </Typography>
              ) : (
                <Typography variant="caption" color="text.secondary" sx={{ display: 'block', mb: 1.5 }}>
                  {tableGuidanceText}
                </Typography>
              )
            )}
            <LazyPaginatedList
              items={filtered}
              pagination={{ itemLabel: 'contactos', initialRowsPerPage: 25, resetKey: trimmedSearch }}
              renderItems={(visibleParties) => (
                <TableContainer sx={{ overflowX: 'auto' }}>
                <Table size="small">
                  <TableHead>
                    <TableRow>
                      <TableCell>Nombre</TableCell>
                      <TableCell>Contacto</TableCell>
                      <TableCell align="right">Acciones</TableCell>
                    </TableRow>
                  </TableHead>
                  <TableBody>
                    {visibleParties.map((party) => (
                      <TableRow key={party.partyId} hover>
                        <TableCell>
                          <Stack direction="row" spacing={1} alignItems="center">
                            <Button
                              variant="text"
                              onClick={(event) => {
                                setRelatedParty(party);
                                setRelatedAnchor(event.currentTarget);
                              }}
                              sx={{ p: 0, minWidth: 0, textTransform: 'none', justifyContent: 'flex-start' }}
                            >
                              <Typography fontWeight={600} sx={{ textDecoration: 'underline', textUnderlineOffset: 3 }}>
                                {party.displayName}
                              </Typography>
                            </Button>
                            {party.isOrg && <Chip label="Empresa" size="small" />}
                            {party.hasUserAccount && !allVisibleContactsHaveUserAccount && (
                              <Chip label="Usuario creado" size="small" color="success" variant="outlined" />
                            )}
                          </Stack>
                        </TableCell>
                        <TableCell>{getPartyContactSummary(party)}</TableCell>
                        <TableCell align="right">
                          <Tooltip title="Acciones">
                            <IconButton
                              onClick={(event) => openActionsMenu(event, party)}
                              aria-label={`Abrir acciones para ${party.displayName}`}
                              aria-haspopup="menu"
                              aria-expanded={actionsMenuTarget?.party.partyId === party.partyId ? 'true' : undefined}
                            >
                              <MoreHorizIcon fontSize="small" />
                            </IconButton>
                          </Tooltip>
                        </TableCell>
                      </TableRow>
                    ))}
                  </TableBody>
                </Table>
                </TableContainer>
              )}
            />
          </>
        )}
      </Paper>

      <Menu
        open={Boolean(actionsMenuTarget)}
        anchorEl={actionsMenuTarget?.anchorEl ?? null}
        onClose={closeActionsMenu}
      >
        <MenuItem onClick={() => runPartyMenuAction((party) => setEditing(party))}>
          <EditIcon fontSize="small" sx={{ mr: 1 }} />
          {editContactActionLabel}
        </MenuItem>
        {!actionsMenuTarget?.party.hasUserAccount && !missingPrimaryEmail && (
          <MenuItem onClick={() => runPartyMenuAction((party) => setUserDialogParty(party))}>
            <PersonAddAltIcon fontSize="small" sx={{ mr: 1 }} />
            Crear usuario y enviar contraseña
          </MenuItem>
        )}
        {canManageRoles && actionsMenuTarget?.party.hasUserAccount && (
          <MenuItem onClick={() => runPartyMenuAction(() => navigate('/configuracion/roles-permisos'))}>
            <SchoolIcon fontSize="small" sx={{ mr: 1 }} />
            Roles y accesos
          </MenuItem>
        )}
      </Menu>

      <CreatePartyDialog open={createOpen} onClose={() => setCreateOpen(false)} />
      <EditPartyDialog party={editing} open={!!editing} onClose={() => setEditing(null)} />
      <CreateUserFromPartyDialog
        party={userDialogParty}
        open={Boolean(userDialogParty)}
        onClose={() => setUserDialogParty(null)}
      />
      <PartyRelatedPopover
        party={relatedParty}
        anchorEl={relatedAnchor}
        onClose={() => {
          setRelatedParty(null);
          setRelatedAnchor(null);
        }}
      />
    </Stack>
    </PageShell>
  );
}
