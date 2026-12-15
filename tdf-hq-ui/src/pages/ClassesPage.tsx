import MarkdownText from '../components/MarkdownText';
import { useConfirm } from '../components/useConfirm';
import { useEffect, useMemo, useRef, useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import {
  Alert,
  Box,
  Button,
  Chip,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  Grid,
  LinearProgress,
  MenuItem,
  Paper,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import AddIcon from '@mui/icons-material/Add';
import RefreshIcon from '@mui/icons-material/Refresh';
import FilterAltIcon from '@mui/icons-material/FilterAlt';
import EventAvailableIcon from '@mui/icons-material/EventAvailable';
import CheckCircleIcon from '@mui/icons-material/CheckCircle';
import CancelIcon from '@mui/icons-material/Cancel';
import AutoAwesomeIcon from '@mui/icons-material/AutoAwesome';
import DoneAllIcon from '@mui/icons-material/DoneAll';
import { useDocumentTitle } from '../hooks/useDocumentTitle';
import type {
  ClassSessionCreate,
  ClassSessionDTO,
  ClassSessionUpdate,
  TrialSubject,
} from '../api/trials';
import { Trials } from '../api/trials';
import { Rooms } from '../api/rooms';
import { useLocation } from 'react-router-dom';
import LazyPaginatedList from '../components/LazyPaginatedList';
import { LessonSlotSuggestions } from '../features/school/LessonSlotSuggestions';
import { lessonDurationMinutes, lessonSlotSuggestionsEnabled } from '../features/school/slotSuggestionHelpers';
import { useSession } from '../session/SessionContext';
import { formatDateForUser } from '../utils/formatters';

type StatusKey = 'programada' | 'por-confirmar' | 'cancelada' | 'realizada' | 'reprogramada';
const STATUS_OPTIONS: readonly StatusKey[] = ['programada', 'por-confirmar', 'cancelada', 'realizada', 'reprogramada'];

const statusMeta: Record<StatusKey, { label: string; color: string; bg: string; border: string; icon: JSX.Element }> = {
  programada: {
    label: 'Programada',
    color: '#0ea5e9',
    bg: 'rgba(14,165,233,0.12)',
    border: 'rgba(14,165,233,0.35)',
    icon: <EventAvailableIcon fontSize="small" />,
  },
  'por-confirmar': {
    label: 'Por confirmar',
    color: '#f59e0b',
    bg: 'rgba(245,158,11,0.12)',
    border: 'rgba(245,158,11,0.4)',
    icon: <AutoAwesomeIcon fontSize="small" />,
  },
  cancelada: {
    label: 'Cancelada',
    color: '#ef4444',
    bg: 'rgba(239,68,68,0.12)',
    border: 'rgba(239,68,68,0.4)',
    icon: <CancelIcon fontSize="small" />,
  },
  realizada: {
    label: 'Realizada',
    color: '#10b981',
    bg: 'rgba(16,185,129,0.12)',
    border: 'rgba(16,185,129,0.35)',
    icon: <CheckCircleIcon fontSize="small" />,
  },
  reprogramada: {
    label: 'Reprogramada',
    color: '#8b5cf6',
    bg: 'rgba(139,92,246,0.12)',
    border: 'rgba(139,92,246,0.35)',
    icon: <EventAvailableIcon fontSize="small" />,
  },
};

const isStatusKey = (value: string): value is StatusKey =>
  STATUS_OPTIONS.some((status) => status === value);

const normalizeStatus = (status: string): StatusKey => {
  const trimmed = status.trim();
  return isStatusKey(trimmed) ? trimmed : 'programada';
};

const parsePositiveInt = (raw: string | number | null | undefined): number | null => {
  if (typeof raw === 'number') {
    return Number.isSafeInteger(raw) && raw > 0 ? raw : null;
  }
  const trimmed = raw?.trim() ?? '';
  if (!/^\d+$/.test(trimmed)) return null;
  const parsed = Number(trimmed);
  return Number.isSafeInteger(parsed) && parsed > 0 ? parsed : null;
};

const toIsoOrNull = (raw: string): string | null => {
  const parsedDate = new Date(raw);
  return Number.isNaN(parsedDate.getTime()) ? null : parsedDate.toISOString();
};

const toLocalInput = (iso?: string | null) => {
  if (!iso) return '';
  const d = new Date(iso);
  if (Number.isNaN(d.getTime())) return '';
  const pad = (v: number) => String(v).padStart(2, '0');
  return `${d.getFullYear()}-${pad(d.getMonth() + 1)}-${pad(d.getDate())}T${pad(d.getHours())}:${pad(d.getMinutes())}`;
};

const addMinutes = (iso: string, minutes: number) => {
  const d = new Date(iso);
  if (Number.isNaN(d.getTime())) return '';
  const end = new Date(d.getTime() + minutes * 60000);
  return end.toISOString();
};

const formatDateTime = (iso: string) => formatDateForUser(iso, {
  weekday: 'short',
  month: 'short',
  day: 'numeric',
  hour: '2-digit',
  minute: '2-digit',
});

export default function ClassesPage() {
  useDocumentTitle('Escuela / Clases');
  const location = useLocation();
  const query = useMemo(() => new URLSearchParams(location.search), [location.search]);
  const queryTeacherId = useMemo(() => parsePositiveInt(query.get('teacherId')), [query]);
  const queryStudentId = useMemo(() => parsePositiveInt(query.get('studentId')), [query]);
  const queryClassSessionId = useMemo(() => parsePositiveInt(query.get('classSessionId')), [query]);
  const queryFocusAt = useMemo(() => query.get('at'), [query]);
  const applyQueryHandled = useRef(false);
  const autoOpenHandled = useRef(false);

  const qc = useQueryClient();
  const subjectsQuery = useQuery({
    queryKey: ['class-subjects'],
    queryFn: Trials.listSubjects,
  });
  const teachersQuery = useQuery({
    queryKey: ['class-teachers'],
    queryFn: Trials.listTeachers,
  });
  const roomsQuery = useQuery({
    queryKey: ['rooms'],
    queryFn: Rooms.list,
  });
  const studentsQuery = useQuery({
    queryKey: ['class-students'],
    queryFn: Trials.listStudents,
  });

  const [subjectFilter, setSubjectFilter] = useState<number | 'all'>('all');
  const [teacherFilter, setTeacherFilter] = useState<number | 'all'>('all');
  const [studentFilter, setStudentFilter] = useState<number | 'all'>('all');
  const [statusFilter, setStatusFilter] = useState<StatusKey | 'all'>('all');

  const dateWindow = useMemo(() => {
    const focus = queryFocusAt ? new Date(queryFocusAt) : null;
    const now = focus && !Number.isNaN(focus.getTime()) ? focus : new Date();
    const from = new Date(now);
    from.setDate(now.getDate() - 14);
    const to = new Date(now);
    to.setDate(now.getDate() + 60);
    return { from: from.toISOString(), to: to.toISOString() };
  }, [queryFocusAt]);

  const classesQuery = useQuery({
    queryKey: ['class-sessions', subjectFilter, teacherFilter, studentFilter, statusFilter, dateWindow.from, dateWindow.to],
    queryFn: () =>
      Trials.listClassSessions({
        subjectId: subjectFilter === 'all' ? undefined : subjectFilter,
        teacherId: teacherFilter === 'all' ? undefined : teacherFilter,
        studentId: studentFilter === 'all' ? undefined : studentFilter,
        from: dateWindow.from,
        to: dateWindow.to,
        status: statusFilter === 'all' ? undefined : statusFilter,
      }),
  });

  const createMutation = useMutation({
    mutationFn: (payload: ClassSessionCreate) => Trials.createClassSession(payload),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['class-sessions'] });
    },
  });

  const updateMutation = useMutation({
    mutationFn: (params: { id: number; patch: ClassSessionUpdate }) => Trials.updateClassSession(params.id, params.patch),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['class-sessions'] });
    },
  });

  const attendMutation = useMutation({
    mutationFn: (params: { id: number }) => Trials.attendClassSession(params.id, { attended: true }),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['class-sessions'] });
    },
  });

  const [studentForm, setStudentForm] = useState<{ fullName: string; email: string; phone: string; notes: string }>({
    fullName: '',
    email: '',
    phone: '',
    notes: '',
  });
  const identityRequestKey = useRef<string | null>(null);
  const identityRequestPending = useRef(false);
  const studentMutation = useMutation({
    mutationFn: (payload: Parameters<typeof Trials.createStudent>[0]) => {
      identityRequestPending.current = true;
      identityRequestKey.current ??= crypto.randomUUID();
      return Trials.createStudent(payload, identityRequestKey.current);
    },
    onSettled: () => { identityRequestPending.current = false; },
    onSuccess: () => {
      identityRequestKey.current = null;
      void qc.invalidateQueries({ queryKey: ['class-students'] });
    },
  });

  const subjects = useMemo<TrialSubject[]>(() => (subjectsQuery.data ?? []).filter((s) => s.active), [subjectsQuery.data]);
  const teachers = teachersQuery.data ?? [];
  const rooms = roomsQuery.data ?? [];
  const students = studentsQuery.data ?? [];

  useEffect(() => {
    if (applyQueryHandled.current) return;
    if (queryTeacherId != null) setTeacherFilter(queryTeacherId);
    if (queryStudentId != null) setStudentFilter(queryStudentId);
    applyQueryHandled.current = true;
  }, [queryStudentId, queryTeacherId]);

  const { session } = useSession();
  const slotSuggestionsEnabled = lessonSlotSuggestionsEnabled(session?.featureFlags);
  const [formError, setFormError] = useState<string | null>(null);
  const [dialogOpen, setDialogOpen] = useState(false);
  const [studentDialogOpen, setStudentDialogOpen] = useState(false);
  const [editing, setEditing] = useState<ClassSessionDTO | null>(null);
  const [form, setForm] = useState<{
    studentId: number | null;
    teacherId: number | null;
    subjectId: number | null;
    roomId: string | null;
    startAt: string;
    endAt: string;
    notes: string;
  }>({
    studentId: null,
    teacherId: null,
    subjectId: null,
    roomId: null,
    startAt: '',
    endAt: '',
    notes: '',
  });

  const openCreateDialog = () => {
    setFormError(null);
    setEditing(null);
    const now = new Date();
    const startLocal = toLocalInput(now.toISOString());
    setForm({
      studentId: null,
      teacherId: null,
      subjectId: null,
      roomId: null,
      startAt: startLocal,
      endAt: toLocalInput(addMinutes(now.toISOString(), 60)),
      notes: '',
    });
    setDialogOpen(true);
  };

  const openEditDialog = (cls: ClassSessionDTO) => {
    setFormError(null);
    setEditing(cls);
    setForm({
      studentId: cls.studentId ?? '',
      teacherId: cls.teacherId ?? '',
      subjectId: cls.subjectId ?? '',
      roomId: cls.roomId ?? '',
      startAt: toLocalInput(cls.startAt),
      endAt: toLocalInput(cls.endAt),
      notes: cls.notes ?? '',
    });
    setDialogOpen(true);
  };

  useEffect(() => {
    if (autoOpenHandled.current) return;
    if (!queryClassSessionId) return;
    const match = (classesQuery.data ?? []).find((cls) => cls.classSessionId === queryClassSessionId);
    if (!match) return;
    autoOpenHandled.current = true;
    openEditDialog(match);
  }, [classesQuery.data, queryClassSessionId]);

  const closeDialog = () => {
    setFormError(null);
    setDialogOpen(false);
  };

  const openStudentDialog = () => {
    setStudentForm({ fullName: '', email: '', phone: '', notes: '' });
    setStudentDialogOpen(true);
  };
  const { confirm, confirmDialog } = useConfirm();
  const closeStudentDialogAfterConfirm = async () => {
    if (identityRequestPending.current || studentMutation.isPending) return;
    if (identityRequestKey.current && !(await confirm({
      title: '¿Descartar esta solicitud de alumno?',
      description: 'Una solicitud anterior podría haberse guardado. Comprueba su estado antes de crear otra. Si continúas, se descartará este formulario y se iniciará otra solicitud.',
      confirmLabel: 'Descartar e iniciar otra',
      cancelLabel: 'Volver al formulario',
    }))) return;
    identityRequestKey.current = null;
    studentMutation.reset();
    setStudentDialogOpen(false);
  };
  const closeStudentDialog = () => { void closeStudentDialogAfterConfirm(); };

  const handleDateChange = (value: string, minutesFallback: number) => {
    const iso = value ? toIsoOrNull(value) : null;
    const endIso = iso ? addMinutes(iso, minutesFallback) : '';
    setForm((prev) => ({
      ...prev,
      startAt: value,
      endAt: prev.endAt ? prev.endAt : endIso ? toLocalInput(endIso) : '',
    }));
  };

  const handleSubmit = async () => {
    setFormError(null);
    const { studentId, teacherId, subjectId, roomId, startAt, endAt, notes } = form;
    const parsedStudentId = parsePositiveInt(studentId);
    const parsedTeacherId = parsePositiveInt(teacherId);
    const parsedSubjectId = parsePositiveInt(subjectId);
    const parsedRoomId = parsePositiveInt(roomId);
    if (!parsedStudentId || !parsedTeacherId || !parsedSubjectId || !parsedRoomId || !startAt || !endAt) {
      setFormError('Completa estudiante, profesor, materia, sala y horario.');
      return;
    }
    const startAtIso = toIsoOrNull(startAt);
    const endAtIso = toIsoOrNull(endAt);
    if (!startAtIso || !endAtIso) {
      setFormError('Selecciona fecha y hora válidas para inicio y fin.');
      return;
    }
    if (new Date(startAtIso).getTime() >= new Date(endAtIso).getTime()) {
      setFormError('La hora de fin debe ser posterior a la hora de inicio.');
      return;
    }
    const basePayload: ClassSessionCreate = {
      studentId: parsedStudentId,
      teacherId: parsedTeacherId,
      subjectId: parsedSubjectId,
      startAt: startAtIso,
      endAt: endAtIso,
      roomId: parsedRoomId,
    };

    try {
      if (editing) {
        const patch: ClassSessionUpdate = {
          ...basePayload,
          notes: notes.trim() || undefined,
        };
        await updateMutation.mutateAsync({ id: editing.classSessionId, patch });
      } else {
        await createMutation.mutateAsync(basePayload);
      }
      setDialogOpen(false);
    } catch (error) {
      const message = error instanceof Error ? error.message : 'No se pudo guardar la clase.';
      setFormError(message);
    }
  };

  const data = classesQuery.data ?? [];
  const loading = classesQuery.isLoading || subjectsQuery.isLoading || teachersQuery.isLoading || roomsQuery.isLoading || studentsQuery.isLoading;
  const classPaginationResetKey = [subjectFilter, teacherFilter, studentFilter, statusFilter].join('|');

  const chipFilters = (
    <Stack direction="row" spacing={1} flexWrap="wrap">
      <Chip
        icon={<FilterAltIcon fontSize="small" />}
        label="Todas las materias"
        clickable
        color={subjectFilter === 'all' ? 'primary' : 'default'}
        variant={subjectFilter === 'all' ? 'filled' : 'outlined'}
        onClick={() => setSubjectFilter('all')}
      />
      {subjects.map((s) => (
        <Chip
          key={s.subjectId}
          label={s.name}
          clickable
          onClick={() => setSubjectFilter(s.subjectId)}
          color={subjectFilter === s.subjectId ? 'primary' : 'default'}
          variant={subjectFilter === s.subjectId ? 'filled' : 'outlined'}
          sx={{ mb: 0.5 }}
        />
      ))}
      <Chip
        icon={<FilterAltIcon fontSize="small" />}
        label="Todos los profesores"
        clickable
        color={teacherFilter === 'all' ? 'primary' : 'default'}
        variant={teacherFilter === 'all' ? 'filled' : 'outlined'}
        onClick={() => setTeacherFilter('all')}
      />
      {teachers.map((t) => (
        <Chip
          key={t.teacherId}
          label={t.teacherName}
          clickable
          onClick={() => setTeacherFilter(t.teacherId)}
          color={teacherFilter === t.teacherId ? 'primary' : 'default'}
          variant={teacherFilter === t.teacherId ? 'filled' : 'outlined'}
          sx={{ mb: 0.5 }}
        />
      ))}
      <Chip
        icon={<FilterAltIcon fontSize="small" />}
        label="Todos los estados"
        clickable
        color={statusFilter === 'all' ? 'primary' : 'default'}
        variant={statusFilter === 'all' ? 'filled' : 'outlined'}
        onClick={() => setStatusFilter('all')}
      />
      {(Object.keys(statusMeta) as StatusKey[]).map((status) => (
        <Chip
          key={status}
          label={statusMeta[status].label}
          clickable
          onClick={() => setStatusFilter(status)}
          color={statusFilter === status ? 'primary' : 'default'}
          variant={statusFilter === status ? 'filled' : 'outlined'}
          sx={{ mb: 0.5 }}
        />
      ))}
    </Stack>
  );

  return (
    <Stack spacing={3}>
      <Stack direction={{ xs: 'column', md: 'row' }} justifyContent="space-between" alignItems="flex-start" spacing={2}>
        <Box>
          <Typography variant="overline" color="text.secondary">
            Escuela
          </Typography>
          <Typography variant="h4" fontWeight={800}>
            Clases
          </Typography>
          <Typography color="text.secondary">
            Administra clases regulares: horario, sala, profesor, estudiante y asistencia.
          </Typography>
        </Box>
        <Stack direction="row" spacing={1}>
          <Button variant="outlined" onClick={openStudentDialog}>
            Nuevo alumno
          </Button>
          <Button
            variant="outlined"
            startIcon={<RefreshIcon />}
            onClick={() => void qc.invalidateQueries({ queryKey: ['class-sessions'] })}
          >
            Refrescar
          </Button>
          <Button variant="contained" startIcon={<AddIcon />} onClick={openCreateDialog}>
            Nueva clase
          </Button>
        </Stack>
      </Stack>

      <Paper sx={{ p: 2.5 }} variant="outlined">
        <Stack spacing={2}>
          <TextField
            select
            size="small"
            label="Alumno"
            value={studentFilter === 'all' ? 'all' : String(studentFilter)}
            onChange={(e) => {
              const val = e.target.value;
              if (val === 'all') {
                setStudentFilter('all');
              } else {
                const parsed = parsePositiveInt(val);
                setStudentFilter(parsed ?? 'all');
              }
            }}
            sx={{ maxWidth: 420 }}
          >
            <MenuItem value="all">Todos los alumnos</MenuItem>
            {students.map((p) => (
              <MenuItem key={p.studentId} value={p.studentId}>
                {p.displayName} {p.email ? `· ${p.email}` : ''}
              </MenuItem>
            ))}
          </TextField>
          {chipFilters}
          {loading && <LinearProgress />}
          {classesQuery.error && (
            <Alert severity="error">
              {classesQuery.error instanceof Error ? classesQuery.error.message : 'Error al cargar clases.'}
            </Alert>
          )}
          {data.length === 0 && !loading && (
            <Typography color="text.secondary">No hay clases para este filtro.</Typography>
          )}
          <LazyPaginatedList
            items={data}
            pagination={{ itemLabel: 'clases', initialRowsPerPage: 10, resetKey: classPaginationResetKey }}
            renderItems={(visibleClasses) => (
              <Stack spacing={1.25}>
                {visibleClasses.map((cls) => {
                  const meta = statusMeta[normalizeStatus(cls.status)];
                  const teacher = teachers.find((t) => t.teacherId === cls.teacherId);
                  const subject = subjects.find((s) => s.subjectId === cls.subjectId);
                  const room = rooms.find((r) => r.roomId === cls.roomId);
                  const student = students.find((p) => p.studentId === cls.studentId);
                  const isDone = normalizeStatus(cls.status) === 'realizada';
                  return (
                    <Paper
                      key={cls.classSessionId}
                      variant="outlined"
                      sx={{ p: 1.5, borderRadius: 2, borderColor: meta?.border ?? 'divider' }}
                    >
                      <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ xs: 'flex-start', sm: 'center' }}>
                        <Stack direction="row" spacing={1} alignItems="center" sx={{ minWidth: 190 }}>
                          <Chip
                            size="small"
                            icon={meta?.icon}
                            label={meta?.label ?? cls.status}
                            sx={{
                              bgcolor: meta?.bg,
                              color: meta?.color,
                              borderColor: meta?.border,
                              borderWidth: 1,
                              borderStyle: 'solid',
                              fontWeight: 700,
                            }}
                          />
                          <Typography variant="body2" color="text.secondary">
                            {formatDateTime(cls.startAt)}
                          </Typography>
                        </Stack>
                        <Box sx={{ flexGrow: 1 }}>
                          <Typography fontWeight={700}>{subject?.name ?? 'Materia'}</Typography>
                          <Typography variant="body2" color="text.secondary">
                            {teacher?.teacherName ?? cls.teacherName ?? 'Profesor'} · Sala {room?.rName ?? cls.roomName ?? cls.roomId ?? ''}
                          </Typography>
                          <Typography variant="body2" color="text.secondary">
                            Alumno: {student?.displayName ?? cls.studentName ?? cls.studentId}
                          </Typography>
                          {cls.notes && (
                            <MarkdownText variant="body2" color="text.secondary" sx={{ mt: 0.5 }}>
                              {cls.notes}
                            </MarkdownText>
                          )}
                        </Box>
                        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                          <Button variant="outlined" size="small" onClick={() => openEditDialog(cls)}>
                            Editar
                          </Button>
                          <Button
                            variant="contained"
                            size="small"
                            color="success"
                            startIcon={<DoneAllIcon fontSize="small" />}
                            disabled={isDone || attendMutation.isPending}
                            onClick={() => attendMutation.mutate({ id: cls.classSessionId })}
                          >
                            Marcar asistencia
                          </Button>
                        </Stack>
                      </Stack>
                    </Paper>
                  );
                })}
              </Stack>
            )}
          />
        </Stack>
      </Paper>

      <Dialog open={dialogOpen} onClose={closeDialog} fullWidth maxWidth="sm">
        <DialogTitle>{editing ? 'Editar clase' : 'Nueva clase'}</DialogTitle>
        <DialogContent>
          <Stack spacing={2} sx={{ pt: 1 }}>
            <TextField
              select
              label="Alumno"
              value={form.studentId ?? ''}
              onChange={(e) => setForm((prev) => ({ ...prev, studentId: parsePositiveInt(e.target.value) }))}
              fullWidth
            >
              {students.map((p) => (
                <MenuItem key={p.studentId} value={p.studentId}>
                  {p.displayName} {p.email ? `· ${p.email}` : ''}
                </MenuItem>
              ))}
            </TextField>
            <TextField
              select
              label="Materia"
              value={form.subjectId ?? ''}
              onChange={(e) => setForm((prev) => ({ ...prev, subjectId: parsePositiveInt(e.target.value) }))}
              fullWidth
            >
              {subjects.map((s) => (
                <MenuItem key={s.subjectId} value={s.subjectId}>
                  {s.name}
                </MenuItem>
              ))}
            </TextField>
            <TextField
              select
              label="Profesor"
              value={form.teacherId ?? ''}
              onChange={(e) => setForm((prev) => ({ ...prev, teacherId: parsePositiveInt(e.target.value) }))}
              fullWidth
            >
              {teachers.map((t) => (
                <MenuItem key={t.teacherId} value={t.teacherId}>
                  {t.teacherName}
                </MenuItem>
              ))}
            </TextField>
            <TextField
              select
              label="Sala"
              value={form.roomId ?? ''}
              onChange={(e) => setForm((prev) => ({ ...prev, roomId: e.target.value }))}
              fullWidth
            >
              {rooms.map((r) => (
                <MenuItem key={r.roomId} value={r.roomId}>
                  {r.rName}
                </MenuItem>
              ))}
            </TextField>
            {!editing && (
              <LessonSlotSuggestions
                enabled={slotSuggestionsEnabled}
                teacherId={form.teacherId ?? null}
                studentId={form.studentId ?? null}
                subjectId={form.subjectId ?? null}
                roomId={parsePositiveInt(form.roomId)}
                durationMinutes={lessonDurationMinutes(form.startAt, form.endAt)}
                onSelect={(suggestion) =>
                  setForm((prev) => ({
                    ...prev,
                    roomId: String(suggestion.roomId),
                    startAt: toLocalInput(suggestion.startAt),
                    endAt: toLocalInput(suggestion.endAt),
                  }))
                }
              />
            )}
            <Grid container spacing={2}>
              <Grid item xs={12} sm={6}>
                <TextField
                  label="Inicio"
                  type="datetime-local"
                  value={form.startAt}
                  onChange={(e) => handleDateChange(e.target.value, 60)}
                  fullWidth
                  InputLabelProps={{ shrink: true }}
                />
              </Grid>
              <Grid item xs={12} sm={6}>
                <TextField
                  label="Fin"
                  type="datetime-local"
                  value={form.endAt}
                  onChange={(e) => setForm((prev) => ({ ...prev, endAt: e.target.value }))}
                  fullWidth
                  InputLabelProps={{ shrink: true }}
                />
              </Grid>
            </Grid>
            <TextField
              label="Notas (opcional)"
              value={form.notes}
              onChange={(e) => setForm((prev) => ({ ...prev, notes: e.target.value }))}
              multiline
              minRows={2}
              fullWidth
            />
            {formError && <Alert severity="error">{formError}</Alert>}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={closeDialog}>Cancelar</Button>
          <Button variant="contained" onClick={() => void handleSubmit()} disabled={createMutation.isPending || updateMutation.isPending}>
            {editing ? 'Guardar cambios' : 'Crear clase'}
          </Button>
        </DialogActions>
      </Dialog>

      <Dialog open={studentDialogOpen} onClose={closeStudentDialog} fullWidth maxWidth="sm">
        <DialogTitle>Nuevo alumno</DialogTitle>
        <DialogContent>
          <Stack spacing={2} sx={{ pt: 1 }}>
            <TextField
              label="Nombre completo"
              value={studentForm.fullName}
              onChange={(e) => setStudentForm((prev) => ({ ...prev, fullName: e.target.value }))}
              fullWidth
            />
            <TextField
              label="Email"
              value={studentForm.email}
              onChange={(e) => setStudentForm((prev) => ({ ...prev, email: e.target.value }))}
              fullWidth
            />
            <TextField
              type="tel"
              label="Celular (opcional)"
              value={studentForm.phone}
              onChange={(e) => setStudentForm((prev) => ({ ...prev, phone: e.target.value }))}
              fullWidth
            />
            <TextField
              label="Notas (opcional)"
              value={studentForm.notes}
              onChange={(e) => setStudentForm((prev) => ({ ...prev, notes: e.target.value }))}
              fullWidth
              multiline
              minRows={2}
            />
            {studentMutation.isError && (
              <Alert severity="error">
                {studentMutation.error instanceof Error ? studentMutation.error.message : 'No se pudo crear el alumno.'}
              </Alert>
            )}
          </Stack>
        </DialogContent>
        <DialogActions>
          {confirmDialog}
          <Button onClick={closeStudentDialog} disabled={studentMutation.isPending}>Cancelar</Button>
          <Button
            variant="contained"
            onClick={() => {
              void (async () => {
                if (identityRequestPending.current) return;
                identityRequestPending.current = true;
                const payload = {
                  fullName: studentForm.fullName.trim(),
                  email: studentForm.email.trim(),
                  phone: studentForm.phone.trim() || undefined,
                  notes: studentForm.notes.trim() || undefined,
                };
                try {
                  await studentMutation.mutateAsync(payload);
                  setStudentDialogOpen(false);
                } catch {
                  // Keep the form and request key; React Query displays the error.
                }
              })();
            }}
            disabled={studentMutation.isPending}
          >
            Guardar alumno
          </Button>
        </DialogActions>
      </Dialog>
    </Stack>
  );
}
