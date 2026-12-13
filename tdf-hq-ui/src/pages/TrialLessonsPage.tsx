import MarkdownText from '../components/MarkdownText';
import { useConfirm } from '../components/useConfirm';
import { readOptionalBrowserStorage, writeOptionalBrowserPreference } from '../utils/optionalBrowserStorage';
import { useMemo, useRef, useState, useEffect } from 'react';
import { useNavigate } from 'react-router-dom';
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
  CircularProgress,
  MenuItem,
  Paper,
  Snackbar,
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
import { Bookings } from '../api/bookings';
import { useDocumentTitle } from '../hooks/useDocumentTitle';
import type {
  ClassSessionDTO,
  ClassSessionUpdate,
  TrialSubject,
  ClassSessionCreate,
} from '../api/trials';
import { Trials } from '../api/trials';
import TrialRequestQueue from '../components/TrialRequestQueue';
import { Rooms } from '../api/rooms';
import LazyPaginatedList from '../components/LazyPaginatedList';
import { formatDateForUser } from '../utils/formatters';
import { createBookingPrefill } from './bookingsPageLogic';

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
const bookingStatusMap: Record<StatusKey, string> = {
  programada: 'Confirmed',
  'por-confirmar': 'Tentative',
  cancelada: 'Cancelled',
  realizada: 'Completed',
  reprogramada: 'Confirmed',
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

const parseFilterId = (raw: string | null): number | 'all' => {
  const parsed = parsePositiveInt(raw);
  return parsed ?? 'all';
};

const parseStatusFilter = (raw: string | null): StatusKey | 'all' => {
  const trimmed = raw?.trim() ?? '';
  return isStatusKey(trimmed) ? trimmed : 'all';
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

export default function TrialLessonsPage() {
  useDocumentTitle('Escuela / Clases de prueba');
  const qc = useQueryClient();
  const navigate = useNavigate();
  const subjectsQuery = useQuery({
    queryKey: ['trial-subjects'],
    queryFn: Trials.listSubjects,
  });
  const teachersQuery = useQuery({
    queryKey: ['trial-teachers'],
    queryFn: Trials.listTeachers,
  });
  const roomsQuery = useQuery({
    queryKey: ['rooms'],
    queryFn: Rooms.list,
  });
  const studentsQuery = useQuery({
    queryKey: ['trial-students'],
    queryFn: Trials.listStudents,
  });

  const [subjectFilter, setSubjectFilter] = useState<number | 'all'>(() => {
    if (typeof window === 'undefined') return 'all';
    return parseFilterId(readOptionalBrowserStorage('local', 'trial.filter.subject'));
  });
  const [teacherFilter, setTeacherFilter] = useState<number | 'all'>(() => {
    if (typeof window === 'undefined') return 'all';
    return parseFilterId(readOptionalBrowserStorage('local', 'trial.filter.teacher'));
  });
  const [statusFilter, setStatusFilter] = useState<StatusKey | 'all'>(() => {
    if (typeof window === 'undefined') return 'all';
    const raw = readOptionalBrowserStorage('local', 'trial.filter.status');
    return parseStatusFilter(raw);
  });
  const [fromInput, setFromInput] = useState(() => {
    if (typeof window === 'undefined') {
      const now = new Date();
      const start = new Date(now);
      start.setDate(now.getDate() - 7);
      start.setHours(0, 0, 0, 0);
      return toLocalInput(start.toISOString());
    }
    return readOptionalBrowserStorage('local', 'trial.filter.from') ?? (() => {
      const now = new Date();
      const start = new Date(now);
      start.setDate(now.getDate() - 7);
      start.setHours(0, 0, 0, 0);
      return toLocalInput(start.toISOString());
    })();
  });
  const [toInput, setToInput] = useState(() => {
    if (typeof window === 'undefined') {
      const end = new Date();
      end.setDate(end.getDate() + 30);
      end.setHours(23, 59, 0, 0);
      return toLocalInput(end.toISOString());
    }
    return readOptionalBrowserStorage('local', 'trial.filter.to') ?? (() => {
      const end = new Date();
      end.setDate(end.getDate() + 30);
      end.setHours(23, 59, 0, 0);
      return toLocalInput(end.toISOString());
    })();
  });
  const [quickFiltersExpanded, setQuickFiltersExpanded] = useState(false);
  const [emptyFiltersExpanded, setEmptyFiltersExpanded] = useState(false);

  const toIsoOrUndefined = (val: string) => {
    if (!val) return undefined;
    const d = new Date(val);
    return Number.isNaN(d.getTime()) ? undefined : d.toISOString();
  };

  const filterFrom = useMemo(() => toIsoOrUndefined(fromInput), [fromInput]);
  const filterTo = useMemo(() => toIsoOrUndefined(toInput), [toInput]);
  const fromDate = useMemo(() => (filterFrom ? new Date(filterFrom) : null), [filterFrom]);
  const toDate = useMemo(() => (filterTo ? new Date(filterTo) : null), [filterTo]);
  const rangeError = useMemo(() => {
    if (fromInput && !filterFrom) return 'Fecha "Desde" inválida. Usa el selector.';
    if (toInput && !filterTo) return 'Fecha "Hasta" inválida. Usa el selector.';
    if (fromDate && toDate && fromDate > toDate) return 'El rango es inválido: "Desde" es mayor que "Hasta".';
    return null;
  }, [filterFrom, filterTo, fromDate, fromInput, toDate, toInput]);

  const classesQuery = useQuery({
    queryKey: ['trial-class-sessions', subjectFilter, teacherFilter, statusFilter, filterFrom, filterTo],
    queryFn: () =>
      Trials.listClassSessions({
        subjectId: subjectFilter === 'all' ? undefined : subjectFilter,
        teacherId: teacherFilter === 'all' ? undefined : teacherFilter,
        from: filterFrom,
        to: filterTo,
        status: statusFilter === 'all' ? undefined : statusFilter,
      }),
    enabled: !rangeError,
  });

  const createMutation = useMutation({
    mutationFn: (payload: ClassSessionCreate) => Trials.createClassSession(payload),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['trial-class-sessions'] });
    },
  });

  const updateMutation = useMutation({
    mutationFn: (params: { id: number; patch: ClassSessionUpdate }) =>
      Trials.updateClassSession(params.id, params.patch),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['trial-class-sessions'] });
    },
  });

  const subjects = useMemo<TrialSubject[]>(() => (subjectsQuery.data ?? []).filter((s) => s.active), [subjectsQuery.data]);
  const teachers = teachersQuery.data ?? [];
  const rooms = roomsQuery.data ?? [];
  const students = studentsQuery.data ?? [];

  useEffect(() => {
    if (typeof window === 'undefined') return;
    writeOptionalBrowserPreference('trial.filter.subject', subjectFilter === 'all' ? '' : String(subjectFilter));
    writeOptionalBrowserPreference('trial.filter.teacher', teacherFilter === 'all' ? '' : String(teacherFilter));
    writeOptionalBrowserPreference('trial.filter.status', statusFilter === 'all' ? '' : statusFilter);
    writeOptionalBrowserPreference('trial.filter.from', fromInput);
    writeOptionalBrowserPreference('trial.filter.to', toInput);
  }, [fromInput, statusFilter, subjectFilter, teacherFilter, toInput]);
  const [formError, setFormError] = useState<string | null>(null);
  const [listError, setListError] = useState<string | null>(null);
  const [statusPendingId, setStatusPendingId] = useState<number | null>(null);
  const [statusToast, setStatusToast] = useState<string | null>(null);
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
    status: StatusKey;
  }>({
    studentId: null,
    teacherId: null,
    subjectId: null,
    roomId: null,
    startAt: '',
    endAt: '',
    notes: '',
    status: 'programada',
  });

  const applyRangePreset = (pastDays: number, futureDays: number) => {
    const now = new Date();
    const from = new Date(now);
    from.setDate(now.getDate() - pastDays);
    from.setHours(0, 0, 0, 0);
    const to = new Date(now);
    to.setDate(now.getDate() + futureDays);
    to.setHours(23, 59, 0, 0);
    setFromInput(toLocalInput(from.toISOString()));
    setToInput(toLocalInput(to.toISOString()));
  };

  const resetFilters = () => {
    setSubjectFilter('all');
    setTeacherFilter('all');
    setStatusFilter('all');
    setQuickFiltersExpanded(false);
    setEmptyFiltersExpanded(false);
    applyRangePreset(7, 30);
  };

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
      endAt: toLocalInput(addMinutes(now.toISOString(), 45)),
      notes: '',
      status: 'programada',
    });
    setDialogOpen(true);
  };

  const openEditDialog = (cls: ClassSessionDTO) => {
    setFormError(null);
    setEditing(cls);
    setForm({
      studentId: cls.studentId ?? null,
      teacherId: cls.teacherId ?? null,
      subjectId: cls.subjectId ?? null,
      roomId: cls.roomId ?? null,
      startAt: toLocalInput(cls.startAt),
      endAt: toLocalInput(cls.endAt),
      notes: cls.notes ?? '',
      status: normalizeStatus(cls.status),
    });
    setDialogOpen(true);
  };

  const closeDialog = () => {
    setFormError(null);
    setDialogOpen(false);
  };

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
      void qc.invalidateQueries({ queryKey: ['trial-students'] });
    },
  });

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
    setListError(null);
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
      status: form.status,
    };

    try {
      if (editing) {
        const patch: ClassSessionUpdate = {
          ...basePayload,
          notes: notes.trim() || undefined,
        };
        await updateMutation.mutateAsync({ id: editing.classSessionId, patch });
        if (normalizeStatus(editing.status) !== form.status) {
          await syncStatus(editing, form.status, form.notes);
          setStatusToast(`Estado actualizado: ${statusMeta[form.status].label}`);
          void qc.invalidateQueries({ queryKey: ['trial-class-sessions'] });
        }
      } else {
        await createMutation.mutateAsync(basePayload);
      }
      setDialogOpen(false);
    } catch (error) {
      const message = error instanceof Error ? error.message : 'No se pudo guardar la clase.';
      setFormError(message);
    }
  };

  const syncStatus = async (cls: ClassSessionDTO, nextStatus: StatusKey, notesOverride?: string) => {
    const bookingId = cls.bookingId;
    const trimmedNotes = (notesOverride ?? cls.notes ?? '').trim() || undefined;
    const patch: ClassSessionUpdate = { status: nextStatus, notes: trimmedNotes };

    // Always try to persist class status directly so standalone trials are supported.
    if (nextStatus === 'realizada' && (!cls.startAt || !cls.endAt)) {
      throw new Error('Completa fecha y hora antes de marcar la clase como realizada.');
    }
    await Trials.updateClassSession(cls.classSessionId, patch);

    if (nextStatus === 'realizada') {
      await Trials.attendClassSession(cls.classSessionId, {
        attended: true,
        notes: trimmedNotes,
      });
    }

    if (!bookingId) return;
    const ubStatus = bookingStatusMap[nextStatus];
    if (ubStatus) {
      await Bookings.update(bookingId, { ubStatus });
    }
  };

  const statusMutation = useMutation({
    mutationFn: async (params: { cls: ClassSessionDTO; nextStatus: StatusKey }) => {
      setStatusPendingId(params.cls.classSessionId);
      await syncStatus(params.cls, params.nextStatus);
    },
    onSuccess: (_, variables) => {
      setListError(null);
      setStatusToast(`Estado actualizado: ${statusMeta[variables.nextStatus].label}`);
      void qc.invalidateQueries({ queryKey: ['trial-class-sessions'] });
    },
    onError: (error) => {
      const msg = error instanceof Error ? error.message : 'No pudimos actualizar el estado.';
      setListError(msg);
    },
    onSettled: () => {
      setStatusPendingId(null);
    },
  });

  const data = rangeError ? [] : classesQuery.data ?? [];
  const showExportAction = data.length > 0 && !rangeError;
  const loading =
    subjectsQuery.isLoading ||
    teachersQuery.isLoading ||
    roomsQuery.isLoading ||
    studentsQuery.isLoading ||
    (!rangeError && classesQuery.isLoading);
  const queryError = rangeError ? null : classesQuery.error;
  const showRefreshAction = Boolean(queryError) || data.length > 0;
  const hasQuickFiltersActive =
    subjectFilter !== 'all' || teacherFilter !== 'all' || statusFilter !== 'all';
  const showQuickFilters = quickFiltersExpanded || hasQuickFiltersActive;
  const showInitialEmptyState =
    data.length === 0
    && !loading
    && !queryError
    && !rangeError
    && !hasQuickFiltersActive;
  const collapseInitialFilters = showInitialEmptyState && !emptyFiltersExpanded;
  const showFilterControls = !collapseInitialFilters;
  const trialPaginationResetKey = [subjectFilter, teacherFilter, statusFilter, fromInput, toInput].join('|');

  const handleQuickStatus = (cls: ClassSessionDTO, nextStatus: StatusKey) => {
    statusMutation.mutate({ cls, nextStatus });
  };

  const downloadCsv = (rows: ClassSessionDTO[]) => {
    const headers = ['ID', 'Materia', 'Profesor', 'Alumno', 'Inicio', 'Fin', 'Estado', 'Sala', 'Notas'];
    const csvRows = rows.map((cls) => [
      cls.classSessionId,
      cls.subjectName ?? cls.subjectId,
      cls.teacherName ?? cls.teacherId,
      cls.studentName ?? cls.studentId,
      cls.startAt,
      cls.endAt,
      cls.status,
      cls.roomName ?? cls.roomId ?? '',
      (cls.notes ?? '').replace(/\n/g, ' '),
    ]);
    const lines = [headers, ...csvRows].map((r) => r.map((v) => `"${String(v).replace(/"/g, '""')}"`).join(','));
    const blob = new Blob([lines.join('\n')], { type: 'text/csv;charset=utf-8;' });
    const url = URL.createObjectURL(blob);
    const link = document.createElement('a');
    link.href = url;
    link.download = 'trial-lessons.csv';
    link.click();
    URL.revokeObjectURL(url);
  };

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

  const pushToCalendarWithPrefill = (cls: ClassSessionDTO, subjectName?: string, studentName?: string) => {
    try {
      const prefill = createBookingPrefill({
        title: `Trial - ${subjectName ?? 'Clase'}`,
        startAt: cls.startAt,
        endAt: cls.endAt,
        customerPartyId: cls.studentId,
        customerName: studentName ?? cls.studentName ?? 'Alumno de Trial Lessons',
        notes: cls.notes ?? '',
        hint: 'Prefill creado desde Trial lessons',
      });
      if (typeof window !== 'undefined') {
        window.sessionStorage.setItem('booking-prefill', JSON.stringify(prefill));
      }
    } catch {
      // ignore prefill errors; just navigate
    }
    navigate('/estudio/calendario');
  };

  return (
    <Stack spacing={3}>
      <Stack direction={{ xs: 'column', md: 'row' }} justifyContent="space-between" alignItems="flex-start" spacing={2}>
        <Box>
          <Typography variant="overline" color="text.secondary">
            Escuela
          </Typography>
          <Typography variant="h4" fontWeight={800}>
            Trial lessons
          </Typography>
          <Typography color="text.secondary">
            Administra clases de prueba: horario, sala y profesor asignados.
          </Typography>
        </Box>
        <Stack direction="row" spacing={1}>
          {showExportAction && (
            <Button variant="outlined" onClick={() => downloadCsv(data)}>
              Exportar CSV
            </Button>
          )}
          <Button variant="outlined" onClick={openStudentDialog}>
            Nuevo alumno
          </Button>
          {showRefreshAction && (
            <Button
              variant="outlined"
              startIcon={<RefreshIcon />}
              onClick={() => void qc.invalidateQueries({ queryKey: ['trial-class-sessions'] })}
            >
              Refrescar
            </Button>
          )}
          <Button variant="contained" startIcon={<AddIcon />} onClick={openCreateDialog}>
            Nueva clase
          </Button>
        </Stack>
      </Stack>

      <TrialRequestQueue />

      <Paper sx={{ p: 2.5 }} variant="outlined">
        <Stack spacing={2}>
          {showFilterControls && (
            <>
              <Stack direction={{ xs: 'column', md: 'row' }} spacing={1.5} alignItems={{ md: 'center' }}>
                <TextField
                  label="Desde"
                  type="datetime-local"
                  value={fromInput}
                  onChange={(e) => setFromInput(e.target.value)}
                  InputLabelProps={{ shrink: true }}
                  fullWidth
                />
                <TextField
                  label="Hasta"
                  type="datetime-local"
                  value={toInput}
                  onChange={(e) => setToInput(e.target.value)}
                  InputLabelProps={{ shrink: true }}
                  fullWidth
                />
                <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                  <Button variant="outlined" size="small" onClick={() => applyRangePreset(7, 30)}>
                    Últimos 7d / próximos 30d
                  </Button>
                  <Button variant="outlined" size="small" onClick={() => applyRangePreset(0, 90)}>
                    Próximas 12 semanas
                  </Button>
                  <Button variant="text" size="small" onClick={resetFilters}>
                    Restablecer filtros
                  </Button>
                </Stack>
              </Stack>
              {rangeError && (
                <Alert
                  severity="warning"
                  action={
                    <Button color="inherit" size="small" onClick={resetFilters}>
                      Corregir rango
                    </Button>
                  }
                >
                  {rangeError} Ajusta las fechas o restablece los filtros.
                </Alert>
              )}
              {!hasQuickFiltersActive && (
                <Stack spacing={0.75} alignItems="flex-start">
                  <Button
                    variant="text"
                    size="small"
                    onClick={() => setQuickFiltersExpanded((current) => !current)}
                    sx={{ px: 0, textTransform: 'none' }}
                  >
                    {showQuickFilters ? 'Ocultar filtros rápidos' : 'Filtrar por materia, profesor y estado'}
                  </Button>
                  {!showQuickFilters && (
                    <Typography variant="body2" color="text.secondary" data-testid="trial-lessons-quick-filters-hint">
                      Empieza por el rango de fechas. Abre filtros rápidos solo si necesitas acotar materia, profesor o
                      estado.
                    </Typography>
                  )}
                </Stack>
              )}
              {showQuickFilters && chipFilters}
            </>
          )}
          {loading && <LinearProgress />}
          {queryError && (
            <Alert severity="error">
              {queryError instanceof Error ? queryError.message : 'Error al cargar clases.'}
            </Alert>
          )}
          {listError && (
            <Alert severity="warning">
              {listError}
            </Alert>
          )}
          {data.length === 0 && !loading && !rangeError && (
            <Alert
              severity="info"
              variant="outlined"
              data-testid="trial-lessons-empty-state"
              action={
                collapseInitialFilters ? (
                  <Button color="inherit" size="small" onClick={() => setEmptyFiltersExpanded(true)}>
                    Ajustar fechas
                  </Button>
                ) : undefined
              }
            >
              <Typography variant="subtitle2">Primeros pasos</Typography>
              <Typography variant="body2" color="text.secondary">
                Aún no hay clases de prueba en este rango. Empieza con Nueva clase para registrar horario,
                profesor y sala; si esperabas ver datos existentes, ajusta el rango de fechas.
              </Typography>
            </Alert>
          )}
          <LazyPaginatedList
            items={data}
            pagination={{ itemLabel: 'clases', initialRowsPerPage: 10, resetKey: trialPaginationResetKey }}
            renderItems={(visibleClasses) => (
              <Stack spacing={1.25}>
                {visibleClasses.map((cls) => {
                  const currentStatus = normalizeStatus(cls.status);
                  const meta = statusMeta[currentStatus];
                  const teacher = teachers.find((t) => t.teacherId === cls.teacherId);
                  const subject = subjects.find((s) => s.subjectId === cls.subjectId);
                  const room = rooms.find((r) => r.roomId === cls.roomId);
                  const student = students.find((p) => p.studentId === cls.studentId);
                  const rowPending = statusPendingId === cls.classSessionId;
                  const hasBooking = Boolean(cls.bookingId);
                  const updatedDisplay = cls.updatedAt
                    ? formatDateTime(cls.updatedAt)
                    : formatDateTime(cls.endAt ?? cls.startAt);
                  return (
                    <Paper
                      key={cls.classSessionId}
                      data-testid={`trial-lesson-row-${cls.classSessionId}`}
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
                          <Stack direction="row" spacing={1} alignItems="center" sx={{ mt: 0.5 }}>
                            <Chip
                              size="small"
                              color={hasBooking ? 'success' : 'default'}
                              label={hasBooking ? `Reserva #${cls.bookingId}` : 'Sin reserva vinculada'}
                            />
                            <Button
                              size="small"
                              variant="text"
                              sx={{ textTransform: 'none', minWidth: 0 }}
                              onClick={() => pushToCalendarWithPrefill(cls, subject?.name, student?.displayName)}
                            >
                              {hasBooking ? 'Abrir calendario' : 'Crear en calendario'}
                            </Button>
                          </Stack>
                          {cls.notes && (
                            <MarkdownText variant="body2" color="text.secondary" sx={{ mt: 0.5 }}>
                              {cls.notes}
                            </MarkdownText>
                          )}
                          <Typography variant="caption" color="text.secondary">
                            Última actualización: {updatedDisplay || 'No disponible'}
                          </Typography>
                        </Box>
                        <Stack direction="row" spacing={1} alignItems="center">
                          <Button variant="outlined" size="small" onClick={() => openEditDialog(cls)}>
                            Editar
                          </Button>
                          {currentStatus !== 'realizada' && (
                            <Button
                              variant="text"
                              size="small"
                              startIcon={
                                rowPending
                                  ? <CircularProgress size={14} />
                                  : <CheckCircleIcon fontSize="small" />
                              }
                              onClick={() => handleQuickStatus(cls, 'realizada')}
                              disabled={rowPending}
                            >
                              Realizada
                            </Button>
                          )}
                          {currentStatus !== 'cancelada' && (
                            <Button
                              variant="text"
                              size="small"
                              color="inherit"
                              startIcon={
                                rowPending
                                  ? <CircularProgress size={14} />
                                  : <CancelIcon fontSize="small" />
                              }
                              onClick={() => handleQuickStatus(cls, 'cancelada')}
                              disabled={rowPending}
                            >
                              Cancelar
                            </Button>
                          )}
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

      <Snackbar
        open={Boolean(statusToast)}
        autoHideDuration={3000}
        onClose={() => setStatusToast(null)}
        message={statusToast ?? ''}
        anchorOrigin={{ vertical: 'bottom', horizontal: 'center' }}
      />

      <Dialog open={dialogOpen} onClose={closeDialog} fullWidth maxWidth="sm">
        <DialogTitle>{editing ? 'Editar clase de prueba' : 'Nueva clase de prueba'}</DialogTitle>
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
            <TextField
              select
              label="Estado"
              value={form.status}
              onChange={(e) => {
                const nextStatus = e.target.value.trim();
                setForm((prev) => ({ ...prev, status: isStatusKey(nextStatus) ? nextStatus : prev.status }));
              }}
              helperText="Se sincroniza con la reserva asociada cuando exista."
              fullWidth
            >
              {STATUS_OPTIONS.map((st) => (
                <MenuItem key={st} value={st}>
                  {statusMeta[st].label}
                </MenuItem>
              ))}
            </TextField>
            <Grid container spacing={2}>
              <Grid item xs={12} sm={6}>
                <TextField
                  label="Inicio"
                  type="datetime-local"
                  value={form.startAt}
                  onChange={(e) => handleDateChange(e.target.value, 45)}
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
              label="Notas"
              value={form.notes}
              onChange={(e) => setForm((prev) => ({ ...prev, notes: e.target.value }))}
              fullWidth
              multiline
              minRows={2}
            />
            {(createMutation.isError || updateMutation.isError) && (
              <Alert severity="error">
                {createMutation.error instanceof Error
                  ? createMutation.error.message
                  : updateMutation.error instanceof Error
                    ? updateMutation.error.message
                    : 'No se pudo guardar.'}
              </Alert>
            )}
            {formError && <Alert severity="error">{formError}</Alert>}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={closeDialog}>Cancelar</Button>
          <Button
            variant="contained"
            onClick={() => { void handleSubmit(); }}
            disabled={createMutation.isPending || updateMutation.isPending}
          >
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
              label="Correo"
              type="email"
              value={studentForm.email}
              onChange={(e) => setStudentForm((prev) => ({ ...prev, email: e.target.value }))}
              fullWidth
            />
            <TextField
              type="tel"
              label="Teléfono"
              value={studentForm.phone}
              onChange={(e) => setStudentForm((prev) => ({ ...prev, phone: e.target.value }))}
              fullWidth
            />
            <TextField
              label="Notas"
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
            Crear alumno
          </Button>
        </DialogActions>
      </Dialog>
    </Stack>
  );
}
