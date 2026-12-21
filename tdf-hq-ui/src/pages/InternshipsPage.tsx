import MarkdownText from '../components/MarkdownText';
import { useEffect, useMemo, useState } from 'react';
import {
  Alert,
  Box,
  Button,
  Card,
  CardContent,
  Chip,
  FormControl,
  InputLabel,
  LinearProgress,
  MenuItem,
  Select,
  Stack,
  Table,
  TableContainer,
  TableBody,
  TableCell,
  TableHead,
  TableRow,
  TextField,
  Typography,
} from '@mui/material';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Link as RouterLink } from 'react-router-dom';
import { Internships } from '../api/internships';
import type {
  InternProfileUpdate,
  InternProjectCreate,
  InternProjectUpdate,
  InternTaskCreate,
  InternTaskUpdate,
  InternTodoCreate,
  InternTodoUpdate,
  InternTimeEntryDTO,
  InternPermissionCreate,
  InternPermissionUpdate,
} from '../api/types';
import { useSession } from '../session/SessionContext';
import { parseDateForDisplay } from '../utils/dateOnly';
import { hasInternshipsAccess, hasInternshipsAdminAccess, normalizeAccessRoles } from '../utils/accessControl';
import { formatDateForUser, formatDateTimeForUser } from '../utils/formatters';
import ConfirmDialog from '../components/ConfirmDialog';

const TASK_STATUS_OPTIONS = [
  { value: 'todo', label: 'Pendiente' },
  { value: 'doing', label: 'En progreso' },
  { value: 'blocked', label: 'Bloqueada' },
  { value: 'done', label: 'Lista' },
  { value: 'cancelled', label: 'Cancelada' },
];

const PROJECT_STATUS_OPTIONS = [
  { value: 'active', label: 'Activo' },
  { value: 'paused', label: 'En pausa' },
  { value: 'completed', label: 'Completado' },
  { value: 'cancelled', label: 'Cancelado' },
];

const PERMISSION_STATUS_LABELS: Record<string, string> = {
  pending: 'Pendiente',
  approved: 'Aprobado',
  rejected: 'Rechazado',
  cancelled: 'Cancelado',
};

const PLAYBOOK_OVERVIEW = [
  {
    title: 'Plan 8–12 semanas',
    detail: 'Objetivos claros por semana, con entregables y métricas visibles.',
  },
  {
    title: 'Rotaciones guiadas',
    detail: 'Estudio, A&R, marketing, data y operaciones para descubrir afinidad.',
  },
  {
    title: 'Proyecto estrella',
    detail: 'Un proyecto con impacto real, documentado y presentado al cierre.',
  },
];

const PLAYBOOK_RITUALS = [
  {
    title: 'Daily 10 min',
    detail: 'Prioridades del día y bloqueos.',
  },
  {
    title: 'Revisión semanal',
    detail: 'Avances, aprendizajes y siguiente meta.',
  },
  {
    title: 'Retro mensual',
    detail: 'Feedback accionable y ajuste de plan.',
  },
  {
    title: 'Demo day',
    detail: 'Presentación final con métricas e impacto.',
  },
];

const PLAYBOOK_PROJECT_DESCRIPTION =
  'Plan base de prácticas con rotaciones, proyecto estrella y rituales de seguimiento.';

const PLAYBOOK_TASK_TEMPLATES = [
  {
    title: 'Kickoff + objetivos SMART',
    description: 'Definir expectativas, entregables y métricas de éxito.',
  },
  {
    title: 'Mapa de competencias + áreas de interés',
    description: 'Priorizar habilidades y áreas donde aportar mayor valor.',
  },
  {
    title: 'Onboarding de herramientas y procesos',
    description: 'Accesos, workflow interno y normas de calidad.',
  },
  {
    title: 'Rotación 1: Estudio / producción',
    description: 'Apoyo en sesiones, documentación y preparación técnica.',
  },
  {
    title: 'Rotación 2: A&R y scouting',
    description: 'Investigación de artistas, briefs y oportunidades.',
  },
  {
    title: 'Rotación 3: Marketing y growth',
    description: 'Ejecución de contenido, campañas y análisis de resultados.',
  },
  {
    title: 'Rotación 4: Operaciones y data',
    description: 'Procesos internos, dashboards y optimizaciones.',
  },
  {
    title: 'Proyecto estrella: alcance + plan',
    description: 'Definir problema, alcance, entregables y cronograma.',
  },
  {
    title: 'Proyecto estrella: ejecución',
    description: 'Implementación y coordinación con stakeholders.',
  },
  {
    title: 'Proyecto estrella: entrega + métricas',
    description: 'Resultados, métricas y recomendaciones.',
  },
  {
    title: 'Portafolio interno + documentación',
    description: 'Registrar aprendizajes, procesos y evidencias.',
  },
  {
    title: 'Demo day + retro final',
    description: 'Presentación final y retroalimentación 360°.',
  },
];

const PERSONAL_CHECKLIST_TODOS = [
  '[Prácticas] Daily de 10 min: prioridades y bloqueos',
  '[Prácticas] Revisión semanal con mentor',
  '[Prácticas] Actualizar portafolio interno',
  '[Prácticas] Registrar aprendizaje clave',
  '[Prácticas] Preparar demo day',
];
const emptyAdminHoursMessage =
  'Todavía no hay registros de horas en esta vista. Cuando llegue el primer clock-in, aquí aparecerán entrada, salida y horas.';
const emptySelfHoursMessage =
  'Todavía no hay registros de horas. Usa Clock-in para iniciar tu primera jornada; luego aquí verás entrada, salida y horas.';

const formatDate = (value?: string | null) => {
  if (!value) return '—';
  const date = parseDateForDisplay(value);
  if (!date) return value;
  return formatDateForUser(date);
};

const formatDateTime = (value?: string | null) => {
  if (!value) return '—';
  return formatDateTimeForUser(value);
};

const resolveEntryMinutes = (entry: InternTimeEntryDTO) => {
  if (entry.iteDurationMinutes != null) return entry.iteDurationMinutes;
  if (!entry.iteClockOut) return null;
  const start = new Date(entry.iteClockIn).getTime();
  const end = new Date(entry.iteClockOut).getTime();
  if (Number.isNaN(start) || Number.isNaN(end)) return null;
  return Math.max(0, Math.floor((end - start) / 60000));
};

const normalizeTitle = (value: string) => value.trim().toLowerCase();

const minutesToHours = (minutes: number) => (minutes / 60).toFixed(2);
const formatCountLabel = (count: number, singular: string, plural: string) =>
  `${count} ${count === 1 ? singular : plural}`;
const normalizeOptional = (value?: string | null) => {
  const trimmed = value?.trim() ?? '';
  return trimmed === '' ? null : trimmed;
};

const normalizeCreateOptional = (value?: string | null) => {
  const trimmed = value?.trim() ?? '';
  return trimmed === '' ? undefined : trimmed;
};

const normalizeOptionalInt = (value?: string | null) => {
  const trimmed = value?.trim() ?? '';
  if (trimmed === '') return null;
  if (!/^\d+$/.test(trimmed)) return undefined;
  const parsed = Number.parseInt(trimmed, 10);
  if (!Number.isSafeInteger(parsed) || parsed < 0) return undefined;
  return parsed;
};

interface InternProjectForm {
  ipcTitle: string;
  ipcDescription: string;
  ipcStatus: string;
  ipcStartAt: string;
  ipcDueAt: string;
}

interface InternTaskForm {
  itcProjectId: string;
  itcTitle: string;
  itcDescription: string;
  itcAssignedTo: number | null;
  itcDueAt: string;
}

const buildEmptyTaskForm = (): InternTaskForm => ({
  itcProjectId: '',
  itcTitle: '',
  itcDescription: '',
  itcAssignedTo: null,
  itcDueAt: '',
});

const buildEmptyPermissionForm = (): InternPermissionCreate => ({
  ipcCategory: '',
  ipcReason: '',
  ipcStartAt: '',
  ipcEndAt: '',
});

export default function InternshipsPage() {
  const { session } = useSession();
  const qc = useQueryClient();
  const normalizedRoles = useMemo(() => normalizeAccessRoles(session?.roles), [session?.roles]);
  const isAdmin = useMemo(
    () => hasInternshipsAdminAccess(session?.roles, session?.modules),
    [session?.modules, session?.roles],
  );
  const isIntern = useMemo(
    () => normalizedRoles.includes('intern'),
    [normalizedRoles],
  );
  const canAccess = useMemo(
    () => hasInternshipsAccess(session?.roles, session?.modules),
    [session?.modules, session?.roles],
  );

  const [selectedPartyId, setSelectedPartyId] = useState<number | null>(null);
  const [progressDraft, setProgressDraft] = useState<Record<string, number>>({});
  const [signupFeedback, setSignupFeedback] = useState<string | null>(null);
  const [playbookAssigneeId, setPlaybookAssigneeId] = useState<number | ''>('');
  const [playbookFeedback, setPlaybookFeedback] = useState<{ type: 'success' | 'error'; message: string } | null>(null);
  const [checklistFeedback, setChecklistFeedback] = useState<{ type: 'success' | 'error'; message: string } | null>(null);
  const [profileFeedback, setProfileFeedback] = useState<{ type: 'success' | 'error'; message: string } | null>(null);

  const [projectForm, setProjectForm] = useState<InternProjectForm>({
    ipcTitle: '',
    ipcDescription: '',
    ipcStatus: 'active',
    ipcStartAt: '',
    ipcDueAt: '',
  });
  const [showProjectComposer, setShowProjectComposer] = useState(false);
  const [profileForm, setProfileForm] = useState({
    startAt: '',
    endAt: '',
    requiredHours: '',
    skills: '',
    areas: '',
  });
  const [taskForm, setTaskForm] = useState<InternTaskForm>(buildEmptyTaskForm);
  const [showTaskComposer, setShowTaskComposer] = useState(false);
  const [todoForm, setTodoForm] = useState<InternTodoCreate>({ itdcText: '' });
  const [permissionForm, setPermissionForm] = useState<InternPermissionCreate>(buildEmptyPermissionForm);
  const [showPermissionComposer, setShowPermissionComposer] = useState(false);

  const entriesScope = isAdmin ? (selectedPartyId ?? 'all') : 'self';
  const internsQuery = useQuery({
    queryKey: ['internships', 'interns'],
    queryFn: Internships.listInterns,
    enabled: isAdmin,
  });
  const profileQuery = useQuery({
    queryKey: ['internships', 'profile'],
    queryFn: Internships.getProfile,
    enabled: isIntern,
  });
  const projectsQuery = useQuery({
    queryKey: ['internships', 'projects'],
    queryFn: Internships.listProjects,
    enabled: canAccess,
  });
  const tasksQuery = useQuery({
    queryKey: ['internships', 'tasks'],
    queryFn: Internships.listTasks,
    enabled: canAccess,
  });
  const todosQuery = useQuery({
    queryKey: ['internships', 'todos'],
    queryFn: Internships.listTodos,
    enabled: canAccess,
  });
  const entriesQuery = useQuery({
    queryKey: ['internships', 'time-entries', entriesScope],
    queryFn: () => Internships.listTimeEntries(isAdmin ? selectedPartyId : null),
    enabled: canAccess,
  });
  const permissionsQuery = useQuery({
    queryKey: ['internships', 'permissions'],
    queryFn: Internships.listPermissions,
    enabled: canAccess,
  });
  const interns = useMemo(() => internsQuery.data ?? [], [internsQuery.data]);

  useEffect(() => {
    if (!profileQuery.data) return;
    setProfileForm({
      startAt: profileQuery.data.ipStartAt ?? '',
      endAt: profileQuery.data.ipEndAt ?? '',
      requiredHours: profileQuery.data.ipRequiredHours?.toString() ?? '',
      skills: profileQuery.data.ipSkills ?? '',
      areas: profileQuery.data.ipAreas ?? '',
    });
  }, [profileQuery.data]);

  useEffect(() => {
    if (!tasksQuery.data) return;
    const next: Record<string, number> = {};
    tasksQuery.data.forEach((task) => {
      next[task.itId] = task.itProgress;
    });
    setProgressDraft(next);
  }, [tasksQuery.data]);

  useEffect(() => {
    if (!isAdmin) {
      if (selectedPartyId !== null) setSelectedPartyId(null);
      return;
    }
    if (interns.length < 2) {
      if (selectedPartyId !== null) setSelectedPartyId(null);
      return;
    }
    if (selectedPartyId != null && !interns.some((intern) => intern.isPartyId === selectedPartyId)) {
      setSelectedPartyId(null);
    }
  }, [interns, isAdmin, selectedPartyId]);

  const profileRequiredHoursError = useMemo(() => {
    const trimmed = profileForm.requiredHours.trim();
    if (trimmed === '') return null;
    return normalizeOptionalInt(trimmed) !== undefined
      ? null
      : 'Ingresa un número entero no negativo.';
  }, [profileForm.requiredHours]);

  const createProjectMutation = useMutation({
    mutationFn: (payload: InternProjectCreate) => Internships.createProject(payload),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['internships', 'projects'] });
      setProjectForm({ ipcTitle: '', ipcDescription: '', ipcStatus: 'active', ipcStartAt: '', ipcDueAt: '' });
      setShowProjectComposer(false);
    },
  });
  const updateProfileMutation = useMutation({
    mutationFn: (payload: InternProfileUpdate) => Internships.updateProfile(payload),
    onMutate: () => setProfileFeedback(null),
    onSuccess: () => {
      setProfileFeedback({ type: 'success', message: 'Perfil actualizado.' });
      void qc.invalidateQueries({ queryKey: ['internships', 'profile'] });
    },
    onError: () => setProfileFeedback({ type: 'error', message: 'No se pudo guardar el perfil.' }),
  });
  const updateProjectMutation = useMutation({
    mutationFn: ({ projectId, payload }: { projectId: string; payload: InternProjectUpdate }) =>
      Internships.updateProject(projectId, payload),
    onSuccess: () => void qc.invalidateQueries({ queryKey: ['internships', 'projects'] }),
  });
  const createTaskMutation = useMutation({
    mutationFn: (payload: InternTaskCreate) => Internships.createTask(payload),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['internships', 'tasks'] });
      setTaskForm(buildEmptyTaskForm());
      setShowTaskComposer(false);
    },
  });
  const updateTaskMutation = useMutation({
    mutationFn: ({ taskId, payload }: { taskId: string; payload: InternTaskUpdate }) =>
      Internships.updateTask(taskId, payload),
    onSuccess: () => void qc.invalidateQueries({ queryKey: ['internships', 'tasks'] }),
  });
  const createTodoMutation = useMutation({
    mutationFn: (payload: InternTodoCreate) => Internships.createTodo(payload),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['internships', 'todos'] });
      setTodoForm({ itdcText: '' });
    },
  });
  const updateTodoMutation = useMutation({
    mutationFn: ({ todoId, payload }: { todoId: string; payload: InternTodoUpdate }) =>
      Internships.updateTodo(todoId, payload),
    onSuccess: () => void qc.invalidateQueries({ queryKey: ['internships', 'todos'] }),
  });
  const [pendingTodoDelete, setPendingTodoDelete] = useState<{ todoId: string; text: string } | null>(null);
  const deleteTodoMutation = useMutation({
    mutationFn: (todoId: string) => Internships.deleteTodo(todoId),
    onSuccess: () => void qc.invalidateQueries({ queryKey: ['internships', 'todos'] }),
  });
  const clockInMutation = useMutation({
    mutationFn: () => Internships.clockIn({}),
    onSuccess: () => void qc.invalidateQueries({ queryKey: ['internships', 'time-entries'] }),
  });
  const clockOutMutation = useMutation({
    mutationFn: () => Internships.clockOut({}),
    onSuccess: () => void qc.invalidateQueries({ queryKey: ['internships', 'time-entries'] }),
  });
  const createPermissionMutation = useMutation({
    mutationFn: (payload: InternPermissionCreate) => Internships.createPermission(payload),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['internships', 'permissions'] });
      setPermissionForm(buildEmptyPermissionForm());
      setShowPermissionComposer(false);
    },
  });
  const updatePermissionMutation = useMutation({
    mutationFn: ({ permissionId, payload }: { permissionId: string; payload: InternPermissionUpdate }) =>
      Internships.updatePermission(permissionId, payload),
    onSuccess: () => void qc.invalidateQueries({ queryKey: ['internships', 'permissions'] }),
  });
  const seedPlaybookMutation = useMutation({
    mutationFn: async ({
      projectId,
      projectTitle,
      assigneeId,
      tasksToCreate,
    }: {
      projectId: string | null;
      projectTitle: string;
      assigneeId: number | null;
      tasksToCreate: typeof PLAYBOOK_TASK_TEMPLATES;
    }) => {
      let finalProjectId = projectId;
      let projectCreated = false;
      if (!finalProjectId) {
        const project = await Internships.createProject({
          ipcTitle: projectTitle,
          ipcDescription: PLAYBOOK_PROJECT_DESCRIPTION,
          ipcStatus: 'active',
        });
        finalProjectId = project.ipId;
        projectCreated = true;
      }
      if (tasksToCreate.length === 0) {
        return { projectCreated, created: 0, failed: 0, total: 0 };
      }
      const results = await Promise.allSettled(
        tasksToCreate.map((task) =>
          Internships.createTask({
            itcProjectId: finalProjectId,
            itcTitle: task.title,
            itcDescription: task.description,
            ...(assigneeId != null ? { itcAssignedTo: assigneeId } : {}),
          }),
        ),
      );
      const failed = results.filter((result) => result.status === 'rejected').length;
      const created = results.length - failed;
      return { projectCreated, created, failed, total: results.length };
    },
    onMutate: () => setPlaybookFeedback(null),
    onSuccess: ({ projectCreated, created, failed, total }) => {
      if (total === 0) {
        setPlaybookFeedback({ type: 'success', message: 'El plan ya estaba completo.' });
        return;
      }
      if (failed === 0) {
        setPlaybookFeedback({
          type: 'success',
          message: projectCreated
            ? 'Plan base creado. Ya puedes asignar avances en tareas.'
            : 'Se completaron las tareas faltantes del plan.',
        });
        return;
      }
      if (failed === total) {
        setPlaybookFeedback({
          type: 'error',
          message: projectCreated
            ? 'Plan base creado, pero no se pudieron generar las tareas. Intenta de nuevo.'
            : 'No se pudieron crear las tareas faltantes del plan.',
        });
        return;
      }
      setPlaybookFeedback({
        type: 'error',
        message: `Se crearon ${created} tareas y fallaron ${failed}. Reintenta las pendientes.`,
      });
    },
    onError: () => setPlaybookFeedback({ type: 'error', message: 'No se pudo crear el plan base. Intenta de nuevo.' }),
    onSettled: () => {
      void qc.invalidateQueries({ queryKey: ['internships', 'projects'] });
      void qc.invalidateQueries({ queryKey: ['internships', 'tasks'] });
    },
  });
  const seedChecklistMutation = useMutation({
    mutationFn: async ({ todosToCreate }: { todosToCreate: string[] }) => {
      if (todosToCreate.length === 0) {
        return { created: 0, failed: 0, total: 0 };
      }
      const results = await Promise.allSettled(
        todosToCreate.map((text) => Internships.createTodo({ itdcText: text })),
      );
      const failed = results.filter((result) => result.status === 'rejected').length;
      const created = results.length - failed;
      return { created, failed, total: results.length };
    },
    onMutate: () => setChecklistFeedback(null),
    onSuccess: ({ created, failed, total }) => {
      if (total === 0) {
        setChecklistFeedback({ type: 'success', message: 'El checklist ya estaba completo.' });
        return;
      }
      if (failed === 0) {
        setChecklistFeedback({ type: 'success', message: 'Checklist personal creado en tus to-dos.' });
        return;
      }
      if (failed === total) {
        setChecklistFeedback({ type: 'error', message: 'No se pudo crear el checklist.' });
        return;
      }
      setChecklistFeedback({
        type: 'error',
        message: `Se crearon ${created} items y fallaron ${failed}. Reintenta los faltantes.`,
      });
    },
    onError: () => setChecklistFeedback({ type: 'error', message: 'No se pudo crear el checklist.' }),
    onSettled: () => void qc.invalidateQueries({ queryKey: ['internships', 'todos'] }),
  });

  const projects = projectsQuery.data ?? [];
  const tasks = tasksQuery.data ?? [];
  const showProjectCountChip = projects.length > 0;
  const showTaskCountChip = tasks.length > 0;
  const todos = todosQuery.data ?? [];
  const pendingTodoCount = todos.filter((todo) => !todo.itdDone).length;
  const showTodoCountChip = pendingTodoCount > 0;
  const hasTodoDraft = todoForm.itdcText.trim().length > 0;
  const entries = entriesQuery.data ?? [];
  const showFirstRunAdminHoursEmptyState =
    isAdmin && internsQuery.isSuccess && entriesQuery.isSuccess && interns.length === 0 && entries.length === 0;
  const showRegistrationLinkCard = isAdmin && !showFirstRunAdminHoursEmptyState;
  const permissions = permissionsQuery.data ?? [];
  const showPermissionCountChip = permissions.length > 0;
  const singleAvailableIntern = isAdmin && interns.length === 1 ? interns[0] : null;
  const showInternFilter = isAdmin && interns.length > 1;
  const sessionPartyId = session?.partyId ?? null;
  const isSelfView = !isAdmin || (selectedPartyId != null && selectedPartyId === sessionPartyId);
  const selectedAssignee = interns.find((intern) => intern.isPartyId === playbookAssigneeId) ?? null;
  const playbookProjectTitle = selectedAssignee
    ? `Plan de prácticas - ${selectedAssignee.isName} (#${selectedAssignee.isPartyId})`
    : 'Plan de prácticas';
  const playbookProjectKey = normalizeTitle(playbookProjectTitle);
  const playbookProject = projects.find((project) => normalizeTitle(project.ipTitle) === playbookProjectKey) ?? null;
  const playbookProjectExists = playbookProject != null;
  const playbookTaskTitles = new Set(
    tasks
      .filter((task) => (playbookProject ? task.itProjectId === playbookProject.ipId : false))
      .map((task) => normalizeTitle(task.itTitle)),
  );
  const missingPlaybookTasks = playbookProjectExists
    ? PLAYBOOK_TASK_TEMPLATES.filter((task) => !playbookTaskTitles.has(normalizeTitle(task.title)))
    : PLAYBOOK_TASK_TEMPLATES;
  const checklistTitles = new Set(todos.map((todo) => normalizeTitle(todo.itdText)));
  const missingChecklist = PERSONAL_CHECKLIST_TODOS.filter(
    (text) => !checklistTitles.has(normalizeTitle(text)),
  );
  const playbookDataReady = projectsQuery.isSuccess && tasksQuery.isSuccess;
  const checklistDataReady = todosQuery.isSuccess;
  const canSeedPlaybook = isAdmin && playbookDataReady && missingPlaybookTasks.length > 0 && !seedPlaybookMutation.isPending;
  const canSeedChecklist = isIntern && checklistDataReady && missingChecklist.length > 0 && !seedChecklistMutation.isPending;
  const showPlaybookAssigneeField = isAdmin && internsQuery.isSuccess && interns.length > 0;
  const showPlaybookUnassignedGuidance = isAdmin && internsQuery.isSuccess && interns.length === 0;
  const playbookSeedActionLabel = seedPlaybookMutation.isPending
    ? 'Creando…'
    : showPlaybookUnassignedGuidance
      ? playbookProjectExists
        ? 'Completar plan base sin asignar'
        : 'Generar plan base sin asignar'
      : playbookProjectExists
        ? 'Completar plan base'
        : 'Generar plan base';

  const openEntry = isSelfView ? (entries.find((entry) => !entry.iteClockOut) ?? null) : null;
  const totalMinutes = entries.reduce((sum, entry) => sum + (resolveEntryMinutes(entry) ?? 0), 0);
  const showReadOnlyAdminHoursView = isAdmin && !isSelfView;
  const totalHoursSummaryLabel = showReadOnlyAdminHoursView
    ? `${minutesToHours(totalMinutes)} h registradas en esta vista`
    : `${minutesToHours(totalMinutes)} h registradas`;
  const showHoursEmptyState = !showFirstRunAdminHoursEmptyState && entries.length === 0;
  const hoursEmptyStateMessage = isAdmin ? emptyAdminHoursMessage : emptySelfHoursMessage;

  const signupPath = '/login?signup=1&intent=internships';
  const signupUrl = typeof window !== 'undefined' ? `${window.location.origin}${signupPath}` : signupPath;

  const handleCopySignup = async () => {
    if (!signupUrl) return;
    try {
      await navigator.clipboard.writeText(signupUrl);
      setSignupFeedback('Link copiado.');
    } catch {
      setSignupFeedback('No se pudo copiar. Usa el link manual.');
    }
  };

  const resetProjectComposer = () => {
    setProjectForm({ ipcTitle: '', ipcDescription: '', ipcStatus: 'active', ipcStartAt: '', ipcDueAt: '' });
    setShowProjectComposer(false);
  };

  const resetTaskComposer = () => {
    setTaskForm(buildEmptyTaskForm());
    setShowTaskComposer(false);
  };

  const resetPermissionComposer = () => {
    setPermissionForm(buildEmptyPermissionForm());
    setShowPermissionComposer(false);
  };

  if (!canAccess) {
    return (
      <Stack spacing={2}>
        <Typography variant="h5" fontWeight={700}>Prácticas pre-profesionales</Typography>
        <Alert severity="warning">Tu usuario no tiene acceso a este módulo.</Alert>
      </Stack>
    );
  }

  return (
    <Stack spacing={3}>
      <Stack spacing={0.5}>
        <Typography variant="overline" color="text.secondary">
          Talento / Prácticas
        </Typography>
        <Typography variant="h4" fontWeight={800}>
          Prácticas pre-profesionales
        </Typography>
        <Typography color="text.secondary">
          Gestiona proyectos, tareas, to-dos, control horario y permisos de pasantes/practicantes.
        </Typography>
      </Stack>

      {showRegistrationLinkCard && (
        <Card>
          <CardContent>
            <Stack spacing={1.5}>
              <Typography variant="h6" fontWeight={700}>Link de registro para pasantes</Typography>
              <TextField
                label="Link de registro"
                value={signupUrl}
                InputProps={{ readOnly: true }}
                fullWidth
              />
              <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems="center">
                <Button variant="contained" onClick={() => void handleCopySignup()}>
                  Copiar link
                </Button>
                {signupFeedback && <Typography variant="body2" color="text.secondary">{signupFeedback}</Typography>}
              </Stack>
            </Stack>
          </CardContent>
        </Card>
      )}

      <Card>
        <CardContent>
          <Stack spacing={2}>
            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} justifyContent="space-between">
              <Typography variant="h6" fontWeight={700}>Playbook de prácticas</Typography>
              <Chip label="Guía 8–12 semanas" variant="outlined" />
            </Stack>
            <Typography color="text.secondary">
              Usa este playbook como guía estándar para onboarding, rotaciones, proyecto estrella y seguimiento.
            </Typography>
            <Stack spacing={1}>
              {PLAYBOOK_OVERVIEW.map((item) => (
                <Box
                  key={item.title}
                  sx={{
                    borderRadius: 2,
                    border: '1px solid',
                    borderColor: 'divider',
                    px: 2,
                    py: 1.5,
                  }}
                >
                  <Typography fontWeight={600}>{item.title}</Typography>
                  <Typography variant="body2" color="text.secondary">
                    {item.detail}
                  </Typography>
                </Box>
              ))}
            </Stack>
            <Stack spacing={1}>
              <Typography variant="subtitle2" fontWeight={700}>Formato de seguimiento</Typography>
              <Stack direction={{ xs: 'column', md: 'row' }} spacing={1}>
                {PLAYBOOK_RITUALS.map((ritual) => (
                  <Box
                    key={ritual.title}
                    sx={{
                      flex: 1,
                      borderRadius: 2,
                      border: '1px solid',
                      borderColor: 'divider',
                      px: 2,
                      py: 1.5,
                    }}
                  >
                    <Typography fontWeight={600}>{ritual.title}</Typography>
                    <Typography variant="body2" color="text.secondary">
                      {ritual.detail}
                    </Typography>
                  </Box>
                ))}
              </Stack>
            </Stack>
            <Stack direction={{ xs: 'column', md: 'row' }} spacing={1} alignItems={{ md: 'center' }}>
              {isAdmin && (
                <>
                  {showPlaybookAssigneeField ? (
                    <FormControl size="small" sx={{ minWidth: 240 }}>
                      <InputLabel id="playbook-assignee-label">Asignar plan a</InputLabel>
                      <Select
                        labelId="playbook-assignee-label"
                        label="Asignar plan a"
                        value={playbookAssigneeId}
                        onChange={(event) =>
                          setPlaybookAssigneeId(event.target.value === '' ? '' : Number(event.target.value))
                        }
                      >
                        <MenuItem value="">Sin asignar</MenuItem>
                        {interns.map((intern) => (
                          <MenuItem key={intern.isPartyId} value={intern.isPartyId}>{intern.isName}</MenuItem>
                        ))}
                      </Select>
                    </FormControl>
                  ) : showPlaybookUnassignedGuidance ? (
                    <Typography variant="body2" color="text.secondary">
                      Todavía no hay pasantes para asignar. Si generas el plan ahora, quedará sin asignar.
                    </Typography>
                  ) : null}
                  <Button
                    variant="contained"
                    onClick={() =>
                      void seedPlaybookMutation.mutateAsync({
                        projectId: playbookProject?.ipId ?? null,
                        projectTitle: playbookProjectTitle,
                        assigneeId: playbookAssigneeId === '' ? null : playbookAssigneeId,
                        tasksToCreate: missingPlaybookTasks,
                      })
                    }
                    disabled={!canSeedPlaybook}
                  >
                    {playbookSeedActionLabel}
                  </Button>
                </>
              )}
              {isIntern && (
                <Button
                  variant="outlined"
                  onClick={() => void seedChecklistMutation.mutateAsync({ todosToCreate: missingChecklist })}
                  disabled={!canSeedChecklist}
                >
                  {seedChecklistMutation.isPending ? 'Creando…' : 'Crear checklist personal'}
                </Button>
              )}
              {playbookProjectExists && isAdmin && (
                <Typography variant="body2" color="text.secondary">
                  {missingPlaybookTasks.length === 0
                    ? 'El plan base ya está completo.'
                    : 'Plan existente: se crearán solo las tareas faltantes.'}
                </Typography>
              )}
            </Stack>
            {playbookFeedback && <Alert severity={playbookFeedback.type}>{playbookFeedback.message}</Alert>}
            {checklistFeedback && <Alert severity={checklistFeedback.type}>{checklistFeedback.message}</Alert>}
          </Stack>
        </CardContent>
      </Card>

      {isIntern && (
        <Card>
          <CardContent>
            <Stack spacing={2}>
              <Typography variant="h6" fontWeight={700}>Perfil de prácticas</Typography>
              {profileQuery.isError && (
                <Alert severity="warning">No se pudo cargar tu perfil de prácticas.</Alert>
              )}
              <Stack direction={{ xs: 'column', md: 'row' }} spacing={2}>
                <TextField
                  label="Inicio de prácticas"
                  type="date"
                  value={profileForm.startAt}
                  onChange={(event) => setProfileForm((prev) => ({ ...prev, startAt: event.target.value }))}
                  InputLabelProps={{ shrink: true }}
                  fullWidth
                />
                <TextField
                  label="Fin de prácticas"
                  type="date"
                  value={profileForm.endAt}
                  onChange={(event) => setProfileForm((prev) => ({ ...prev, endAt: event.target.value }))}
                  InputLabelProps={{ shrink: true }}
                  fullWidth
                />
                <TextField
                  label="Horas requeridas"
                  type="number"
                  value={profileForm.requiredHours}
                  onChange={(event) => setProfileForm((prev) => ({ ...prev, requiredHours: event.target.value }))}
                  inputProps={{ min: 0, step: 1 }}
                  fullWidth
                  error={Boolean(profileRequiredHoursError)}
                  helperText={profileRequiredHoursError ?? undefined}
                />
              </Stack>
              <TextField
                label="Habilidades / skills"
                value={profileForm.skills}
                onChange={(event) => setProfileForm((prev) => ({ ...prev, skills: event.target.value }))}
                multiline
                minRows={2}
                fullWidth
              />
              <TextField
                label="Áreas de práctica de interés"
                value={profileForm.areas}
                onChange={(event) => setProfileForm((prev) => ({ ...prev, areas: event.target.value }))}
                multiline
                minRows={2}
                fullWidth
              />
              <Stack direction="row" spacing={1} alignItems="center">
                <Button
                  variant="contained"
                  onClick={() => {
                    if (profileRequiredHoursError) {
                      setProfileFeedback({ type: 'error', message: profileRequiredHoursError });
                      return;
                    }
                    const requiredHours = normalizeOptionalInt(profileForm.requiredHours);
                    const payload: InternProfileUpdate = {
                      ipuStartAt: normalizeOptional(profileForm.startAt),
                      ipuEndAt: normalizeOptional(profileForm.endAt),
                      ...(requiredHours !== undefined ? { ipuRequiredHours: requiredHours } : {}),
                      ipuSkills: normalizeOptional(profileForm.skills),
                      ipuAreas: normalizeOptional(profileForm.areas),
                    };
                    void updateProfileMutation.mutateAsync(payload);
                  }}
                  disabled={updateProfileMutation.isPending}
                >
                  {updateProfileMutation.isPending ? 'Guardando…' : 'Guardar perfil'}
                </Button>
                {profileFeedback && (
                  <Typography variant="body2" color={profileFeedback.type === 'error' ? 'error' : 'text.secondary'}>
                    {profileFeedback.message}
                  </Typography>
                )}
              </Stack>
            </Stack>
          </CardContent>
        </Card>
      )}

      {(projectsQuery.isLoading || tasksQuery.isLoading || entriesQuery.isLoading || profileQuery.isLoading) && <LinearProgress />}

      <Card>
        <CardContent>
          <Stack spacing={2}>
            <Stack direction={{ xs: 'column', sm: 'row' }} justifyContent="space-between" alignItems={{ sm: 'center' }} spacing={1}>
              <Typography variant="h6" fontWeight={700}>Jornada y registro de horas</Typography>
              {!showFirstRunAdminHoursEmptyState && (
                <Stack direction="row" spacing={1} alignItems="center">
                  {showReadOnlyAdminHoursView ? (
                    <Chip label="Vista administrativa" variant="outlined" />
                  ) : (
                    <Chip label={openEntry ? 'En jornada' : 'Fuera de jornada'} color={openEntry ? 'success' : 'default'} />
                  )}
                  <Chip label={totalHoursSummaryLabel} variant="outlined" />
                </Stack>
              )}
            </Stack>

            {showFirstRunAdminHoursEmptyState ? (
              <Alert
                severity="info"
                variant="outlined"
                action={(
                  <Button color="inherit" size="small" onClick={() => void handleCopySignup()}>
                    Copiar link
                  </Button>
                )}
              >
                <Stack spacing={0.5}>
                  <span>
                    Todavía no hay pasantes ni registros de horas. Comparte el link de registro; cuando llegue el
                    primer pasante, aquí aparecerán filtros y registros horarios.
                  </span>
                  {signupFeedback && (
                    <Typography component="span" variant="caption" color="text.secondary">
                      {signupFeedback}
                    </Typography>
                  )}
                </Stack>
              </Alert>
            ) : showInternFilter ? (
              <FormControl size="small" sx={{ maxWidth: 320 }}>
                <InputLabel id="intern-filter-label">Filtrar por pasante</InputLabel>
                <Select
                  labelId="intern-filter-label"
                  label="Filtrar por pasante"
                  value={selectedPartyId ?? ''}
                  onChange={(event) => setSelectedPartyId(event.target.value === '' ? null : Number(event.target.value))}
                >
                  <MenuItem value="">Todos</MenuItem>
                  {interns.map((intern) => (
                    <MenuItem key={intern.isPartyId} value={intern.isPartyId}>{intern.isName}</MenuItem>
                  ))}
                </Select>
              </FormControl>
            ) : isAdmin ? (
              <Stack
                spacing={0.5}
                sx={{
                  maxWidth: 360,
                  px: 1.5,
                  py: 1.25,
                  border: '1px solid',
                  borderColor: 'divider',
                  borderRadius: 1,
                }}
              >
                <Typography variant="caption" color="text.secondary">
                  {singleAvailableIntern ? 'Pasante disponible' : 'Filtro por pasante'}
                </Typography>
                <Typography variant="body2" fontWeight={600}>
                  {singleAvailableIntern?.isName ?? 'Aparecerá cuando exista más de un pasante'}
                </Typography>
                <Typography variant="caption" color="text.secondary">
                  {singleAvailableIntern
                    ? 'No hace falta filtrarlo: solo hay un pasante cargado ahora mismo.'
                    : 'Cuando tengas más de un pasante, podrás filtrar esta vista desde aquí.'}
                </Typography>
              </Stack>
            ) : null}

            {isSelfView && (
              <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                <Button
                  variant="contained"
                  onClick={() => void clockInMutation.mutateAsync()}
                  disabled={!!openEntry || clockInMutation.isPending}
                >
                  {clockInMutation.isPending ? 'Marcando…' : 'Clock-in'}
                </Button>
                <Button
                  variant="outlined"
                  onClick={() => void clockOutMutation.mutateAsync()}
                  disabled={!openEntry || clockOutMutation.isPending}
                >
                  {clockOutMutation.isPending ? 'Cerrando…' : 'Clock-out'}
                </Button>
              </Stack>
            )}
            {!showFirstRunAdminHoursEmptyState && showReadOnlyAdminHoursView && (
              <Typography variant="caption" color="text.secondary">
                Vista administrativa: el clock-in/out solo aparece cuando estás viendo tu propia cuenta.
              </Typography>
            )}

            {showHoursEmptyState ? (
              <Alert severity="info" variant="outlined">
                {hoursEmptyStateMessage}
              </Alert>
            ) : !showFirstRunAdminHoursEmptyState && (
              <TableContainer sx={{ overflowX: 'auto' }}>
<Table size="small">
                <TableHead>
                  <TableRow>
                    <TableCell>Pasante</TableCell>
                    <TableCell>Entrada</TableCell>
                    <TableCell>Salida</TableCell>
                    <TableCell>Horas</TableCell>
                  </TableRow>
                </TableHead>
                <TableBody>
                  {entries.map((entry) => {
                    const entryMinutes = resolveEntryMinutes(entry);
                    return (
                      <TableRow key={entry.iteId}>
                        <TableCell>{entry.itePartyName}</TableCell>
                        <TableCell>{formatDateTime(entry.iteClockIn)}</TableCell>
                        <TableCell>{formatDateTime(entry.iteClockOut)}</TableCell>
                        <TableCell>
                          {entryMinutes != null
                            ? `${minutesToHours(entryMinutes)} h`
                            : entry.iteClockOut
                              ? '—'
                              : 'En curso'}
                        </TableCell>
                      </TableRow>
                    );
                  })}
                </TableBody>
              </Table>
</TableContainer>
            )}
          </Stack>
        </CardContent>
      </Card>

      <Card>
        <CardContent>
          <Stack spacing={2}>
            <Stack
              direction={{ xs: 'column', sm: 'row' }}
              justifyContent="space-between"
              alignItems={{ xs: 'stretch', sm: 'center' }}
              spacing={1}
            >
              <Stack direction="row" spacing={1} alignItems="center">
                <Typography variant="h6" fontWeight={700}>Proyectos</Typography>
                {showProjectCountChip && (
                  <Chip label={formatCountLabel(projects.length, 'activo', 'activos')} variant="outlined" />
                )}
              </Stack>
              {isAdmin && !showProjectComposer && (
                <Button
                  variant="contained"
                  size="small"
                  onClick={() => setShowProjectComposer(true)}
                  sx={{ alignSelf: { xs: 'stretch', sm: 'auto' } }}
                >
                  Nuevo proyecto
                </Button>
              )}
            </Stack>

            {isAdmin && showProjectComposer && (
              <Stack spacing={1}>
                <Stack
                  direction={{ xs: 'column', sm: 'row' }}
                  justifyContent="space-between"
                  alignItems={{ xs: 'stretch', sm: 'center' }}
                  spacing={1}
                >
                  <Typography fontWeight={600}>Nuevo proyecto</Typography>
                  <Button
                    size="small"
                    variant="text"
                    color="inherit"
                    onClick={resetProjectComposer}
                    sx={{ alignSelf: { xs: 'stretch', sm: 'auto' } }}
                  >
                    Cancelar proyecto
                  </Button>
                </Stack>
                <Stack direction={{ xs: 'column', md: 'row' }} spacing={1}>
                  <TextField
                    label="Nombre"
                    value={projectForm.ipcTitle}
                    onChange={(event) => setProjectForm((prev) => ({ ...prev, ipcTitle: event.target.value }))}
                    fullWidth
                  />
                  <FormControl sx={{ minWidth: 180 }}>
                    <InputLabel id="project-status-label">Estado</InputLabel>
                    <Select
                      labelId="project-status-label"
                      label="Estado"
                      value={projectForm.ipcStatus ?? 'active'}
                      onChange={(event) => setProjectForm((prev) => ({ ...prev, ipcStatus: event.target.value }))}
                    >
                      {PROJECT_STATUS_OPTIONS.map((opt) => (
                        <MenuItem key={opt.value} value={opt.value}>{opt.label}</MenuItem>
                      ))}
                    </Select>
                  </FormControl>
                  <TextField
                    label="Inicio"
                    type="date"
                    value={projectForm.ipcStartAt ?? ''}
                    onChange={(event) => setProjectForm((prev) => ({ ...prev, ipcStartAt: event.target.value }))}
                    InputLabelProps={{ shrink: true }}
                  />
                  <TextField
                    label="Entrega"
                    type="date"
                    value={projectForm.ipcDueAt ?? ''}
                    onChange={(event) => setProjectForm((prev) => ({ ...prev, ipcDueAt: event.target.value }))}
                    InputLabelProps={{ shrink: true }}
                  />
                </Stack>
                <TextField
                  label="Descripción"
                  value={projectForm.ipcDescription ?? ''}
                  onChange={(event) => setProjectForm((prev) => ({ ...prev, ipcDescription: event.target.value }))}
                  fullWidth
                  multiline
                  minRows={2}
                />
                <Button
                  variant="contained"
                  onClick={() => {
                    const description = normalizeCreateOptional(projectForm.ipcDescription);
                    const startAt = normalizeCreateOptional(projectForm.ipcStartAt);
                    const dueAt = normalizeCreateOptional(projectForm.ipcDueAt);
                    const payload: InternProjectCreate = {
                      ipcTitle: projectForm.ipcTitle,
                      ipcStatus: projectForm.ipcStatus,
                      ...(description !== undefined ? { ipcDescription: description } : {}),
                      ...(startAt !== undefined ? { ipcStartAt: startAt } : {}),
                      ...(dueAt !== undefined ? { ipcDueAt: dueAt } : {}),
                    };
                    void createProjectMutation.mutateAsync(payload);
                  }}
                  disabled={!projectForm.ipcTitle.trim() || createProjectMutation.isPending}
                >
                  {createProjectMutation.isPending ? 'Guardando…' : 'Guardar proyecto'}
                </Button>
              </Stack>
            )}

            {!isAdmin && projects.length === 0 && (
              <Typography color="text.secondary">No hay proyectos todavía.</Typography>
            )}

            {isAdmin && projects.length === 0 && !showProjectComposer && (
              <Alert severity="info" variant="outlined">
                Todavía no hay proyectos. Crea el primero desde Nuevo proyecto cuando ya tengas tareas o
                entregables listos para agrupar.
              </Alert>
            )}

            <Stack spacing={1}>
              {projects.map((project) => (
                <Box
                  key={project.ipId}
                  sx={{
                    border: '1px solid',
                    borderColor: 'divider',
                    borderRadius: 2,
                    p: 1.5,
                    display: 'flex',
                    flexDirection: 'column',
                    gap: 0.5,
                  }}
                >
                  <Stack direction={{ xs: 'column', sm: 'row' }} justifyContent="space-between" spacing={1}>
                    <Box>
                      <Typography fontWeight={700}>{project.ipTitle}</Typography>
                      {project.ipDescription && (
                        <MarkdownText variant="body2" color="text.secondary">{project.ipDescription}</MarkdownText>
                      )}
                      <Typography variant="caption" color="text.secondary">
                        Inicio {formatDate(project.ipStartAt)} · Entrega {formatDate(project.ipDueAt)}
                      </Typography>
                    </Box>
                    <FormControl size="small" sx={{ minWidth: 160 }}>
                      <InputLabel id={`project-${project.ipId}`}>Estado</InputLabel>
                      <Select
                        labelId={`project-${project.ipId}`}
                        label="Estado"
                        value={project.ipStatus}
                        onChange={(event) =>
                          void updateProjectMutation.mutateAsync({
                            projectId: project.ipId,
                            payload: { ipuStatus: event.target.value },
                          })
                        }
                        disabled={!isAdmin}
                      >
                        {PROJECT_STATUS_OPTIONS.map((opt) => (
                          <MenuItem key={opt.value} value={opt.value}>{opt.label}</MenuItem>
                        ))}
                      </Select>
                    </FormControl>
                  </Stack>
                </Box>
              ))}
            </Stack>
          </Stack>
        </CardContent>
      </Card>

      <Card>
        <CardContent>
          <Stack spacing={2}>
            <Stack
              direction={{ xs: 'column', sm: 'row' }}
              justifyContent="space-between"
              alignItems={{ xs: 'stretch', sm: 'center' }}
              spacing={1}
            >
              <Stack direction="row" spacing={1} alignItems="center">
                <Typography variant="h6" fontWeight={700}>Tareas</Typography>
                {showTaskCountChip && (
                  <Chip label={formatCountLabel(tasks.length, 'tarea', 'tareas')} variant="outlined" />
                )}
              </Stack>
              {isAdmin && projects.length > 0 && !showTaskComposer && (
                <Button
                  variant="contained"
                  size="small"
                  onClick={() => setShowTaskComposer(true)}
                  sx={{ alignSelf: { xs: 'stretch', sm: 'auto' } }}
                >
                  Nueva tarea
                </Button>
              )}
            </Stack>

            {isAdmin && showTaskComposer && (
              <Stack spacing={1}>
                <Stack
                  direction={{ xs: 'column', sm: 'row' }}
                  justifyContent="space-between"
                  alignItems={{ xs: 'stretch', sm: 'center' }}
                  spacing={1}
                >
                  <Typography fontWeight={600}>Nueva tarea</Typography>
                  <Button
                    size="small"
                    variant="text"
                    color="inherit"
                    onClick={resetTaskComposer}
                    sx={{ alignSelf: { xs: 'stretch', sm: 'auto' } }}
                  >
                    Cancelar tarea
                  </Button>
                </Stack>
                <Stack direction={{ xs: 'column', md: 'row' }} spacing={1}>
                  <FormControl fullWidth>
                    <InputLabel id="task-project-label">Proyecto</InputLabel>
                    <Select
                      labelId="task-project-label"
                      label="Proyecto"
                      value={taskForm.itcProjectId}
                      onChange={(event) => setTaskForm((prev) => ({ ...prev, itcProjectId: event.target.value }))}
                    >
                      {projects.map((project) => (
                        <MenuItem key={project.ipId} value={project.ipId}>{project.ipTitle}</MenuItem>
                      ))}
                    </Select>
                  </FormControl>
                  <TextField
                    label="Título"
                    value={taskForm.itcTitle}
                    onChange={(event) => setTaskForm((prev) => ({ ...prev, itcTitle: event.target.value }))}
                    fullWidth
                  />
                  <FormControl sx={{ minWidth: 200 }}>
                    <InputLabel id="task-intern-label">Asignado a</InputLabel>
                    <Select
                      labelId="task-intern-label"
                      label="Asignado a"
                      value={taskForm.itcAssignedTo ?? ''}
                      onChange={(event) => setTaskForm((prev) => ({
                        ...prev,
                        itcAssignedTo: event.target.value === '' ? null : Number(event.target.value),
                      }))}
                    >
                      <MenuItem value="">Sin asignar</MenuItem>
                      {interns.map((intern) => (
                        <MenuItem key={intern.isPartyId} value={intern.isPartyId}>{intern.isName}</MenuItem>
                      ))}
                    </Select>
                  </FormControl>
                  <TextField
                    label="Entrega"
                    type="date"
                    value={taskForm.itcDueAt ?? ''}
                    onChange={(event) => setTaskForm((prev) => ({ ...prev, itcDueAt: event.target.value }))}
                    InputLabelProps={{ shrink: true }}
                  />
                </Stack>
                <TextField
                  label="Descripción"
                  value={taskForm.itcDescription ?? ''}
                  onChange={(event) => setTaskForm((prev) => ({ ...prev, itcDescription: event.target.value }))}
                  fullWidth
                  multiline
                  minRows={2}
                />
                <Button
                  variant="contained"
                  onClick={() => {
                    const description = normalizeCreateOptional(taskForm.itcDescription);
                    const dueAt = normalizeCreateOptional(taskForm.itcDueAt);
                    const payload: InternTaskCreate = {
                      itcProjectId: taskForm.itcProjectId,
                      itcTitle: taskForm.itcTitle,
                      ...(description !== undefined ? { itcDescription: description } : {}),
                      ...(taskForm.itcAssignedTo != null ? { itcAssignedTo: taskForm.itcAssignedTo } : {}),
                      ...(dueAt !== undefined ? { itcDueAt: dueAt } : {}),
                    };
                    void createTaskMutation.mutateAsync(payload);
                  }}
                  disabled={!taskForm.itcProjectId || !taskForm.itcTitle.trim() || createTaskMutation.isPending}
                >
                  {createTaskMutation.isPending ? 'Creando…' : 'Crear tarea'}
                </Button>
              </Stack>
            )}

            {!isAdmin && tasks.length === 0 && (
              <Typography color="text.secondary">No hay tareas todavía.</Typography>
            )}

            {isAdmin && projects.length === 0 && tasks.length === 0 && !showTaskComposer && (
              <Alert severity="info" variant="outlined">
                Todavía no hay tareas porque primero necesitas un proyecto. Crea el primero en Proyectos y luego
                aparecera Nueva tarea aqui.
              </Alert>
            )}

            {isAdmin && projects.length > 0 && tasks.length === 0 && !showTaskComposer && (
              <Alert severity="info" variant="outlined">
                Todavía no hay tareas. Crea la primera desde Nueva tarea cuando ya tengas algo listo para asignar
                dentro de un proyecto.
              </Alert>
            )}

            <Stack spacing={1.5}>
              {tasks.map((task) => (
                <Box
                  key={task.itId}
                  sx={{
                    border: '1px solid',
                    borderColor: 'divider',
                    borderRadius: 2,
                    p: 1.5,
                  }}
                >
                  <Stack spacing={1}>
                    <Stack direction={{ xs: 'column', md: 'row' }} spacing={1} justifyContent="space-between">
                      <Box>
                        <Typography
                          component={RouterLink}
                          to={`/practicas/tareas/${encodeURIComponent(task.itId)}`}
                          fontWeight={700}
                          color="primary"
                          sx={{
                            display: 'inline-flex',
                            alignItems: 'center',
                            minHeight: 44,
                            textDecoration: 'none',
                            '&:hover': { textDecoration: 'underline' },
                          }}
                        >
                          {task.itTitle}
                        </Typography>
                        <Typography variant="body2" color="text.secondary">
                          {task.itProjectName}
                          {task.itDescription ? ` · ${task.itDescription}` : ''}
                        </Typography>
                        <Typography variant="caption" color="text.secondary">
                          Entrega {formatDate(task.itDueAt)}
                        </Typography>
                      </Box>
                      <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ sm: 'center' }}>
                        <FormControl size="small" sx={{ minWidth: 160 }}>
                          <InputLabel id={`task-status-${task.itId}`}>Estado</InputLabel>
                          <Select
                            labelId={`task-status-${task.itId}`}
                            label="Estado"
                            value={task.itStatus}
                            onChange={(event) =>
                              void updateTaskMutation.mutateAsync({
                                taskId: task.itId,
                                payload: { ituStatus: event.target.value },
                              })
                            }
                          >
                            {TASK_STATUS_OPTIONS.map((opt) => (
                              <MenuItem key={opt.value} value={opt.value}>{opt.label}</MenuItem>
                            ))}
                          </Select>
                        </FormControl>
                        <TextField
                          label="Avance %"
                          type="number"
                          size="small"
                          value={progressDraft[task.itId] ?? task.itProgress}
                          onChange={(event) =>
                            setProgressDraft((prev) => ({
                              ...prev,
                              [task.itId]: Number(event.target.value),
                            }))
                          }
                          onBlur={(event) => {
                            const value = Number(event.target.value);
                            if (Number.isNaN(value)) return;
                            const clamped = Math.min(100, Math.max(0, value));
                            setProgressDraft((prev) => ({ ...prev, [task.itId]: clamped }));
                            void updateTaskMutation.mutateAsync({
                              taskId: task.itId,
                              payload: { ituProgress: clamped },
                            });
                          }}
                          inputProps={{ min: 0, max: 100 }}
                        />
                        {isAdmin && (
                          <FormControl size="small" sx={{ minWidth: 160 }}>
                            <InputLabel id={`task-assignee-${task.itId}`}>Asignado</InputLabel>
                            <Select
                              labelId={`task-assignee-${task.itId}`}
                              label="Asignado"
                              value={task.itAssignedTo ?? ''}
                              onChange={(event) =>
                                void updateTaskMutation.mutateAsync({
                                  taskId: task.itId,
                                  payload: { ituAssignedTo: event.target.value === '' ? null : Number(event.target.value) },
                                })
                              }
                            >
                              <MenuItem value="">Sin asignar</MenuItem>
                              {interns.map((intern) => (
                                <MenuItem key={intern.isPartyId} value={intern.isPartyId}>{intern.isName}</MenuItem>
                              ))}
                            </Select>
                          </FormControl>
                        )}
                        {!isAdmin && (
                          <Chip label={task.itAssignedName ?? 'Sin asignar'} variant="outlined" />
                        )}
                      </Stack>
                    </Stack>
                  </Stack>
                </Box>
              ))}
            </Stack>
          </Stack>
        </CardContent>
      </Card>

      <Card>
        <CardContent>
          <Stack spacing={2}>
            <Stack direction="row" justifyContent="space-between" alignItems="center">
              <Typography variant="h6" fontWeight={700}>To-dos personales</Typography>
              {showTodoCountChip && (
                <Chip label={formatCountLabel(pendingTodoCount, 'pendiente', 'pendientes')} variant="outlined" />
              )}
            </Stack>

            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
              <TextField
                fullWidth
                label="Nuevo to-do"
                value={todoForm.itdcText}
                onChange={(event) => setTodoForm({ itdcText: event.target.value })}
              />
              {hasTodoDraft && (
                <Button
                  variant="contained"
                  onClick={() => void createTodoMutation.mutateAsync(todoForm)}
                  disabled={!hasTodoDraft || createTodoMutation.isPending}
                >
                  Agregar
                </Button>
              )}
            </Stack>

            {todos.length === 0 && (
              <Typography color="text.secondary">
                Escribe el primer to-do arriba. Agregar aparece cuando haya texto.
              </Typography>
            )}

            <Stack spacing={1}>
              {todos.map((todo) => (
                <Stack
                  key={todo.itdId}
                  direction={{ xs: 'column', sm: 'row' }}
                  spacing={1}
                  alignItems={{ sm: 'center' }}
                  sx={{ border: '1px solid', borderColor: 'divider', borderRadius: 2, p: 1 }}
                >
                  <Button
                    size="small"
                    variant={todo.itdDone ? 'contained' : 'outlined'}
                    onClick={() => void updateTodoMutation.mutateAsync({ todoId: todo.itdId, payload: { itduDone: !todo.itdDone } })}
                  >
                    {todo.itdDone ? 'Hecho' : 'Marcar'}
                  </Button>
                  <MarkdownText sx={{ flex: 1, textDecoration: todo.itdDone ? 'line-through' : 'none' }}>
                    {todo.itdText}
                  </MarkdownText>
                  <Button
                    size="small"
                    color="error"
                    onClick={() => setPendingTodoDelete({ todoId: todo.itdId, text: todo.itdText })}
                  >
                    Eliminar
                  </Button>
                </Stack>
              ))}
            </Stack>
          </Stack>
        </CardContent>
      </Card>

      <Card>
        <CardContent>
          <Stack spacing={2}>
            <Stack
              direction={{ xs: 'column', sm: 'row' }}
              justifyContent="space-between"
              alignItems={{ xs: 'stretch', sm: 'center' }}
              spacing={1}
            >
              <Stack direction="row" spacing={1} alignItems="center">
                <Typography variant="h6" fontWeight={700}>Permisos</Typography>
                {showPermissionCountChip && (
                  <Chip label={formatCountLabel(permissions.length, 'solicitud', 'solicitudes')} variant="outlined" />
                )}
              </Stack>
              {!showPermissionComposer && (
                <Button
                  variant="contained"
                  size="small"
                  onClick={() => setShowPermissionComposer(true)}
                  sx={{ alignSelf: { xs: 'stretch', sm: 'auto' } }}
                >
                  Nueva solicitud
                </Button>
              )}
            </Stack>

            {showPermissionComposer && (
              <Stack spacing={1}>
                <Stack
                  direction={{ xs: 'column', sm: 'row' }}
                  justifyContent="space-between"
                  alignItems={{ xs: 'stretch', sm: 'center' }}
                  spacing={1}
                >
                  <Typography fontWeight={600}>Nueva solicitud</Typography>
                  <Button
                    size="small"
                    variant="text"
                    color="inherit"
                    onClick={resetPermissionComposer}
                    sx={{ alignSelf: { xs: 'stretch', sm: 'auto' } }}
                  >
                    Cancelar solicitud
                  </Button>
                </Stack>
                <Stack direction={{ xs: 'column', md: 'row' }} spacing={1}>
                  <TextField
                    label="Tipo de permiso"
                    value={permissionForm.ipcCategory}
                    onChange={(event) => setPermissionForm((prev) => ({ ...prev, ipcCategory: event.target.value }))}
                    fullWidth
                  />
                  <TextField
                    label="Inicio"
                    type="date"
                    value={permissionForm.ipcStartAt}
                    onChange={(event) => setPermissionForm((prev) => ({ ...prev, ipcStartAt: event.target.value }))}
                    InputLabelProps={{ shrink: true }}
                  />
                  <TextField
                    label="Fin"
                    type="date"
                    value={permissionForm.ipcEndAt ?? ''}
                    onChange={(event) => setPermissionForm((prev) => ({ ...prev, ipcEndAt: event.target.value }))}
                    InputLabelProps={{ shrink: true }}
                  />
                </Stack>
                <TextField
                  label="Motivo"
                  value={permissionForm.ipcReason ?? ''}
                  onChange={(event) => setPermissionForm((prev) => ({ ...prev, ipcReason: event.target.value }))}
                  fullWidth
                  multiline
                  minRows={2}
                />
                <Button
                  variant="contained"
                  onClick={() => {
                    const payload = {
                      ...permissionForm,
                      ipcReason: normalizeOptional(permissionForm.ipcReason),
                      ipcEndAt: normalizeOptional(permissionForm.ipcEndAt),
                    };
                    void createPermissionMutation.mutateAsync(payload);
                  }}
                  disabled={!permissionForm.ipcCategory.trim() || !permissionForm.ipcStartAt || createPermissionMutation.isPending}
                >
                  Enviar solicitud
                </Button>
              </Stack>
            )}

            {permissions.length === 0 && !showPermissionComposer && (
              <Alert severity="info" variant="outlined">
                Todavía no hay solicitudes. Usa Nueva solicitud cuando necesites registrar una ausencia o permiso.
              </Alert>
            )}

            <Stack spacing={1}>
              {permissions.map((perm) => (
                <Box
                  key={perm.iprId}
                  sx={{
                    border: '1px solid',
                    borderColor: 'divider',
                    borderRadius: 2,
                    p: 1.5,
                  }}
                >
                  <Stack spacing={0.5}>
                    <Stack direction={{ xs: 'column', sm: 'row' }} justifyContent="space-between" spacing={1}>
                      <Box>
                        <Typography fontWeight={700}>{perm.iprCategory}</Typography>
                        <Typography variant="body2" color="text.secondary">
                          {perm.iprPartyName} · {formatDate(perm.iprStartAt)} → {formatDate(perm.iprEndAt)}
                        </Typography>
                        {perm.iprReason && (
                          <MarkdownText variant="body2" color="text.secondary">{perm.iprReason}</MarkdownText>
                        )}
                      </Box>
                      <Chip
                        label={PERMISSION_STATUS_LABELS[perm.iprStatus] ?? perm.iprStatus}
                        color={perm.iprStatus === 'approved' ? 'success' : perm.iprStatus === 'rejected' ? 'error' : 'default'}
                        variant="outlined"
                      />
                    </Stack>
                    {isAdmin && perm.iprStatus === 'pending' && (
                      <Stack direction="row" spacing={1}>
                        <Button
                          size="small"
                          variant="contained"
                          onClick={() => void updatePermissionMutation.mutateAsync({ permissionId: perm.iprId, payload: { ipuStatus: 'approved' } })}
                        >
                          Aprobar
                        </Button>
                        <Button
                          size="small"
                          variant="outlined"
                          color="error"
                          onClick={() => void updatePermissionMutation.mutateAsync({ permissionId: perm.iprId, payload: { ipuStatus: 'rejected' } })}
                        >
                          Rechazar
                        </Button>
                      </Stack>
                    )}
                  </Stack>
                </Box>
              ))}
            </Stack>
          </Stack>
        </CardContent>
      </Card>
      <ConfirmDialog
        open={Boolean(pendingTodoDelete)}
        severity="danger"
        title="¿Eliminar este pendiente?"
        description={`Se eliminará «${(pendingTodoDelete?.text ?? '').slice(0, 120)}». No se puede deshacer.`}
        confirmLabel="Eliminar"
        cancelLabel="Volver"
        onClose={() => setPendingTodoDelete(null)}
        onConfirm={() => {
          if (pendingTodoDelete) void deleteTodoMutation.mutateAsync(pendingTodoDelete.todoId);
          setPendingTodoDelete(null);
        }}
      />
    </Stack>
  );
}
