import { useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Button, Chip, Paper, Stack, TextField, Typography } from '@mui/material';
import { Rooms } from '../api/rooms';
import { Trials, type TrialQueueItem } from '../api/trials';
import { formatDateForUser } from '../utils/formatters';

export const trialRequestQueueKey = ['trial-requests', 'open'] as const;

const formatSlot = (iso: string) => formatDateForUser(iso, {
  weekday: 'short',
  month: 'short',
  day: 'numeric',
  hour: '2-digit',
  minute: '2-digit',
});

// Requests that still need staff: nobody assigned yet, or assigned but not scheduled.
const loadOpenRequests = async (): Promise<TrialQueueItem[]> => {
  const [requested, assigned] = await Promise.all([
    Trials.listRequests({ status: 'requested' }),
    Trials.listRequests({ status: 'assigned' }),
  ]);
  return [...requested, ...assigned];
};

/**
 * The saved trial class requests that staff still have to act on. A staff
 * alert about a new request opens the page that shows this list.
 */
export default function TrialRequestQueue() {
  const qc = useQueryClient();
  const [teacherByRequest, setTeacherByRequest] = useState<Record<number, string>>({});
  const [slotByRequest, setSlotByRequest] = useState<Record<number, string>>({});
  const [roomByRequest, setRoomByRequest] = useState<Record<number, string>>({});
  const requestsQuery = useQuery({ queryKey: trialRequestQueueKey, queryFn: loadOpenRequests });
  const teachersQuery = useQuery({ queryKey: ['trial-teachers'], queryFn: Trials.listTeachers });
  const roomsQuery = useQuery({ queryKey: ['rooms'], queryFn: Rooms.list });
  // Scheduling records the class for the request, so it leaves this list.
  const scheduleMutation = useMutation({
    mutationFn: (payload: { requestId: number; teacherId: number; roomId: number; startAt: string; endAt: string }) =>
      Trials.scheduleRequest(payload),
    onSuccess: () => qc.invalidateQueries({ queryKey: trialRequestQueueKey }),
  });
  const assignMutation = useMutation({
    mutationFn: ({ requestId, teacherId }: { requestId: number; teacherId: number }) =>
      Trials.assignRequest(requestId, { teacherId }),
    onSuccess: () => qc.invalidateQueries({ queryKey: trialRequestQueueKey }),
  });

  if (requestsQuery.isError) {
    return (
      <Alert
        severity="error"
        action={<Button color="inherit" size="small" onClick={() => void requestsQuery.refetch()}>Reintentar</Button>}
      >
        No pudimos cargar las solicitudes de clase de prueba.
      </Alert>
    );
  }
  const requests = requestsQuery.data ?? [];
  if (requests.length === 0) return null;

  return (
    <Paper sx={{ p: 2.5 }} variant="outlined" data-testid="trial-request-queue">
      <Stack spacing={1.5}>
        <Typography variant="h6" fontWeight={700}>
          Solicitudes por atender ({requests.length})
        </Typography>
        <Typography variant="body2" color="text.secondary">
          Pedidos de clase de prueba recibidos desde el sitio. Elige profesor, horario y sala para agendar la clase; al agendarla, el pedido sale de esta lista.
        </Typography>
        {assignMutation.isError && (
          <Alert severity="error">
            {assignMutation.error instanceof Error ? assignMutation.error.message : 'No pudimos asignar el profesor.'}
          </Alert>
        )}
        {scheduleMutation.isError && (
          <Alert severity="error">
            {scheduleMutation.error instanceof Error ? scheduleMutation.error.message : 'No pudimos agendar la clase.'}
          </Alert>
        )}
        {scheduleMutation.isSuccess && <Alert severity="success">Clase de prueba agendada.</Alert>}
        {requests.map((request) => {
          const teachers = (teachersQuery.data ?? []).filter((teacher) =>
            teacher.subjects.some((subject) => subject.subjectId === request.subjectId));
          const selected = teacherByRequest[request.requestId] ?? '';
          const assigned = request.status === 'Assigned';
          const slot = request.preferred[Number(slotByRequest[request.requestId] ?? '0')];
          const room = roomByRequest[request.requestId] ?? '';
          const busy = assignMutation.isPending || scheduleMutation.isPending;
          return (
            <Paper
              key={request.requestId}
              variant="outlined"
              sx={{ p: 1.5, borderRadius: 2 }}
              data-testid={`trial-request-row-${request.requestId}`}
            >
              <Stack spacing={1}>
                <Stack direction="row" spacing={1} alignItems="center" flexWrap="wrap" useFlexGap>
                  <Chip size="small" color={assigned ? 'info' : 'warning'} label={assigned ? 'Profesor asignado' : 'Sin asignar'} />
                  <Typography fontWeight={700}>
                    {request.studentName ?? (request.studentId ? `Persona #${request.studentId}` : 'Persona sin nombre')}
                  </Typography>
                  <Typography color="text.secondary">· {request.subjectName ?? `Materia #${request.subjectId}`}</Typography>
                </Stack>
                <Typography variant="body2">
                  {request.preferred.length > 0
                    ? `Horarios preferidos: ${request.preferred.map((slot) => formatSlot(slot.startAt)).join(' · ')}`
                    : 'Sin horario preferido.'}
                </Typography>
                {request.notes && (
                  <Typography variant="body2" color="text.secondary">Notas: {request.notes}</Typography>
                )}
                <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ sm: 'center' }}>
                  <TextField
                    select
                    size="small"
                    label="Profesor"
                    value={selected}
                    onChange={(event) => setTeacherByRequest((current) => ({ ...current, [request.requestId]: event.target.value }))}
                    SelectProps={{ native: true }}
                    InputLabelProps={{ shrink: true }}
                    inputProps={{ 'aria-label': `Profesor para la solicitud ${request.requestId}` }}
                    sx={{ minWidth: 220 }}
                  >
                    <option value="">Elige un profesor</option>
                    {teachers.map((teacher) => (
                      <option key={teacher.teacherId} value={String(teacher.teacherId)}>{teacher.teacherName}</option>
                    ))}
                  </TextField>
                  <Button
                    size="small"
                    variant="outlined"
                    disabled={!selected || busy}
                    onClick={() => assignMutation.mutate({ requestId: request.requestId, teacherId: Number(selected) })}
                  >
                    {assigned ? 'Cambiar profesor' : 'Asignar profesor'}
                  </Button>
                  {teachersQuery.isSuccess && teachers.length === 0 && (
                    <Typography variant="caption" color="text.secondary">
                      Ningún profesor tiene esta materia; agrégala en Profesores.
                    </Typography>
                  )}
                </Stack>
                <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ sm: 'center' }}>
                  <TextField
                    select
                    size="small"
                    label="Horario"
                    value={slotByRequest[request.requestId] ?? '0'}
                    onChange={(event) => setSlotByRequest((current) => ({ ...current, [request.requestId]: event.target.value }))}
                    SelectProps={{ native: true }}
                    InputLabelProps={{ shrink: true }}
                    inputProps={{ 'aria-label': `Horario para la solicitud ${request.requestId}` }}
                    sx={{ minWidth: 220 }}
                  >
                    {request.preferred.map((option, index) => (
                      <option key={option.startAt} value={String(index)}>{formatSlot(option.startAt)}</option>
                    ))}
                  </TextField>
                  <TextField
                    select
                    size="small"
                    label="Sala"
                    value={room}
                    onChange={(event) => setRoomByRequest((current) => ({ ...current, [request.requestId]: event.target.value }))}
                    SelectProps={{ native: true }}
                    InputLabelProps={{ shrink: true }}
                    inputProps={{ 'aria-label': `Sala para la solicitud ${request.requestId}` }}
                    sx={{ minWidth: 180 }}
                  >
                    <option value="">Elige una sala</option>
                    {(roomsQuery.data ?? []).filter((candidate) => candidate.rBookable).map((candidate) => (
                      <option key={candidate.roomId} value={candidate.roomId}>{candidate.rName}</option>
                    ))}
                  </TextField>
                  <Button
                    variant="contained"
                    size="small"
                    disabled={!selected || !room || !slot || busy}
                    onClick={() => {
                      if (!slot) return;
                      scheduleMutation.mutate({
                        requestId: request.requestId,
                        teacherId: Number(selected),
                        roomId: Number(room),
                        startAt: slot.startAt,
                        endAt: slot.endAt,
                      });
                    }}
                  >
                    Agendar clase
                  </Button>
                </Stack>
              </Stack>
            </Paper>
          );
        })}
      </Stack>
    </Paper>
  );
}
