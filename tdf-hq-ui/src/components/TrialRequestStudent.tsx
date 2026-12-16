import { useRef, useState } from 'react';
import { useMutation, useQuery } from '@tanstack/react-query';
import { Alert, Button, Dialog, DialogActions, DialogContent, DialogTitle, Divider, LinearProgress, Link, Stack, TextField, Typography } from '@mui/material';
import { Trials, type TrialQueueItem } from '../api/trials';
import { useSession } from '../session/SessionContext';
import { formatDateForUser } from '../utils/formatters';

const dateTime = (value: string) => formatDateForUser(value, {
  day: 'numeric', month: 'short', year: 'numeric', hour: '2-digit', minute: '2-digit',
});

function TrialContactDialog({ request, name, close }: { request: TrialQueueItem; name: string; close: () => void }) {
  const { session } = useSession();
  const [note, setNote] = useState('');
  const draftKey = useRef<string | null>(null);
  const detail = useQuery({
    queryKey: ['trial-contact', session?.partyId, request.requestId],
    queryFn: () => Trials.requestDetail(request.requestId),
    gcTime: 0,
    retry: false,
  });
  const save = useMutation({
    mutationFn: () => {
      draftKey.current ??= crypto.randomUUID();
      return Trials.saveFollowUp(request.requestId, draftKey.current, note.trim());
    },
    onSuccess: async () => {
      draftKey.current = null;
      setNote('');
      await detail.refetch();
    },
  });
  return (
    <Dialog open onClose={save.isPending ? undefined : close} aria-labelledby="trial-contact-name" fullWidth maxWidth="sm">
      <DialogTitle id="trial-contact-name">{name}</DialogTitle>
      <DialogContent dividers>
        {detail.isPending && <LinearProgress aria-label="Cargando ficha" />}
        {detail.isError && <Alert severity="error" action={<Button color="inherit" onClick={() => void detail.refetch()}>Reintentar</Button>}>
          No pudimos abrir la ficha. Verifica que la solicitud siga asignada.
        </Alert>}
        {detail.isSuccess && <Stack spacing={2}>
          <Typography fontWeight={700}>{request.subjectName ?? `Materia #${request.subjectId}`}</Typography>
          <Stack spacing={0.5}>
            {detail.data.contactEmail && <Link href={`mailto:${detail.data.contactEmail}`}>{detail.data.contactEmail}</Link>}
            {detail.data.contactPhone && <Link href={`tel:${detail.data.contactPhone}`}>{detail.data.contactPhone}</Link>}
            {!detail.data.contactEmail && !detail.data.contactPhone && <Typography>Sin datos de contacto.</Typography>}
          </Stack>
          <Stack>
            <Typography fontWeight={600}>Horarios preferidos</Typography>
            {request.preferred.map((slot) => <Typography key={slot.startAt}>{dateTime(slot.startAt)} – {dateTime(slot.endAt)}</Typography>)}
            {request.preferred.length === 0 && <Typography>Sin horario preferido.</Typography>}
          </Stack>
          {request.notes && <Typography>Mensaje del alumno: {request.notes}</Typography>}
          <Divider />
          <Typography fontWeight={700}>Seguimiento</Typography>
          {detail.data.followUp.map((entry, index) => (
            <Stack key={index} spacing={0.5}>
              <Typography variant="caption" color="text.secondary">{entry.authorName} · {dateTime(entry.recordedAt)}</Typography>
              <Typography sx={{ whiteSpace: 'pre-wrap', overflowWrap: 'anywhere' }}>{entry.message}</Typography>
            </Stack>
          ))}
          {detail.data.followUp.length === 0 && <Typography color="text.secondary">Sin notas de seguimiento.</Typography>}
          <TextField multiline minRows={2} label="Nueva nota de seguimiento" value={note} inputProps={{ maxLength: 2000 }}
            disabled={save.isPending} onChange={(event) => {
              setNote(event.target.value);
              draftKey.current = null;
              save.reset();
            }} />
          {save.isError && <Alert severity="error">No se pudo confirmar la nota. Puedes reintentar.</Alert>}
          {save.isSuccess && <Alert severity="success">Nota guardada.</Alert>}
        </Stack>}
      </DialogContent>
      <DialogActions>
        <Button onClick={close} disabled={save.isPending}>Cerrar</Button>
        <Button variant="contained" disabled={!detail.isSuccess || !note.trim() || save.isPending} onClick={() => save.mutate()}>
          Guardar nota
        </Button>
      </DialogActions>
    </Dialog>
  );
}

export default function TrialRequestStudent({ request }: { request: TrialQueueItem }) {
  const [open, setOpen] = useState(false);
  const name = request.studentName ?? (request.studentId ? `Persona #${request.studentId}` : 'Persona sin nombre');
  // An API that predates the contact record omits this field; there is nothing to open yet.
  if (request.assignedTeacherId === undefined) return <Typography fontWeight={700}>{name}</Typography>;
  return <>
    <Link component="button" type="button" onClick={() => setOpen(true)} fontWeight={700} textAlign="left">
      {name}
    </Link>
    {open && <TrialContactDialog request={request} name={name} close={() => setOpen(false)} />}
  </>;
}
