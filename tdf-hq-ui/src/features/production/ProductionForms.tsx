import { useState, type FormEvent, type ReactNode } from 'react';
import { Alert, Button, Stack, TextField } from '@mui/material';
import { useQuery } from '@tanstack/react-query';
import { Label } from '../../api/label';
import { useSession } from '../../session/SessionContext';
import type { Action, Project, Task } from '../../api/productions';
import { musicFormats, projectFormats, projectTemplates } from './projectKinds';

export function Field({ name, title, value, type = 'text', required = true }: { name: string; title: string; value?: string | number; type?: string; required?: boolean }) {
  return <TextField size="small" name={name} label={title} defaultValue={value} type={type} required={required} InputLabelProps={{ shrink: true }} />;
}
export function SelectField({ name, title, value, multiple, children }: { name: string; title: string; value?: string | number | string[]; multiple?: boolean; children: ReactNode }) {
  return <label>{title}<select aria-label={title} name={name} defaultValue={value} multiple={multiple} style={{ display: 'block', padding: 8, maxWidth: '100%' }}>{children}</select></label>;
}
export function Form({ action, submit, children, revision }: {
  action: (data: FormData, baseRevision?: number) => void;
  submit: string;
  children: ReactNode;
  revision?: number;
}) {
  const [baseRevision, setBaseRevision] = useState(revision);
  const stale = revision !== baseRevision;
  function onSubmit(event: FormEvent<HTMLFormElement>) {
    event.preventDefault();
    if (!stale) action(new FormData(event.currentTarget), baseRevision);
  }
  return <Stack key={baseRevision} component="form" onSubmit={onSubmit} spacing={1.5} sx={{ my: 2, maxWidth: 640 }}>
    {children}
    {stale && <Alert severity="warning">El proyecto cambió desde que abriste este formulario. Revisa los valores actuales antes de guardar.
      <Button type="button" onClick={() => setBaseRevision(revision)}>Cargar valores actuales</Button>
    </Alert>}
    <Button type="submit" variant="outlined" disabled={stale}>{submit}</Button></Stack>;
}
const textValue = (data: FormData, name: string) => {
  const value = data.get(name);
  return typeof value === 'string' ? value.trim() : '';
};
const optionalId = (data: FormData, name: string) => {
  const value = textValue(data, name);
  return value === '' ? null : Number(value);
};
export function CreateProject({ save }: { save: (body: Action) => void }) {
  const { session } = useSession();
  const canLink = session?.roles.some(role => ['artist', 'artista', 'admin'].includes(role.toLowerCase())) ?? false;
  const [showTracks, setShowTracks] = useState(false);
  const [linkedTracks, setLinkedTracks] = useState<string[]>([]);
  const tracks = useQuery({ queryKey: ['production-source-tracks',session?.partyId], queryFn: () => Label.listTracks(session?.partyId),
    enabled: canLink && showTracks && !!session?.partyId });
  const [format, setFormat] = useState('Sencillo');
  const [template, setTemplate] = useState('Producción musical');
  const [stages, setStages] = useState(projectTemplates['Producción musical']!);
  const pick = (name: string) => { setTemplate(name); setStages(projectTemplates[name]!); };
  const music = musicFormats.includes(format);
  return <Form submit="Crear proyecto privado" action={data => save({ title: data.get('title'), format: data.get('format'), delivery: data.get('delivery'),
    songs: [...linkedTracks.map(track => ({ track })), ...textValue(data, 'songs').split('\n').map(title => title.trim()).filter(Boolean).map(title => ({ title }))], template: stages })}>
    <Field name="title" title="Nombre del proyecto" />
    <label>Tipo de proyecto<select aria-label="Tipo de proyecto" name="format" value={format} style={{ display: 'block', padding: 8, maxWidth: '100%' }}
      onChange={e => { setFormat(e.target.value); pick(e.target.value === 'Concurso' ? 'Batalla de Bandas'
        : musicFormats.includes(e.target.value) ? 'Producción musical' : 'Evento'); }}>
      {projectFormats.map(option => <option key={option}>{option}</option>)}</select></label>
    <label>Plantilla de etapas<select aria-label="Plantilla de etapas" style={{ display: 'block', padding: 8, maxWidth: '100%' }}
      value={template} onChange={e => pick(e.target.value)}>
      {Object.keys(projectTemplates).map(name => <option key={name}>{name}</option>)}</select></label>
    <Field name="delivery" title={music ? 'Entrega final' : 'Fecha final del proyecto'} type="date" />
    <TextField required={music && !linkedTracks.length} multiline minRows={3} label={music ? 'Canciones, una por línea' : 'Canciones, una por línea (opcional)'} name="songs" />
    {canLink && <details onToggle={event => setShowTracks(event.currentTarget.open)}><summary>Vincular pistas propias del label</summary>
      {tracks.isLoading && <p>Cargando pistas…</p>}
      {tracks.isError && <p>No se pudieron cargar tus pistas.</p>}
      {tracks.data?.filter(track => track.ltOwnerId === session?.partyId).map(track => <label key={track.ltId} style={{ display: 'block' }}>
        <input type="checkbox" checked={linkedTracks.includes(track.ltId)} onChange={e => setLinkedTracks(e.target.checked
          ? [...linkedTracks, track.ltId] : linkedTracks.filter(id => id !== track.ltId))} />{track.ltTitle}</label>)}
    </details>}
    <details><summary>Editar plantilla y duración de cada etapa</summary>
      {stages.map((stage, index) => <Stack key={index} direction="row" spacing={1} sx={{ mt: 1 }}>
        <TextField label="Etapa" required value={stage.name} onChange={e => setStages(stages.map((s, i) => i === index ? { ...s, name: e.target.value } : s))} />
        <TextField label="Días" type="number" value={stage.days} inputProps={{ min: 0, max: 365 }} onChange={e => setStages(stages.map((s, i) => i === index ? { ...s, days: Number(e.target.value) } : s))} />
        <Button type="button" disabled={stages.length === 1} onClick={() => setStages(stages.filter((_, i) => i !== index))}>Quitar</Button>
      </Stack>)}
      <Button type="button" onClick={() => setStages([...stages, { name: '', days: 1 }])}>Añadir etapa</Button></details>
  </Form>;
}

export function TaskForm({ project: p, task: t, save }: { project: Project; task?: Task; save: (body: Action) => void }) {
  const team = p.people.filter(person => person.role !== 'client');
  const options = team.map(person => <option key={person.id} value={person.id}>{person.name}</option>);
  return <Form revision={t ? p.revision : undefined} submit={t ? 'Guardar tarea' : 'Añadir tarea'} action={(d, revision) => save({
    ...(t && { revision }),
    ...Object.fromEntries(d.entries()), op: t ? 'edit' : 'task', task: t?.id,
    approver: optionalId(d, 'approver'), booking: optionalId(d, 'booking'),
    songs: d.getAll('songs'), collaborators: d.getAll('collaborators'),
  })}>
    <Field name="title" title="Tarea" value={t?.title} /><Field name="stage" title="Etapa o hito" value={t?.stage} />
    <Field type="date" name="due" title="Fecha comprometida" value={t?.due ?? p.delivery} />
    <Field type="number" name="duration" title="Duración estimada (días)" value={t?.duration ?? 1} />
    <SelectField name="songs" title="Canciones (vacío para todo el proyecto)" multiple value={t?.songs ?? []}>
      {p.songs.map(s => <option key={s.id} value={s.id}>{s.title}</option>)}</SelectField>
    <SelectField name="owner" title="Responsable" value={t?.owner}>{options}</SelectField>
    <SelectField name="collaborators" title="Colaboradores" multiple value={t?.collaborators.map(String) ?? []}>{options}</SelectField>
    <SelectField name="approver" title="Aprobador" value={t?.approver ?? ''}><option value="">Sin aprobación</option>
      {p.people.map(person => <option key={person.id} value={person.id}>{person.name}</option>)}</SelectField>
    <a href="/estudio/calendario">Consultar disponibilidad y reservas del estudio</a>
    <Field name="booking" title="Número de reserva" type="number" required={false} value={t?.booking?.id} />
  </Form>;
}
