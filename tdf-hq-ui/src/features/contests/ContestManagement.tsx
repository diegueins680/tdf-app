import { useState } from 'react';
import type { FormEvent } from 'react';
import { type Contest, type Desk, recordingUrl } from './contest';

type Apply = (action: string, data: Record<string, unknown>) => Promise<void>;
const field = (form: FormData, name: string) => String(form.get(name) ?? '').trim();

export function ContestManagement({ contest, desk, act, busy }: { contest?: Contest; desk?: Desk; act: Apply; busy: boolean }) {
  const [action, setAction] = useState('approve');
  function configure(event: FormEvent<HTMLFormElement>) {
    event.preventDefault();
    const form = new FormData(event.currentTarget);
    const body = Object.fromEntries(form.entries());
    void act('configure', { ...body, genres: field(form,'genres').split(',').map(x => x.trim()),
      opens: field(form,'opens')+'-05:00', closes: field(form,'closes')+'-05:00',
      registrationStarts: field(form,'registrationStarts')+'-05:00', registrationEnds: field(form,'registrationEnds')+'-05:00' });
  }
  return <details className="contest-panel"><summary>Producción del concurso</summary>
    {(!contest || contest.phase==='draft') && <form onSubmit={configure}>
      <h3>Configurar edición y programar la convocatoria</h3>
      <label>Nombre<input name="title" defaultValue={contest?.title} required /></label>
      <label>Recinto<input name="venue" defaultValue={contest?.venue} required /></label>
      <label>Día del festival<input type="date" name="showDate" defaultValue={contest?.showDate} required /></label>
      <label>Géneros del catálogo, separados por coma<input name="genres" defaultValue={contest?.genres.join(',')} required /></label>
      {([['registrationStarts','Abrir candidaturas'],['registrationEnds','Cerrar candidaturas'],['opens','Abrir apoyo'],['closes','Cerrar apoyo']] as const).map(([name,title]) =>
        <label key={name}>{title} (hora Ecuador)<input name={name} type="datetime-local" required /></label>)}
      <label>ID del evento exclusivo para inscripciones<input type="number" min="1" name="eventId" required /></label>
      <label>ID de la tarifa de inscripción (contest-registration)<input type="number" min="1" name="tierId" required /></label>
      <label>Bases aprobadas, condiciones de grabación y devoluciones<textarea name="terms" minLength={40} required rows={7} /></label>
      <button disabled={busy}>Guardar y programar</button>
    </form>}
    {!!desk?.entries.length && <><h3>Candidaturas</h3>{desk.entries.map(e => <article key={e.id}>
      <strong>#{e.id} · {e.name} · {e.song}</strong><p>{e.genre} · {e.credits} · integrantes {e.members.join(', ')} · orden {e.orderId ?? 'pendiente'} · {e.verified ? 'pago verificado' : 'sin conciliar'} · {e.approved ? 'admitida' : 'por revisar'}</p>
      <a href={recordingUrl(e)} target="_blank" rel="noreferrer">Revisar grabación</a>
    </article>)}</>}
    {!!desk?.cohorts.length && <><h3>Comunidad después del festival</h3>{desk.cohorts.map(m=><p key={m.id}>{m.song} · {m.acquired} fans adquiridos · {m.retained ?? 'pendiente'} retenidos a 30 días · {m.returned ?? 'pendiente'} regresos al estreno · {m.listened ?? 'pendiente'} escuchas de 30 segundos</p>)}</>}
    {!!desk?.observations.length && <><h3>Reclamos</h3>{desk.observations.map(o=><p key={o.id}>#{o.id} · {o.reason} · {o.resolution ?? 'abierto'}</p>)}</>}
    {contest && contest.phase!=='draft' && <form onSubmit={event => {event.preventDefault();const data=new FormData(event.currentTarget);void act(action,Object.fromEntries(data.entries()));}}>
      <label>Acción<select value={action} onChange={e=>setAction(e.target.value)}>
        {Object.entries({approve:'Admitir con pago verificado',exclude:'Excluir apoyo revisado',restore:'Restituir apoyo',resolve:'Resolver reclamo',withdraw:'Retirar candidatura con fundamento',winner:'Confirmar ganador de categoría',publish:'Vincular sesión estrenada'}).map(([v,l])=><option key={v} value={v}>{l}</option>)}</select></label>
      {action==='resolve'?<label>Folio del reclamo<input name="observation" type="number" min="1" required /></label>:<label>Número de candidatura<input name="entry" type="number" min="1" required /></label>}
      {['exclude','restore'].includes(action) && <label>ID de la cuenta revisada<input name="fan" type="number" min="1" required /></label>}
      {['withdraw','exclude','restore','winner','resolve'].includes(action) && <label>Fundamento de la decisión<textarea name="reason" minLength={4} maxLength={1200} required /></label>}
      {action==='publish' && <label>Ruta del estreno TDF<input name="path" placeholder="/records?recording=…" required /></label>}
      <button disabled={busy}>Registrar decisión</button>
    </form>}
  </details>;
}
