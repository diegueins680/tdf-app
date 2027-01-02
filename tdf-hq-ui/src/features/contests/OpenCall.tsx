import { useState, type FormEvent } from 'react';
import { Link, useSearchParams } from 'react-router-dom';
import { uploadToDrive } from '../../api/drive';
import FanBoard from './FanBoard';
import FanIdentityPanel from './FanIdentityPanel';
import JuryPanel, { ContestResultView } from './Jury';
import { InviteManager, JuryInvitation, PublicJury } from './JuryInvitations';
import { contests, contestUploadKey, recordingUrl, textField, type Application, type Contest, type OpenCallDesk, type FanIdentity, type FanDesk, type JuryDesk } from './contest';

const phaseTitle = { draft: 'Convocatoria en preparación', upcoming: 'La convocatoria abre pronto', registration: 'Convocatoria abierta',
  admission: 'Preselección en curso', voting: 'Competencia de fans', closed: 'Competencia cerrada' };
const day = (iso: string) => new Date(iso).toLocaleDateString('es-EC', { day: 'numeric', month: 'long', timeZone: 'America/Guayaquil' });
const calendarDay = (date: string) => day(date + 'T12:00:00-05:00');
// Deadlines are stored as the first instant that no longer counts.
const lastDay = (iso: string) => day(new Date(Date.parse(iso) - 60_000).toISOString());
const lines = (form: FormData, name: string) => textField(form, name).split(/\r?\n/).map(v => v.trim()).filter(Boolean);
const usd = (minor: number) => 'USD ' + (minor / 100).toFixed(minor % 100 ? 2 : 0);

interface Props { edition: string; contest: Contest; desk?: OpenCallDesk | null; identity?: FanIdentity | null; fans?: FanDesk | null; jury?: JuryDesk | null; deskError: boolean; signedIn: boolean; refresh: () => Promise<unknown> }

export default function OpenCall({ edition, contest, desk, identity, fans, jury, deskError, signedIn, refresh }: Props) {
  const [busy, setBusy] = useState(false);
  const [notice, setNotice] = useState('');
  const [problem, setProblem] = useState('');
  const [search] = useSearchParams();
  const call = contest.openCall;
  if (!call) return null;

  async function perform(work: () => Promise<unknown>, success: string) {
    if (busy) return;
    setBusy(true); setProblem(''); setNotice('');
    try { await work(); setNotice(success); await refresh(); }
    catch (e) { setProblem(e instanceof Error ? e.message : 'No pudimos guardar el cambio. Intenta otra vez.'); }
    finally { setBusy(false); }
  }
  const act = (action: string, body: Record<string, unknown>, success: string) => perform(() => contests.act(edition, action, body), success);
  const mine = desk?.applications.find(a => a.mine);
  const active = mine && !mine.withdrawn ? mine : undefined;
  const login = '/login?redirect=' + encodeURIComponent('/concursos/' + edition);
  const fee = contest.feeMinor;
  const paid = (a: Application) => fee === 0 || !!a.paid;

  // Prize and dates are announced with the approved terms, not before.
  if (contest.phase === 'draft' && !desk?.staff) return <section><h2>{phaseTitle.draft}</h2><p>Pronto publicaremos las bases y las fechas.</p></section>;
  return <>
    <section><h2>{phaseTitle[contest.phase]}</h2>
      <p>{fee > 0 ? `Postula con una canción original, de cualquier género. La inscripción cuesta ${usd(fee)} por banda, sin importar cuántos integrantes tenga.` : 'Postula gratis con una canción original, de cualquier género.'} La banda ganadora graba una sesión en vivo en los estudios de TDF Records.</p>
      <ol className="contest-steps">
        <li><strong>Postulación:</strong> hasta el {lastDay(contest.registrationEnds)}, 23:59.{fee > 0 && ' La postulación entra a revisión cuando se confirma el pago, que también cierra en ese plazo. La inscripción no se reembolsa.'}</li>
        <li><strong>Finalistas:</strong> TDF elige hasta {call.finalistLimit} por originalidad, interpretación y viabilidad de la sesión.</li>
        <li><strong>Competencia de fans:</strong> del {day(contest.opens)} al {lastDay(contest.closes)}. Suman las personas en tu club de fans y sus reacciones y comentarios en TDF. Un jurado completa el puntaje.</li>
        <li><strong>Anuncio:</strong> {calendarDay(call.announcement)}.</li>
        <li><strong>Grabación:</strong> un día entre el {calendarDay(call.recordingStarts)} y el {calendarDay(call.recordingEnds)}.</li>
      </ol>
      <p><strong>Premio:</strong> un día de estudio de hasta 10 horas, con hasta 5 temas originales, grabación de audio y video, mezcla y masterización. El viaje, la estadía y la alimentación corren por cuenta de la banda.</p>
      {contest.terms && <details><summary>Leer las bases completas</summary><div className="contest-terms">{contest.terms}</div></details>}
      <p className="contest-note">Horarios de Ecuador.</p>
    </section>
    {problem && <p role="alert">{problem}</p>}{notice && <p role="status">{notice}</p>}

    {!signedIn && contest.phase === 'registration' && <Link className="contest-primary" to={login}>Iniciar sesión para postular</Link>}
    {signedIn && <section>
      {deskError && <p role="alert">No se pudo cargar tu postulación. <button onClick={() => void refresh()}>Reintentar</button></p>}
      {active && <><h2>Tu postulación</h2>
        <p><strong>{active.song}</strong> · Recibida. Folio #{active.id}{paid(active) ? (fee > 0 ? (active.feeExempt ? ' · Postulaste con las bases gratuitas, sin pago' : ' · Inscripción pagada') : '') : ' · Falta pagar la inscripción'}</p>
        <Player entry={active} />
        {fee > 0 && !paid(active) && contest.phase === 'registration' && contest.eventId &&
          <Payment edition={edition} eventId={contest.eventId} fee={fee} application={active} busy={busy} act={act} />}</>}
      {desk && contest.phase === 'registration' && (active
        ? <><details><summary>Editar postulación</summary><ApplicationForm key={active.updatedAt} edition={edition} contest={contest} current={active} busy={busy} perform={perform} /></details>
          <details><summary>Retirar postulación</summary><p>Puedes volver a postular antes del cierre.{fee > 0 && ' La inscripción pagada no se reembolsa y sigue valiendo si vuelves a postular.'}</p>
            <button disabled={busy} onClick={() => void act('open-withdraw', {}, 'Retiraste tu postulación.')}>Confirmar retiro</button></details></>
        : <><h2>Postula tu proyecto</h2><ApplicationForm edition={edition} contest={contest} current={mine} busy={busy} perform={perform} /></>)}
    </section>}
    {call.result && <ContestResultView result={call.result} />}
    <JuryInvitation edition={edition} token={search.get('jurado')} jury={jury} signedIn={signedIn} busy={busy} act={act} />
    {call.board && <FanBoard board={call.board} fans={fans} staff={!!desk?.staff} busy={busy} act={act} />}
    {call.jury && <PublicJury jury={call.jury} size={call.jurySize ?? 7} />}
    {desk?.staff && jury && !jury.announced && <InviteManager edition={edition} jury={jury} busy={busy} perform={perform} act={act} />}
    {jury && (jury.juror || desk?.staff) && <JuryPanel jury={jury} result={call.result} staff={!!desk?.staff} director={!!desk?.director} busy={busy} act={act} />}
    {signedIn && contest.phase !== 'closed' && <FanIdentityPanel edition={edition} identity={identity} refresh={refresh} />}
    {desk?.staff && <Review contest={contest} desk={desk} paid={paid} busy={busy} act={act} />}
  </>;
}

function Player({ entry }: { entry: Application }) {
  const media = { controls: true, preload: 'none', src: recordingUrl(entry), 'aria-label': entry.song };
  /* eslint-disable jsx-a11y/media-has-caption -- Artist-supplied recordings have no timed text resource. */
  return entry.media_type.startsWith('video/') ? <video {...media} /> : <audio {...media} />;
  /* eslint-enable jsx-a11y/media-has-caption */
}

function ApplicationForm({ edition, contest, current, busy, perform }: { edition: string; contest: Contest; current?: Application; busy: boolean;
  perform: (work: () => Promise<unknown>, success: string) => Promise<void> }) {
  const [minors, setMinors] = useState(current?.hasMinors ?? false);
  const [upload, setUpload] = useState<{ file: File; id: string }>();
  function submit(event: FormEvent<HTMLFormElement>) {
    event.preventDefault();
    const form = new FormData(event.currentTarget);
    const file = event.currentTarget.querySelector<HTMLInputElement>('input[name=file]')?.files?.[0];
    void perform(async () => {
      let media = current?.media;
      if (file && file.size > 0) {
        if (upload?.file === file) media = upload.id;
        else {
          const stored = await uploadToDrive(file, { destination: 'tdf', visibility: 'public', idempotencyKey: contestUploadKey(file) });
          media = stored.id; setUpload({ file, id: stored.id });
        }
      }
      if (!media) throw new Error('Selecciona el archivo de tu canción.');
      return contests.act(edition, 'open-apply', { media, song: textField(form, 'song'), genre: textField(form, 'genre'), credits: textField(form, 'credits'),
        contactName: textField(form, 'contactName'), contactPhone: textField(form, 'contactPhone'), city: textField(form, 'city'),
        links: lines(form, 'links'), lineup: lines(form, 'lineup'), minors, guardian: minors && form.has('guardian'),
        adult: form.has('adult'), original: form.has('original'), available: form.has('available'), travel: form.has('travel'),
        accepted: form.has('accepted'), terms: contest.terms });
    }, contest.feeMinor > 0 && !current ? `Recibimos tu postulación. Paga la inscripción de ${usd(contest.feeMinor)} para que entre a revisión.` : 'Recibimos tu postulación. Puedes editarla hasta el cierre.');
  }
  return <form onSubmit={submit}>
    {!current && <p>Necesitas un perfil de artista. <Link to="/artista/crear">Crear mi perfil</Link></p>}
    <label>Canción original<input name="song" defaultValue={current?.song} maxLength={160} required /></label>
    <label>{current ? 'Cambiar archivo (opcional)' : 'Archivo de audio o video'}<input name="file" type="file" accept="audio/*,video/*" required={!current} /></label>
    <p className="contest-note">Quien tenga el enlace del archivo podrá escucharlo.</p>
    <label>Género<input name="genre" defaultValue={current?.genre} minLength={2} maxLength={60} required /></label>
    <label>Créditos: quién compuso e interpretó la canción<textarea name="credits" defaultValue={current?.credits} maxLength={2000} required /></label>
    <label>Integrantes, uno por línea<textarea name="lineup" defaultValue={current?.lineup.join('\n')} placeholder="Nombre, instrumento" required /></label>
    <label>Enlaces, uno por línea (opcional, hasta 5)<textarea name="links" defaultValue={current?.links.join('\n')} placeholder="https://" /></label>
    <label>Ciudad<input name="city" defaultValue={current?.city} minLength={2} maxLength={120} required /></label>
    <label>Nombre de contacto<input name="contactName" defaultValue={current?.contactName} autoComplete="name" minLength={2} maxLength={160} required /></label>
    <label>Teléfono de contacto<input name="contactPhone" type="tel" defaultValue={current?.contactPhone} autoComplete="tel" maxLength={21} required /></label>
    <p className="contest-note">Solo el equipo de TDF verá tus datos de contacto.</p>
    <label><input type="checkbox" name="adult" required /> Tengo 18 años o más y represento al proyecto.</label>
    <label><input type="checkbox" name="original" required /> La música es original y tenemos los derechos para presentarla.</label>
    <label><input type="checkbox" name="available" required /> Podemos grabar entre el {calendarDay(contest.openCall?.recordingStarts ?? contest.showDate)} y el {calendarDay(contest.openCall?.recordingEnds ?? contest.showDate)}.</label>
    <label><input type="checkbox" name="travel" required /> Cubriremos nuestro viaje, estadía y demás gastos.</label>
    <label><input type="checkbox" checked={minors} onChange={e => setMinors(e.target.checked)} /> Hay integrantes menores de 18 años.</label>
    {minors && <label><input type="checkbox" name="guardian" required /> Tenemos la autorización de su representante legal.</label>}
    <label><input type="checkbox" name="accepted" required /> Leí y acepto las bases.</label>
    <button disabled={busy}>{busy ? 'Enviando…' : current ? 'Guardar cambios' : 'Enviar postulación'}</button>
  </form>;
}

function Payment({ edition, eventId, fee, application, busy, act }: { edition: string; eventId: number; fee: number; application: Application; busy: boolean;
  act: (action: string, body: Record<string, unknown>, success: string) => Promise<void> }) {
  function bind(event: FormEvent<HTMLFormElement>) {
    event.preventDefault();
    const form = new FormData(event.currentTarget);
    const orderId = Number(form.get('orderId'));
    let token = textField(form, 'token');
    if (!token) { try { token = localStorage.getItem(`tdf:event-ticket-checkout:${eventId}:${orderId}`) ?? ''; } catch { /* allow manual key */ } }
    void act('open-receipt', { orderId, token }, 'Vinculamos tu comprobante.');
  }
  // The server marks orders that ended; a live one keeps its receipt and is never replaced.
  const failed = !!application.paymentFinal;
  const order = application.orderId;
  return <div className="contest-panel">
    {order && !failed
      ? <p>Tu pago está en proceso. <Link to={`/eventos/${eventId}/orden/${order}`}>Ver comprobante #{order}</Link></p>
      : !order && <Link className="contest-primary" to={`/eventos/${eventId}/entradas?concurso=${encodeURIComponent(edition)}&candidatura=${application.id}`}>Pagar inscripción · {usd(fee)}</Link>}
    {failed && <p>El pago anterior no se completó. <button disabled={busy} onClick={() => void act('open-renew', {}, 'Puedes pagar otra vez.')}>Intentar otro pago</button></p>}
    <details><summary>¿Pagaste desde otro dispositivo?</summary><form onSubmit={bind}>
      <label>Número de orden<input name="orderId" type="number" min="1" required /></label>
      <label>Clave de consulta (si compraste en otro dispositivo)<input name="token" type="password" autoComplete="off" /></label>
      <button disabled={busy}>Vincular comprobante</button></form></details>
  </div>;
}

function Review({ contest, desk, paid, busy, act }: { contest: Contest; desk: OpenCallDesk; paid: (a: Application) => boolean; busy: boolean;
  act: (action: string, body: Record<string, unknown>, success: string) => Promise<void> }) {
  const [terms, setTerms] = useState(desk.draftTerms ?? '');
  const active = desk.applications.filter(a => !a.withdrawn);
  const saved = terms.trim() === desk.draftTerms;
  const [tier, setTier] = useState(contest.tierId ? String(contest.tierId) : '');
  return <section className="contest-panel"><h2>Equipo de TDF</h2>
    {contest.phase === 'draft' && <form onSubmit={e => { e.preventDefault(); void act('open-save', { terms }, 'Borrador guardado.'); }}>
      <label>Bases del concurso<textarea value={terms} onChange={e => setTerms(e.target.value)} rows={14} minLength={40} required /></label>
      <button disabled={busy || saved}>Guardar borrador</button>
      {desk.director
        ? <button type="button" disabled={busy || !saved || terms.trim().length < 40} onClick={() => void act('open-publish', { terms: desk.draftTerms }, 'La convocatoria quedó abierta.')}>Aprobar bases y abrir convocatoria</button>
        : <p>Dirección aprueba las bases y abre la convocatoria.</p>}
      <p className="contest-note">Al abrir, las bases solo cambian una vez, para activar la inscripción pagada.</p>
    </form>}
    {contest.phase === 'registration' && contest.feeMinor === 0 && desk.director && <Reprice desk={desk} busy={busy} act={act} />}
    {contest.phase === 'draft' && <form onSubmit={e => { e.preventDefault(); void act('open-fee', { tierId: tier ? Number(tier) : null }, tier ? 'Inscripción guardada.' : 'La convocatoria queda gratuita.'); }}>
      <p>Inscripción: {contest.feeMinor > 0 ? usd(contest.feeMinor) + ' por postulación' : 'gratuita'}</p>
      <label>ID de la tarifa de inscripción (código contest-registration, vacío para gratuita)<input value={tier} onChange={e => setTier(e.target.value)} inputMode="numeric" pattern="[0-9]*" /></label>
      <button disabled={busy}>Guardar inscripción</button>
      <p className="contest-note">El precio sale de la tarifa. Al abrir, la inscripción ya no cambia.</p>
    </form>}
    {contest.phase !== 'draft' && <><p>{active.length} postulaciones{contest.feeMinor > 0 ? ` · ${active.filter(a => paid(a)).length} con pago` : ''} · {active.filter(a => a.shortlisted).length} de {contest.openCall?.finalistLimit} preseleccionadas</p>
      {active.map(a => <article className="contest-entry" key={a.id}><h3>{a.name} · {a.song}</h3>
        <p>{a.genre} · {a.city}{a.hasMinors ? ' · Con menores de edad' : ''}{a.shortlisted ? ' · Preseleccionada' : ''}{contest.feeMinor > 0 ? (a.feeExempt ? ' · Postuló con bases gratuitas' : paid(a) ? ' · Pago conciliado' : ' · Sin pago conciliado') : ''}</p>
        <Player entry={a} />
        <details><summary>Ver detalles</summary><p>{a.credits}</p><p>{a.lineup.join(' · ')}</p><p>{a.contactName} · {a.contactPhone}</p>
          {a.links.map(link => <p key={link}><a href={link} target="_blank" rel="noreferrer nofollow">{link}</a></p>)}</details>
        {['registration', 'admission'].includes(contest.phase) && <form key={a.updatedAt} onSubmit={e => { e.preventDefault(); void act('open-review',
          { entry: a.id, updatedAt: a.updatedAt, shortlisted: !a.shortlisted, note: textField(new FormData(e.currentTarget), 'note') }, a.shortlisted ? 'Quitada de la preselección.' : 'Agregada a la preselección.'); }}>
          <label>Nota interna<textarea name="note" defaultValue={a.reviewNote} maxLength={1200} /></label>
          <button disabled={busy || (!a.shortlisted && !paid(a))}>{a.shortlisted ? 'Quitar de la preselección' : 'Preseleccionar'}</button></form>}
      </article>)}</>}
  </section>;
}

// Direction may start charging an open free call once, with new terms; earlier applications stay free.
function Reprice({ desk, busy, act }: { desk: OpenCallDesk; busy: boolean;
  act: (action: string, body: Record<string, unknown>, success: string) => Promise<void> }) {
  const [terms, setTerms] = useState(desk.draftTerms ?? '');
  const [tier, setTier] = useState('');
  const changed = terms.trim().length >= 40 && terms.trim() !== desk.draftTerms;
  return <form onSubmit={e => { e.preventDefault(); void act('open-reprice', { tierId: Number(tier), terms }, 'La inscripción pagada quedó activa.'); }}>
    <h3>Activar inscripción pagada</h3>
    <label>Bases nuevas<textarea value={terms} onChange={e => setTerms(e.target.value)} rows={14} minLength={40} required /></label>
    <label>ID de la tarifa de inscripción (código contest-registration)<input value={tier} onChange={e => setTier(e.target.value)} inputMode="numeric" pattern="[0-9]+" required /></label>
    <button disabled={busy || !changed || !tier}>Aprobar bases y activar el cobro</button>
    <p className="contest-note">Se hace una sola vez. Las postulaciones recibidas hasta ahora quedan gratis; las nuevas aceptan estas bases y pagan la inscripción.</p>
  </form>;
}
