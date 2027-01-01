import { useState, type FormEvent } from 'react';
import { Link, useParams, useSearchParams } from 'react-router-dom';
import { useQuery } from '@tanstack/react-query';
import { Fans } from '../api/fans';
import { uploadToDrive } from '../api/drive';
import { useSession } from '../session/SessionContext';
import { contests, genreName, localTime, recordingUrl, textField, contestUploadKey } from '../features/contests/contest';
import { ContestManagement } from '../features/contests/ContestManagement';
import ProductionStudio from '../features/contests/ProductionStudio';
import OpenCall from '../features/contests/OpenCall';
import ContestPremiere from '../features/contests/ContestPremiere';
import { isNotFoundError } from '../utils/notFoundError';
import './MusicContestPage.css';

const phases = { draft: 'Edición en preparación', registration: 'Convocatoria abierta', admission: 'Revisión de candidaturas',
  upcoming: 'Convocatoria programada', voting: 'Apoyo abierto', closed: 'Apoyo cerrado' };
export default function MusicContestPage() {
  const { edition = 'spacetrip-2027' } = useParams();
  // Remount private form state on edition/account switches.
  const { session } = useSession();
  return <ContestView key={edition+':'+(session?.partyId ?? session?.username ?? '')} edition={edition} />;
}
function ContestView({ edition }: { edition: string }) {
  const { session } = useSession();
  const staff = session?.roles.some(role => role.toLowerCase()==='admin') ?? false;
  const page = useQuery({ queryKey:['contest',edition], queryFn:()=>contests.page(edition), refetchInterval:30000, retry:false });
  const desk = useQuery({ queryKey:['contest-desk',edition,session?.username], queryFn:()=>contests.desk(edition),
    enabled:!!session, staleTime:0, gcTime:0, retry:false });
  const follows = useQuery({ queryKey:['contest-follows',session?.username], queryFn:Fans.listFollows, enabled:!!session, gcTime:0, retry:false });
  const [genre,setGenre] = useState('');
  const [busy,setBusy] = useState(false);
  const [notice,setNotice] = useState('');
  const [problem,setProblem] = useState('');
  const [upload,setUpload] = useState<{file:File;id:string}>();
  const [search]=useSearchParams();
  const c=page.data;
  const premiered=c?.ranking.find(r=>r.session_path && String(r.id)===search.get('sesion'));
  const mine=desk.data?.entries.find(entry=>entry.artist===session?.partyId);
  async function perform(work:()=>Promise<unknown>, success:string) {
    if (busy) return;
    setBusy(true); setProblem(''); setNotice('');
    try { await work(); setNotice(success); await Promise.all([page.refetch(), ...(session?[desk.refetch(),follows.refetch()]:[])]); }
    catch(e) { setProblem(e instanceof Error ? e.message : 'No pudimos completar la operación.'); }
    finally { setBusy(false); }
  }
  const act = (action:string,data:Record<string,unknown>)=>perform(()=>contests.act(edition,action,data),'Cambio registrado.');
  function apply(event:FormEvent<HTMLFormElement>) {
    event.preventDefault();
    if (!c) return;
    const form=new FormData(event.currentTarget);
    void perform(async ()=>{
      let media=mine?.media;
      const file=form.get('file');
      if (file instanceof File && file.size>0) {
        if (upload?.file===file) media=upload.id;
        else { const stored=await uploadToDrive(file,{destination:'tdf',visibility:'public',idempotencyKey:contestUploadKey(file)}); media=stored.id; setUpload({file,id:stored.id}); }
      }
      if (!media) throw new Error('Selecciona la grabación de la canción.');
      const members=textField(form, 'members').split(',').map(s=>s.trim()).filter(Boolean);
      if (members.some(s=> !/^[1-9][0-9]*$/.test(s) || !Number.isSafeInteger(Number(s)))) throw new Error('Revisa los IDs de integrantes.');
      return contests.act(edition,'apply',{song:form.get('song'),genre:form.get('genre'),media,members,
        credits:form.get('credits'),consent:form.has('terms'),terms:c.terms});
    },'Candidatura guardada. Puedes consultar y vincular tu orden de inscripción.');
  }
  function bindReceipt(event:FormEvent<HTMLFormElement>) {
    event.preventDefault(); if (!mine || !c) return;
    const f=new FormData(event.currentTarget); const orderId=Number(f.get('orderId'));
    void perform(()=>{
      let token=textField(f, 'token');
      if (!token) { try {token=localStorage.getItem(`tdf:event-ticket-checkout:${c.eventId}:${orderId}`)??'';} catch { /* allow manual key */ } }
      if (!token) throw new Error('Abre el comprobante en este navegador o ingresa su clave de consulta.');
      return contests.act(edition,'receipt',{entry:mine.id,orderId,token});
    },'Orden vinculada. La admisión requiere pago conciliado y revisión artística.');
  }
  const login='/login?redirect='+encodeURIComponent('/concursos/'+edition);
  if (c?.openCall) return <main className="music-contest">
    <header className="contest-cover contest-cover-studio"><div><span>TDF Records · Sesiones en vivo</span><h1>{c.title}</h1><p>{c.venue}</p></div></header>
    <OpenCall edition={edition} contest={c} desk={desk.data?.openCall} entries={desk.data?.entries} identity={desk.data?.identity} fans={desk.data?.fans} jury={desk.data?.jury} deskError={desk.isError} signedIn={!!session}
      refresh={()=>Promise.all([page.refetch(),...(session?[desk.refetch()]:[])])}/>
  </main>;
  return <main className="music-contest">
    <header className="contest-cover"><div><span>TDF Records · Sesiones en vivo</span>
      <h1>{c?.title ?? desk.data?.studio?.edition.title ?? 'Concurso musical'}</h1>
      {c && <p>{c.venue} · {new Date(c.showDate+'T12:00:00-05:00').toLocaleDateString('es-EC',{month:'long',year:'numeric',timeZone:'America/Guayaquil'})}</p>}
    </div></header>
    {problem && <p role="alert">{problem}</p>}{notice && <p role="status">{notice}</p>}
    {page.isLoading && <p>Cargando edición…</p>}
    {page.isError && !desk.data?.studio && isNotFoundError(page.error) && <p role="status">Esta edición todavía no está disponible. Vuelve pronto.</p>}
    {page.isError && !desk.data?.studio && !isNotFoundError(page.error) && <p role="alert">No se pudo cargar esta edición. <button onClick={()=>void page.refetch()}>Reintentar</button></p>}
    {c && <>{premiered && <ContestPremiere key={premiered.id} edition={edition} entry={premiered} signedIn={!!session}/>}<section><h2>{phases[c.phase]}</h2>
      <p>Descubre música original y acompaña a los artistas hasta la grabación de su sesión frente al público.</p>
      <p><strong>Apoyo del público</strong> · {localTime(c.opens)} — {localTime(c.closes)} (Ecuador).</p>
      <p>{c.genres.map(genreName).join(' · ')}</p>
      <details><summary>Bases, grabación y condiciones</summary><div className="contest-terms">{c.terms || 'Las bases están en revisión. La edición todavía no recibe pagos.'}</div></details>
    </section>
    <section><h2>Ranking por género</h2><p>3 puntos por fan nuevo activo y 1 por cuenta con reacción. Puedes apoyar a varios proyectos.</p>
      <label>Género <select value={genre} onChange={e=>setGenre(e.target.value)}><option value="">Todos</option>{c.genres.map(g=><option key={g} value={g}>{genreName(g)}</option>)}</select></label>
      <p>Actualizado el {localTime(c.asOf)} (Ecuador)</p>
      {c.ranking.filter(r=>!genre||r.genre===genre).length===0 && <p>Todavía no hay candidaturas en este ranking.</p>}
      {c.ranking.filter(r=>!genre||r.genre===genre).map(r=>{
        const reacting=desk.data?.supported.includes(r.id)??false;
        const following=follows.data?.some(f=>f.ffArtistId===r.artist)??false;
        return <article className="contest-entry" key={r.id}><small>{genreName(r.genre)} · Puesto {r.position}{r.winner?' · Ganador':''}</small>
          <h3>{r.song}</h3><p><Link to={'/artista/'+r.artist}>{r.artist_name}</Link> · <Link to={'/fans/clubs/'+r.artist}>Club de fans</Link></p>
    {/* eslint-disable-next-line jsx-a11y/media-has-caption -- Artist-supplied recordings currently have no timed text resource. */}
          {r.media_type.startsWith('video/')?<video controls preload="none" src={recordingUrl(r)}/>:<audio controls preload="none" src={recordingUrl(r)}/>}
          <p><strong>{r.points} puntos</strong> · {r.fans} fans nuevos · {r.reactions} reacciones</p>
          {session ? <div className="contest-actions"><button disabled={busy||!follows.isSuccess||session.partyId===r.artist} onClick={()=>void perform(
            ()=>following?Fans.unfollow(r.artist):Fans.follow(r.artist),following?'Seguimiento retirado.':'Ya sigues al artista.')}>{following?'Dejar de seguir':'Seguir al artista'}</button>
            {c.phase==='voting' && <button disabled={busy||!desk.isSuccess} onClick={()=>void act('react',{entry:r.id,active:!reacting})}>{reacting?'Retirar reacción':'Reaccionar'}</button>}</div>
            :<Link to={login}>Iniciar sesión para apoyar</Link>}
          {r.winner && <p>{r.reason}</p>}{r.session_path && <Link to={'?sesion='+r.id}>Ver la sesión en TDF Records</Link>}
        </article>;})}
    </section>
    {session && <section><h2>Tu candidatura</h2>
      {desk.isError && <p role="alert">No se pudo cargar tu ficha. <button onClick={()=>void desk.refetch()}>Reintentar</button></p>}
      {mine && <p>Folio #{mine.id} · {mine.approved?'Admitida':mine.verified?'Pago verificado · en revisión':'Pendiente de admisión'} · {mine.orderId?'Orden '+mine.orderId:'Sin orden vinculada'}</p>}
      {desk.isSuccess && !mine?.approved && (c.phase==='registration' || c.phase==='admission' && mine) && <form onSubmit={apply}>
        <Link to="/artista/crear">Crear o vincular perfil de artista</Link>
        <label>Canción original<input name="song" defaultValue={mine?.song} maxLength={160} required /></label>
        <label>Género<select name="genre" defaultValue={mine?.genre}>{c.genres.map(g=><option key={g} value={g}>{genreName(g)}</option>)}</select></label>
        <label>Grabación pública en TDF (audio o video)<input name="file" type="file" accept="audio/*,video/*" required={!mine}/></label>
        <label>Créditos de composición e interpretación<textarea name="credits" defaultValue={mine?.credits} maxLength={2000} required /></label>
        <label>IDs de los demás integrantes, separados por coma<input name="members" defaultValue={mine?.members.filter(n=>n!==session.partyId).join(', ')} /></label>
        <label><input type="checkbox" name="terms" required/> Declaro mi representación, la originalidad y permisos de la obra, y acepto las bases y condiciones de grabación mostradas.</label>
        <button disabled={busy}>Guardar candidatura</button>
      </form>}
      {mine && !mine.approved && c.eventId && ['registration','admission'].includes(c.phase) && <><p>{mine.orderId ? <Link to={'/eventos/'+c.eventId+'/orden/'+mine.orderId}>Abrir comprobante #{mine.orderId}</Link> :
          <Link to={'/eventos/'+c.eventId+'/entradas?concurso='+encodeURIComponent(edition)+'&candidatura='+mine.id}>Pagar inscripción · USD {(c.feeMinor/100).toFixed(2)}</Link>}</p>
        {['failed','expired','cancelled','refunded'].includes(mine.payment??'') && <button disabled={busy} onClick={()=>void act('renew',{entry:mine.id})}>Iniciar una nueva orden</button>}
        <form onSubmit={bindReceipt}><label>Número de orden<input name="orderId" type="number" min="1" required /></label>
        <label>Clave de consulta si compraste en otro dispositivo<input name="token" type="password" autoComplete="off" /></label>
        <button disabled={busy}>Vincular comprobante</button></form></>}
    </section>}
    {!session && c.phase==='registration' && <Link to={login}>Iniciar sesión para inscribir mi proyecto</Link>}
    {session && ['voting','closed'].includes(c.phase) && <details><summary>Observaciones y reclamos</summary>
      {desk.data?.observations.map(o=><p key={o.id}>Folio #{o.id} · {o.resolution ?? 'En revisión'}</p>)}
      <form onSubmit={e=>{e.preventDefault();void act('observe',{reason:new FormData(e.currentTarget).get('reason')});}}>
      <label>Hecho, candidatura y evidencia<textarea name="reason" maxLength={1200} required /></label><button disabled={busy}>Registrar observación</button></form></details>}
    </>}
    {desk.data?.studio && <ProductionStudio edition={edition} studio={desk.data.studio} refresh={desk.refetch}/>}
    {(staff || desk.data?.studio?.production === true) && (c !== undefined || desk.data?.studio?.edition.contest === true) && <ContestManagement contest={c} desk={desk.data} act={act} busy={busy}/>}
  </main>;
}
