import { useState, type FormEvent } from 'react';
import { Link } from 'react-router-dom';
import { UserSelector } from '../../components/party-selector/PartySelector';
import type { PartySelectorOption } from '../../api/partySelector';
import { recordingUrl, textField, type ContestResult, type JuryDesk, type JuryFinalist, type ResultRow } from './contest';

type Act = (action: string, body: Record<string, unknown>, success: string) => Promise<unknown>;
const score = (n: number) => n.toLocaleString('es-EC', { maximumFractionDigits: 2 });

function ResultTable({ rows, winner, caption }: { rows: ResultRow[]; winner?: number; caption: string }) {
  return <table className="contest-board">
    <caption>{caption}</caption>
    <thead><tr><th scope="col">Puesto</th><th scope="col">Finalista</th><th scope="col">Fans (70 %)</th><th scope="col">Jurado (30 %)</th>
      <th scope="col">Final</th><th scope="col">Club</th></tr></thead>
    <tbody>{rows.map(r => <tr key={r.entry} aria-current={r.entry === winner ? 'true' : undefined}>
      <td>{r.position}</td><td><Link to={`/fans/clubs/${r.artist}`}>{r.name}</Link>{r.entry === winner && ' · Ganador'}</td>
      <td>{score(r.fanScore)}</td><td>{score(r.juryScore)}</td><td><strong>{score(r.final)}</strong></td><td>{r.members}</td>
    </tr>)}</tbody>
  </table>;
}

/** The announced result, frozen when the director announced it. */
export function ContestResultView({ result }: { result: ContestResult }) {
  const names = new Map(result.rows.map(r => [r.entry, r.name]));
  return <section aria-labelledby="contest-result-title">
    <h2 id="contest-result-title">Ganador: {result.name}</h2>
    {result.passed.length > 0 && <ul>{result.passed.map(p =>
      <li key={p.entry}>El premio pasó de {names.get(p.entry)} al siguiente puesto: {p.reason}</li>)}</ul>}
    {result.tied.length > 1 && result.passed.length === 0 && <p>Hubo un empate en el primer lugar. Decisión de dirección: {result.reason}</p>}
    <ResultTable rows={result.rows} winner={result.winner} caption="Puntaje final: 70 % fans y 30 % jurado. Desempatan el jurado y luego las personas en el club." />
  </section>;
}

interface Props { jury: JuryDesk; result?: ContestResult | null; staff: boolean; director: boolean; busy: boolean; act: Act }

export default function JuryPanel({ jury, result, staff, director, busy, act }: Props) {
  const finalists = jury.finalists ?? [];
  return <section className="contest-panel" aria-labelledby="jury-title">
    <h2 id="jury-title">Jurado</h2>
    {jury.juror && <>
      <p>Califica cada proyecto finalista de 0 a 100. Si tienes un conflicto de interés, abstente y explica el motivo.
        Nadie ve tus notas hasta el anuncio. {jury.complete
          ? 'El jurado completó sus notas: ya no se pueden cambiar.'
          : 'Puedes cambiarlas hasta que todo el jurado termine.'}</p>
      {finalists.map(f => <MarkForm key={`${f.entry}-${f.mine?.score ?? 'x'}-${f.mine?.note ?? ''}`} finalist={f}
        locked={jury.complete || jury.announced} busy={busy} act={act} />)}
    </>}
    {staff && jury.jurors && <>
      <h3>Avance</h3>
      {jury.jurors.length === 0 ? <p>Dirección todavía no nombra al jurado.</p> :
        <ul>{jury.jurors.map(j => <li key={j.party}>{j.name}: {j.marked} de {finalists.length} finalistas
          {director && !jury.jurors?.some(x => x.marked > 0) && <> <button disabled={busy}
            onClick={() => void act('jury-remove', { party: j.party }, `Quitaste a ${j.name} del jurado.`)}>Quitar</button></>}</li>)}</ul>}
      {director && !jury.jurors.some(j => j.marked > 0) && !jury.announced && <Appoint busy={busy} act={act} />}
      {!director && <p className="contest-note">Dirección nombra al jurado y anuncia el resultado.</p>}
    </>}
    {director && jury.preview && !result && <Announce rows={jury.preview} busy={busy} act={act} />}
    {director && result && <PassPrize result={result} busy={busy} act={act} />}
  </section>;
}

function MarkForm({ finalist: f, locked, busy, act }: { finalist: JuryFinalist; locked: boolean; busy: boolean; act: Act }) {
  const [abstain, setAbstain] = useState(f.conflict || (f.mine?.abstained ?? false));
  function submit(event: FormEvent<HTMLFormElement>) {
    event.preventDefault();
    const form = new FormData(event.currentTarget);
    const note = textField(form, 'note');
    void act('jury-mark', abstain ? { entry: f.entry, abstain: true, note } : { entry: f.entry, score: Number(textField(form, 'score')), note },
      abstain ? `Registraste tu abstención para ${f.name}.` : `Guardaste tu nota para ${f.name}.`);
  }
  const media = { controls: true, preload: 'none', src: recordingUrl(f), 'aria-label': f.song };
  return <article className="contest-entry">
    <h3>{f.name} · {f.song}</h3>
    {/* eslint-disable-next-line jsx-a11y/media-has-caption -- Artist-supplied recordings have no timed text resource. */}
    {f.media_type.startsWith('video/') ? <video {...media} /> : <audio {...media} />}
    {f.links.map(link => <p key={link}><a href={link} target="_blank" rel="noreferrer nofollow">{link}</a></p>)}
    {f.mine && <p>Tu nota: {f.mine.abstained ? `abstención (${f.mine.note})` : f.mine.score}</p>}
    {!locked && <form onSubmit={submit}>
      {f.conflict
        ? <p className="contest-note">Formas parte de este proyecto: solo puedes abstenerte.</p>
        : <label><input type="checkbox" checked={abstain} onChange={e => setAbstain(e.target.checked)} /> Me abstengo por conflicto de interés</label>}
      {!abstain && <label>Nota de 0 a 100<input name="score" type="number" min={0} max={100} step={1} required
        defaultValue={f.mine?.score ?? undefined} /></label>}
      <label>{abstain ? 'Motivo de la abstención' : 'Comentario (opcional)'}<textarea name="note" maxLength={600}
        minLength={abstain ? 10 : undefined} required={abstain} defaultValue={f.mine?.note} /></label>
      <button disabled={busy}>{abstain ? 'Registrar abstención' : 'Guardar nota'}</button>
    </form>}
  </article>;
}

function Appoint({ busy, act }: { busy: boolean; act: Act }) {
  const [person, setPerson] = useState<PartySelectorOption | null>(null);
  return <div>
    <UserSelector value={person} onChange={setPerson} field={{ label: 'Agregar al jurado', helperText: 'Busca por nombre o @usuario.' }}
      search={{ context: 'operations' }} />
    <button disabled={busy || !person} onClick={() => person && void act('jury-appoint', { party: person.partyId },
      `${person.displayName} forma parte del jurado.`).then(() => setPerson(null))}>Nombrar jurado</button>
    <p className="contest-note">El jurado queda fijo cuando alguien registra su primera nota.</p>
  </div>;
}

function Announce({ rows, busy, act }: { rows: ResultRow[]; busy: boolean; act: Act }) {
  const tied = rows.filter(r => r.position === 1);
  // The preview can change under the director (fan exclusions): a sole leader is always the
  // winner, and a pick among tied entries counts only while that entry is still tied first.
  const [picked, setWinner] = useState<number | undefined>(undefined);
  const winner = tied.length === 1 ? tied[0]?.entry : tied.some(r => r.entry === picked) ? picked : undefined;
  const [reason, setReason] = useState('');
  const ready = winner !== undefined && (tied.length === 1 || reason.trim().length >= 10);
  const name = tied.find(r => r.entry === winner)?.name ?? '';
  return <div>
    <h3>Vista previa del resultado</h3>
    <ResultTable rows={rows} caption="Solo dirección ve esta tabla antes del anuncio." />
    {tied.length > 1 && <fieldset>
      <legend>Empate en el primer lugar: elige al ganador y explica la decisión</legend>
      {tied.map(r => <label key={r.entry}><input type="radio" name="winner" checked={winner === r.entry} onChange={() => setWinner(r.entry)} /> {r.name}</label>)}
      <label>Decisión motivada<textarea value={reason} onChange={e => setReason(e.target.value)} maxLength={1200} /></label>
    </fieldset>}
    <button disabled={busy || !ready} onClick={() => void act('result-announce', { winner, reason: reason.trim() },
      `Anunciaste a ${name} como ganador.`)}>Anunciar ganador{name && `: ${name}`}</button>
    <p className="contest-note">El anuncio publica esta tabla y no se puede deshacer. Se habilita desde el día del anuncio.</p>
  </div>;
}

function PassPrize({ result, busy, act }: { result: ContestResult; busy: boolean; act: Act }) {
  const held = new Set([result.winner, ...result.passed.map(p => p.entry)]);
  const left = result.rows.filter(r => !held.has(r.entry));
  const best = Math.min(...left.map(r => r.position));
  const next = left.filter(r => r.position === best);
  const [chosen, setTo] = useState<number | undefined>(undefined);
  const to = next.length === 1 ? next[0]?.entry : next.some(r => r.entry === chosen) ? chosen : undefined;
  const [reason, setReason] = useState('');
  if (next.length === 0) return null;
  return <details>
    <summary>El ganador no puede grabar</summary>
    <p>El premio pasa al siguiente puesto. Explica el motivo: queda publicado.</p>
    {next.map(r => <label key={r.entry}><input type="radio" name="next" checked={to === r.entry} onChange={() => setTo(r.entry)} /> {r.name}</label>)}
    <label>Motivo<textarea value={reason} onChange={e => setReason(e.target.value)} maxLength={1200} /></label>
    <button disabled={busy || to === undefined || reason.trim().length < 10}
      onClick={() => void act('result-pass', { from: result.winner, winner: to, reason: reason.trim() }, 'El premio pasó al siguiente puesto.')}>
      Pasar el premio</button>
  </details>;
}
