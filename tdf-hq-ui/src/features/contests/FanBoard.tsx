import { useState } from 'react';
import { Link } from 'react-router-dom';
import type { FanBoard as Board, FanDesk, FanSupport } from './contest';

interface Props {
  board: Board; fans?: FanDesk | null; staff: boolean; busy: boolean;
  act: (action: string, body: Record<string, unknown>, success: string) => Promise<unknown>;
}
const score = (n: number) => n.toLocaleString('es-EC', { maximumFractionDigits: 2 });
const detail = (s: FanSupport) =>
  [s.member && 'en el club (5)', s.reacted > 0 && `${Math.min(s.reacted, 5)} reacciones`, s.commented > 0 && `${Math.min(s.commented, 3)} comentarios (×2)`]
    .filter(Boolean).join(' · ');

export default function FanBoard({ board, fans, staff, busy, act }: Props) {
  const mine = new Map((fans?.mine ?? []).map(m => [m.entry, m]));
  return <section aria-labelledby="fan-board-title">
    <h2 id="fan-board-title">Competencia de fans</h2>
    <p className="contest-note">{board.provisional
      ? 'Tabla provisional: se actualiza con cada apoyo hasta el cierre. El jurado aporta el 30 % del puntaje final.'
      : 'La competencia de fans cerró. El jurado aporta el 30 % del puntaje final.'}</p>
    <p>Cada persona verificada suma por cada finalista: 5 puntos por estar en su club de fans, 1 por cada publicación del artista
      a la que reaccione (hasta 5) y 2 por cada publicación que comente (hasta 3). Solo cuenta lo que ocurre en TDF durante la competencia.</p>
    {board.rows.length === 0 ? <p>Pronto anunciaremos a las bandas finalistas.</p> :
      <table className="contest-board">
        <thead><tr><th scope="col">#</th><th scope="col">Finalista</th><th scope="col">Puntaje de fans</th><th scope="col">Puntos</th><th scope="col">Personas</th></tr></thead>
        <tbody>{board.rows.map((r, i) => {
          const m = mine.get(r.entry);
          return <tr key={r.entry}>
            <td>{i + 1}</td>
            <td><Link to={`/fans/clubs/${r.artist}`}>{r.name}</Link>
              {m && m.points > 0 && <div className="contest-note">Tu apoyo: {m.points} puntos ({detail(m)})</div>}</td>
            <td>{score(r.fanScore)}</td><td>{r.points}</td><td>{r.supporters}</td>
          </tr>;
        })}</tbody>
      </table>}
    {staff && fans?.supporters && <SupportReview board={board} fans={fans} busy={busy} act={act} />}
  </section>;
}

function SupportReview({ board, fans, busy, act }: { board: Board; fans: FanDesk; busy: boolean; act: Props['act'] }) {
  const [reason, setReason] = useState('');
  const names = new Map(board.rows.map(r => [r.entry, r.name]));
  const ready = reason.trim().length >= 10;
  const change = (op: 'fan-exclude' | 'fan-include', entry: number, fan: number, done: string) =>
    void act(op, { entry, fan, reason: reason.trim() }, done).then(() => setReason(''));
  return <details className="contest-review">
    <summary>Revisar apoyos ({fans.supporters?.length ?? 0})</summary>
    <p className="contest-note">Excluye solo con evidencia (cuentas duplicadas, compra de apoyos). Cada cambio queda registrado con su motivo.
      Las exclusiones masivas requieren aprobación de dirección.</p>
    <label>Motivo <input value={reason} onChange={e => setReason(e.target.value)} maxLength={600} /></label>
    <table className="contest-board">
      <thead><tr><th scope="col">Finalista</th><th scope="col">Persona</th><th scope="col">Detalle</th><th scope="col">Puntos</th><th scope="col">Acción</th></tr></thead>
      <tbody>{(fans.supporters ?? []).map(s => <tr key={`${s.entry}-${s.fan}`}>
        <td>{names.get(s.entry)}</td><td>{s.name} (#{s.fan})</td><td>{detail(s)}</td><td>{s.points}</td>
        <td><button disabled={busy || !ready} onClick={() => change('fan-exclude', s.entry, s.fan, `Excluiste a ${s.name}.`)}>Excluir</button></td>
      </tr>)}</tbody>
    </table>
    {(fans.excluded ?? []).length > 0 && <><h3>Excluidas</h3><ul>{(fans.excluded ?? []).map(x => <li key={`${x.entry}-${x.fan}`}>
      {x.name} (#{x.fan}) · {names.get(x.entry)}{' '}
      <button disabled={busy || !ready} onClick={() => change('fan-include', x.entry, x.fan, `Restauraste a ${x.name}.`)}>Restaurar</button></li>)}</ul></>}
  </details>;
}
