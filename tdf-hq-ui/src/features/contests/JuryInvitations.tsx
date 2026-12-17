import { useState, type FormEvent } from 'react';
import { Link } from 'react-router-dom';
import { contests, textField, type JuryDesk, type JuryInvite, type PublicJuror } from './contest';

type Act = (action: string, body: Record<string, unknown>, success: string) => Promise<unknown>;
type Perform = (work: () => Promise<unknown>, success: string) => Promise<void>;

/** Confirmed jurors, shown as each one takes a seat. */
export function PublicJury({ jury, size }: { jury: PublicJuror[]; size: number }) {
  if (jury.length === 0) return null;
  return <section aria-labelledby="public-jury-title">
    <h2 id="public-jury-title">Jurado confirmado</h2>
    <p>{jury.length} de {size} integrantes.</p>
    <ul className="contest-jury">{jury.map(j => <li key={j.artist}>
      <Link to={`/fans/clubs/${j.artist}`}>
        {j.photo && <img src={j.photo} alt="" width={96} height={96} loading="lazy" />}
        <span>{j.name}</span></Link>
    </li>)}</ul>
  </section>;
}

/** What an invited person sees when opening their personal link, and afterwards. */
export function JuryInvitation({ edition, token, jury, signedIn, busy, act }: {
  edition: string; token: string | null; jury?: JuryDesk | null; signedIn: boolean; busy: boolean; act: Act }) {
  const status = jury?.invitation;
  if (!token && !status) return null;
  const here = `/concursos/${edition}${token ? `?jurado=${encodeURIComponent(token)}` : ''}`;
  return <section className="contest-panel" aria-labelledby="jury-invitation-title">
    <h2 id="jury-invitation-title">Invitación al jurado</h2>
    {!status && <>
      <p>Te invitamos a ser jurado de la Batalla de Bandas de TDF Records. El jurado escucha a las bandas finalistas y califica
        cada una de 0 a 100 entre el inicio de la competencia de fans y el día anterior al anuncio. Tu nombre y tu foto se publican como jurado.</p>
      <p>Hay {jury?.size ?? 7} cupos. Los ocupan, en orden, las primeras personas que aceptan y completan su perfil de artista con foto.
        Quienes lleguen después quedan como suplentes.</p>
      {!signedIn ? <Link className="contest-primary" to={`/login?redirect=${encodeURIComponent(here)}`}>Iniciar sesión o crear cuenta para aceptar</Link>
        : <>
          <button disabled={busy} onClick={() => void act('jury-accept', { token }, 'Aceptaste la invitación.')}>Acepto ser jurado</button>{' '}
          <button disabled={busy} onClick={() => void act('jury-decline', { token }, 'Gracias por avisarnos.')}>No puedo esta vez</button>
        </>}
    </>}
    {status && (status.withdrawn ? <p>Dejaste el jurado de esta edición. Gracias.</p>
      : status.seated ? <>
        <p><strong>Formas parte del jurado.</strong> Te avisaremos cuando las bandas finalistas estén listas para calificar.</p>
        <details><summary>Dejar el jurado</summary><p>Solo es posible antes de la primera nota. Tu cupo pasa a la siguiente persona.</p>
          <button disabled={busy} onClick={() => void act('jury-leave', {}, 'Dejaste el jurado.')}>Confirmar</button></details>
      </>
      : !status.ready ? <p>Aceptaste la invitación. Para ocupar un cupo, <Link to="/artista/crear">crea tu perfil de artista</Link> o, si ya lo tienes,
        {' '}<Link to="/mi-artista">agrega una foto</Link>. El orden de llegada cuenta desde que tu perfil tiene foto.</p>
      : <p>Los cupos están ocupados: eres suplente {status.waiting + 1}. Si alguien deja el jurado antes de calificar, entras en su lugar.</p>)}
  </section>;
}

const inviteState = (i: JuryInvite) => i.revokedAt ? 'Anulada' : i.withdrawnAt ? 'Dejó el jurado' : i.seated ? 'En el jurado'
  : i.readyAt ? 'Suplente' : i.acceptedAt ? 'Aceptó, falta la foto' : i.declinedAt ? 'No puede' : 'Enviada';

/** Staff create one personal link per invited person and follow each answer. */
export function InviteManager({ edition, jury, busy, perform, act }: { edition: string; jury: JuryDesk; busy: boolean; perform: Perform; act: Act }) {
  const [link, setLink] = useState<{ name: string; url: string }>();
  const invites = jury.invites ?? [];
  const url = (token: string) => `${window.location.origin}/concursos/${edition}?jurado=${encodeURIComponent(token)}`;
  function invite(event: FormEvent<HTMLFormElement>) {
    event.preventDefault();
    const form = event.currentTarget; const data = new FormData(form);
    const name = textField(data, 'name');
    void perform(async () => {
      const r = await contests.act(edition, 'jury-invite', { name, handle: textField(data, 'handle') });
      if (r.token) setLink({ name, url: url(r.token) });
      form.reset();
    }, `Invitación creada para ${name}.`);
  }
  const renew = (i: JuryInvite) => void perform(async () => {
    const r = await contests.act(edition, 'jury-invite-renew', { invite: i.id });
    if (r.token) setLink({ name: i.name, url: url(r.token) });
  }, `Nuevo enlace para ${i.name}.`);
  const seated = invites.filter(i => i.seated).length;
  return <details>
    <summary>Invitaciones al jurado ({seated} de {jury.size} cupos por invitación, {invites.length} enviadas)</summary>
    <form onSubmit={invite}>
      <label>Nombre<input name="name" minLength={2} maxLength={160} required /></label>
      <label>Instagram<input name="handle" placeholder="@usuario" maxLength={31} required /></label>
      <button disabled={busy}>Crear enlace personal</button>
    </form>
    {link && <p role="status">Enlace para {link.name} (se muestra una sola vez): <code>{link.url}</code></p>}
    <table className="contest-board">
      <thead><tr><th scope="col">Persona</th><th scope="col">Estado</th><th scope="col">Cuenta</th><th scope="col">Acción</th></tr></thead>
      <tbody>{invites.map(i => <tr key={i.id}>
        <td>{i.name} (@{i.handle})</td><td>{inviteState(i)}</td><td>{i.acceptedName ?? '—'}</td>
        <td>{!i.acceptedBy && <button disabled={busy} onClick={() => renew(i)}>Nuevo enlace</button>}{' '}
          {!i.revokedAt && <button disabled={busy} onClick={() => void act('jury-revoke', { invite: i.id }, `Anulaste la invitación de ${i.name}.`)}>Anular</button>}</td>
      </tr>)}</tbody>
    </table>
  </details>;
}
