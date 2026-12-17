import { useEffect, useState } from 'react';
import { contests, type FanIdentity } from './contest';

// The studio number that receives the signed WhatsApp webhook.
const WHATSAPP_NUMBER = '593984755301';
export const whatsappCodeUrl = (code: string) =>
  `https://wa.me/${WHATSAPP_NUMBER}?text=${encodeURIComponent(`Mi código TDF-${code}`)}`;

interface Props { edition: string; identity?: FanIdentity | null; refresh: () => Promise<unknown> }

export default function FanIdentityPanel({ edition, identity, refresh }: Props) {
  const [busy, setBusy] = useState(false);
  const [problem, setProblem] = useState('');
  const waiting = !!identity?.code && !identity.whatsapp;
  // While a code is live, check every few seconds for the message to arrive.
  useEffect(() => {
    if (!waiting) return;
    const timer = window.setInterval(() => { void refresh(); }, 5000);
    return () => window.clearInterval(timer);
  }, [waiting, refresh]);
  if (!identity) return null;
  const ready = identity.google && identity.whatsapp;

  async function start() {
    if (busy) return;
    setBusy(true); setProblem('');
    try { await contests.act(edition, 'identity-start', {}); await refresh(); }
    catch (e) { setProblem(e instanceof Error ? e.message : 'No pudimos crear tu código. Intenta otra vez.'); }
    finally { setBusy(false); }
  }

  return <section className="contest-identity" aria-labelledby="fan-identity-title">
    <h2 id="fan-identity-title">{ready ? 'Tu apoyo cuenta' : 'Prepárate para apoyar'}</h2>
    <p>Para que tu apoyo sume en la competencia de fans necesitas dos pasos. Así cada persona cuenta una sola vez.</p>
    <ul className="contest-checklist">
      <li>{identity.google ? '✓ Cuenta de Google vinculada.'
        : 'Vincula tu cuenta de Google: cierra sesión y vuelve a entrar con el botón «Continuar con Google».'}</li>
      <li>{identity.whatsapp ? '✓ Número verificado por WhatsApp.' : 'Verifica tu número enviándonos un mensaje por WhatsApp.'}</li>
    </ul>
    {!identity.whatsapp && <>
      {identity.problem === 'phone-in-use' && <p role="alert">Ese número ya verificó otra cuenta. Verifica con tu propio número.</p>}
      {problem && <p role="alert">{problem}</p>}
      {waiting
        ? <><p>Envía este mensaje desde tu WhatsApp, sin cambiar el código: <strong>Mi código TDF-{identity.code}</strong></p>
          <a className="contest-primary" href={whatsappCodeUrl(identity.code!)} target="_blank" rel="noreferrer">Abrir WhatsApp</a>
          <p role="status" className="contest-note">Esperando tu mensaje. El código vence en 15 minutos.</p></>
        : <button disabled={busy} onClick={() => void start()}>{busy ? 'Preparando…' : 'Verificar mi número'}</button>}
      <p className="contest-note">TDF no te enviará mensajes por este paso ni verá tu número en tu perfil.</p>
    </>}
  </section>;
}
