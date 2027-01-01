import type { IncentiveCampaign, IncentiveSummary } from '../../api/eventIncentive';
import { incentiveErrorCode } from '../../api/eventIncentive';
import { formatInEventTimeZone } from '../../utils/dateTime';
import type { ScanOutcome } from './ticketCheckInScan';
import type { ScannerWording } from './TicketCheckInScanner';

const DEFAULT_ZONE = 'America/Guayaquil';

/** What the visitor does to earn the voucher of one action. */
export function incentiveActionLabel(action: string, campaign: Pick<IncentiveCampaign, 'followName'>): string {
  if (action === 'account') return 'Crea tu cuenta en TDF';
  if (action === 'follow') {
    const name = campaign.followName?.trim();
    return name ? `Sigue a ${name}` : 'Sigue al organizador';
  }
  if (action === 'moment') return 'Comparte un momento del evento';
  return action;
}

/** "26 de diciembre, 19:00 a 02:00" in the event's time zone. */
export function incentiveWindowLabel(campaign: Pick<IncentiveCampaign, 'validFrom' | 'validUntil'>, timeZone?: string | null): string | null {
  const from = new Date(campaign.validFrom);
  const until = new Date(campaign.validUntil);
  if (Number.isNaN(from.getTime()) || Number.isNaN(until.getTime())) return null;
  const zone = timeZone ?? DEFAULT_ZONE;
  const day = formatInEventTimeZone(from, 'es-EC', zone, { day: 'numeric', month: 'long' });
  const clock = (value: Date) => formatInEventTimeZone(value, 'es-EC', zone, { hour: '2-digit', minute: '2-digit', hour12: false });
  return `${day}, ${clock(from)} a ${clock(until)}`;
}

/** Number of enabled actions, for "hasta N". */
export function incentiveActionCount(campaign: Pick<IncentiveCampaign, 'accountAction' | 'followAction' | 'momentAction'>): number {
  return Number(campaign.accountAction) + Number(campaign.followAction) + Number(campaign.momentAction);
}

const messageOf = (err: unknown): string => (err instanceof Error ? err.message : '');

/** Spanish message for a refused email code request or confirmation. */
export function incentiveEmailError(err: unknown): string {
  switch (incentiveErrorCode(messageOf(err))) {
    case 'incentive_email_wait': return 'Ya te enviamos un código. Espera un minuto antes de pedir otro.';
    case 'incentive_email_missing': return 'Tu cuenta no tiene un correo. Agrégalo en tu perfil y vuelve a intentarlo.';
    case 'incentive_email_verified': return 'Tu correo ya está confirmado. Recarga la página.';
    case 'incentive_email_unavailable':
    case 'incentive_email_failed': return 'No pudimos enviar el correo. Inténtalo de nuevo en un momento.';
    case 'incentive_code_wrong': return 'Ese código no es correcto. Revisa el correo e inténtalo de nuevo.';
    case 'incentive_code_expired': return 'El código venció. Pide uno nuevo.';
    default: return 'No pudimos confirmar tu correo. Inténtalo de nuevo.';
  }
}

/** The result of a refused redemption, as the bar reads it. */
export function incentiveRejectedOutcome(code: string, err: unknown): ScanOutcome {
  switch (incentiveErrorCode(messageOf(err))) {
    case 'incentive_voucher_used': return { severity: 'warning', title: 'Este voucher ya fue canjeado', detail: code };
    case 'incentive_voucher_expired': return { severity: 'error', title: 'Voucher vencido', detail: code };
    case 'incentive_voucher_early': return { severity: 'error', title: 'El voucher todavía no es válido', detail: code };
    case 'incentive_voucher_unknown': return { severity: 'error', title: 'Voucher no válido para este evento', detail: code };
    default: return {
      severity: 'error',
      title: 'No se pudo canjear el voucher',
      detail: 'Intenta de nuevo o escribe el código.',
    };
  }
}

export function incentiveAcceptedOutcome(code: string, holderName?: string | null, incentiveText?: string): ScanOutcome {
  const holder = holderName?.trim();
  const what = incentiveText?.trim();
  return {
    severity: 'success',
    title: what ? `Voucher válido: entrega ${what}` : 'Voucher válido: canje registrado',
    detail: holder ? `${holder} · ${code}` : code,
  };
}

export const incentiveScannerWording = (incentiveText: string): ScannerWording => ({
  title: 'Escanear vouchers',
  hint: 'Apunta la cámara al QR del voucher. Se canjea solo y puedes seguir con el siguiente.',
  counter: 'Vouchers canjeados en esta sesión',
  pending: (code) => ({ severity: 'info', title: 'Verificando voucher…', detail: code }),
  accepted: (code, holderName) => incentiveAcceptedOutcome(code, holderName, incentiveText),
  rejected: incentiveRejectedOutcome,
  unreadable: () => ({ severity: 'error', title: 'Este QR no es un voucher', detail: 'Escanea el QR del voucher o escribe el código.' }),
});

/** Issued and redeemed across every action. */
export function incentiveTotals(summary: IncentiveSummary): { issued: number; redeemed: number } {
  return summary.actions.reduce(
    (total, row) => ({ issued: total.issued + row.issued, redeemed: total.redeemed + row.redeemed }),
    { issued: 0, redeemed: 0 },
  );
}
