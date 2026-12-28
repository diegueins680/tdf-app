import { ApiError } from '../../api/client';
import { incentiveErrorCode } from '../../api/eventIncentive';
import {
  incentiveAcceptedOutcome,
  incentiveActionCount,
  incentiveActionLabel,
  incentiveEmailError,
  incentiveRejectedOutcome,
  incentiveScannerWording,
  incentiveTotals,
  incentiveWindowLabel,
} from './eventIncentive.logic';

const campaign = {
  incentiveText: 'un trago gratis',
  startsAt: '2026-12-22T05:00:00Z',
  validFrom: '2026-12-27T00:00:00Z',
  validUntil: '2026-12-27T07:00:00Z',
  accountAction: true,
  followAction: true,
  momentAction: true,
  followPartyId: 9,
  followName: 'Blue Records',
};

describe('event incentive wording', () => {
  it('names each action, with the party to follow', () => {
    expect(incentiveActionLabel('account', campaign)).toBe('Crea tu cuenta en TDF');
    expect(incentiveActionLabel('follow', campaign)).toBe('Sigue a Blue Records');
    expect(incentiveActionLabel('follow', { followName: null })).toBe('Sigue al organizador');
    expect(incentiveActionLabel('moment', campaign)).toBe('Comparte un momento del evento');
  });

  it('counts the enabled actions', () => {
    expect(incentiveActionCount(campaign)).toBe(3);
    expect(incentiveActionCount({ ...campaign, momentAction: false })).toBe(2);
  });

  it('writes the redemption window in the time zone of the event', () => {
    expect(incentiveWindowLabel(campaign, 'America/Guayaquil')).toBe('26 de diciembre, 19:00 a 02:00');
    expect(incentiveWindowLabel({ validFrom: 'x', validUntil: 'y' })).toBeNull();
  });

  it('reads the refusal code wherever the server message carries it', () => {
    expect(incentiveErrorCode('incentive_voucher_used: This voucher was already redeemed')).toBe('incentive_voucher_used');
    expect(incentiveErrorCode('Conflict')).toBeNull();
  });

  it('tells the bar why a voucher was refused', () => {
    const refused = (code: string, status = 409) => incentiveRejectedOutcome('TDFV-1', new ApiError(`${code}: x`, status));
    expect(refused('incentive_voucher_used')).toMatchObject({ severity: 'warning', title: 'Este voucher ya fue canjeado' });
    expect(refused('incentive_voucher_expired').title).toBe('Voucher vencido');
    expect(refused('incentive_voucher_early').title).toBe('El voucher todavía no es válido');
    expect(refused('incentive_voucher_unknown', 404).title).toBe('Voucher no válido para este evento');
    expect(incentiveRejectedOutcome('TDFV-1', new Error('network')).title).toBe('No se pudo canjear el voucher');
  });

  it('tells the bar what to hand over and to whom', () => {
    expect(incentiveAcceptedOutcome('TDFV-1', ' Ana ', 'un trago gratis'))
      .toEqual({ severity: 'success', title: 'Voucher válido: entrega un trago gratis', detail: 'Ana · TDFV-1' });
    const wording = incentiveScannerWording('un trago gratis');
    expect(wording.accepted('TDFV-1', null).title).toBe('Voucher válido: entrega un trago gratis');
    expect(wording.unreadable().title).toBe('Este QR no es un voucher');
    expect(wording.pending('TDFV-1').detail).toBe('TDFV-1');
  });

  it('explains a refused email code', () => {
    expect(incentiveEmailError(new ApiError('incentive_code_wrong: no', 409))).toMatch(/no es correcto/);
    expect(incentiveEmailError(new ApiError('incentive_email_wait: no', 429))).toMatch(/Espera un minuto/);
    expect(incentiveEmailError(new Error('x'))).toMatch(/No pudimos confirmar/);
  });

  it('adds up issued and redeemed vouchers', () => {
    expect(incentiveTotals({ actions: [
      { action: 'account', issued: 4, redeemed: 1 },
      { action: 'follow', issued: 2, redeemed: 2 },
    ] })).toEqual({ issued: 6, redeemed: 3 });
  });
});
