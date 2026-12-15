import { recoveryEmailLocale } from '../i18n';

type RecoveryLocale = NonNullable<ReturnType<typeof recoveryEmailLocale>>;

const orderLocaleKey = (id: string | number) => `tdf-booking-recovery-locale:${id}`;

export function bookingRecoveryLocale(path: string, state: unknown): RecoveryLocale | null {
  if (path === '/reservar') {
    return state && typeof state === 'object' && 'recoveryLocale' in state
      ? recoveryEmailLocale(state.recoveryLocale) : null;
  }
  const order = /^\/reservas\/orden\/([1-9]\d*)\/?$/.exec(path);
  const id = order?.[1];
  if (!id) return null;
  try {
    return recoveryEmailLocale(window.sessionStorage.getItem(orderLocaleKey(id)));
  } catch {
    return null;
  }
}

// The provider can return in a new history entry without React Router state.
export function rememberBookingRecoveryLocale(id: number, locale: RecoveryLocale): void {
  try {
    window.sessionStorage.setItem(orderLocaleKey(id), locale);
  } catch {
    // Tracking can still use the current browser or account locale.
  }
}
