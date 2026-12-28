import i18n from '../i18n';
import { AuthRequestError, authErrorMessage } from './authErrorMessage';

describe('auth failure presentation', () => {
  it.each(['es', 'en'])('translates stable transport/status codes in %s', async locale => {
    await i18n.changeLanguage(locale);
    const expected = locale === 'en'
      ? ['Could not connect', 'took too long', 'Incorrect username', 'service is starting', 'has expired. Request a new link']
      : ['No se pudo conectar', 'tardó demasiado', 'Credenciales inválidas', 'Estamos activando el servicio', 'ya venció. Solicita uno nuevo'];
    for (const [index, code] of (['network', 'timeout', 'credentials', 'starting', 'reset-token'] as const).entries()) {
      expect(authErrorMessage(new AuthRequestError(code, 'raw API sentinel'), i18n.t, 'authEntry.loginError')).toContain(expected[index]);
    }
    expect(authErrorMessage(undefined, i18n.t, 'authEntry.loginError')).toBe(i18n.t('authEntry.loginError'));
  });
  it.each(['es', 'en'])('explains an email that already has an account in %s', async locale => {
    await i18n.changeLanguage(locale);
    const message = authErrorMessage(new AuthRequestError('response', 'Account already exists for this email'), i18n.t, 'authEntry.signupError');
    expect(message).toContain(locale === 'en' ? 'An account with this email already exists' : 'Ya existe una cuenta con este correo');
    expect(message).not.toBe('Account already exists for this email');
  });
  it('preserves actionable provider details outside the known transport codes', () => {
    expect(authErrorMessage(new AuthRequestError('response', 'Reviewed provider detail'), i18n.t, 'authEntry.loginError')).toBe('Reviewed provider detail');
  });
});
