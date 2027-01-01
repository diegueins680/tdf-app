import { useEffect, useMemo, useState, type FormEvent } from 'react';
import {
  Alert,
  Button,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  Divider,
  IconButton,
  InputAdornment,
  MenuItem,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import VisibilityIcon from '@mui/icons-material/Visibility';
import VisibilityOffIcon from '@mui/icons-material/VisibilityOff';
import { useQuery } from '@tanstack/react-query';
import { useTranslation } from 'react-i18next';
import { changePasswordRequest } from '../api/auth';
import { Catalogs } from '../api/catalogs';
import { friendlyErrorMessage, looksUserFacingSpanish, rawErrorMessage } from '../api/errorMessage';
import { useLocalePreferences } from '../contexts/LocalePreferencesContext';
import { hasCompleteTranslations } from '../i18n';
import { getActiveSession, isSessionRemembered, useSession } from '../session/SessionContext';
import { getLogoutRevision, ownsLogoutRevision } from '../auth/logoutIntent';
import { useThemeMode } from '../theme/AppThemeProvider';
import { AuthRequestError } from '../utils/authErrorMessage';

/** Same minimum the server enforces for a new password. */
export const ACCOUNT_PASSWORD_MIN_LENGTH = 8;

interface AccountDialogProps {
  open: boolean;
  onClose: () => void;
}

/** Account settings every signed-in person can reach from the avatar menu: language, appearance and password. */
export default function AccountDialog({ open, onClose }: AccountDialogProps) {
  const { session, login } = useSession();
  const { i18n } = useTranslation();
  const english = (i18n.resolvedLanguage ?? i18n.language ?? 'es').toLowerCase().startsWith('en');
  const preferences = useLocalePreferences();
  const { preferenceId: themePreferenceId, options: themeOptions, setModeById } = useThemeMode();

  const localesQuery = useQuery({
    queryKey: ['catalogs', 'account-locales', preferences.locale],
    queryFn: () => Catalogs.listPublicBatch(['locales'], { locale: preferences.locale, page: 1, pageSize: 500 }),
    enabled: open,
    staleTime: 5 * 60 * 1000,
  });
  const localeOptions = useMemo(
    () => (localesQuery.data?.catalogs.find((page) => page.catalog.code === 'locales')?.items ?? [])
      // Only languages whose translation bundle is complete, plus the saved one so it stays visible.
      .filter((option) => hasCompleteTranslations(option.code) || option.id === preferences.localeId),
    [localesQuery.data?.catalogs, preferences.localeId],
  );

  const [languageError, setLanguageError] = useState<string | null>(null);
  const [currentPassword, setCurrentPassword] = useState('');
  const [newPassword, setNewPassword] = useState('');
  const [showPasswords, setShowPasswords] = useState(false);
  const [passwordBusy, setPasswordBusy] = useState(false);
  const [passwordError, setPasswordError] = useState<string | null>(null);
  const [passwordSaved, setPasswordSaved] = useState(false);

  useEffect(() => {
    if (open) return;
    setCurrentPassword('');
    setNewPassword('');
    setShowPasswords(false);
    setPasswordError(null);
    setPasswordSaved(false);
    setLanguageError(null);
  }, [open]);

  if (!session) return null;

  const changeLanguage = async (localeId: string) => {
    setLanguageError(null);
    try {
      await preferences.savePreferences({
        localeId,
        currencyId: preferences.currencyId,
        timezone: preferences.timezone,
        countryId: preferences.countryId ?? null,
      });
    } catch (error) {
      setLanguageError(friendlyErrorMessage(error, english ? 'We could not save the language.' : 'No pudimos guardar el idioma.'));
    }
  };

  const newPasswordTooShort = newPassword !== '' && newPassword.length < ACCOUNT_PASSWORD_MIN_LENGTH;
  const canSubmitPassword = currentPassword !== '' && newPassword.length >= ACCOUNT_PASSWORD_MIN_LENGTH
    && newPassword !== currentPassword && !passwordBusy;

  const submitPassword = async (event: FormEvent) => {
    event.preventDefault();
    if (!canSubmitPassword) return;
    setPasswordBusy(true);
    setPasswordError(null);
    setPasswordSaved(false);
    // The answer may arrive after a sign-out or another sign-in (here or in another tab).
    const authRevision = getLogoutRevision();
    const remember = isSessionRemembered();
    try {
      const response = await changePasswordRequest({ username: session.username, currentPassword, newPassword });
      // Never bring an account back after that: adopt the new session only if this one is still current.
      if (!ownsLogoutRevision(authRevision) || getActiveSession()?.apiToken !== session.apiToken) return;
      // The server replaced this account's sessions; keep working with the one it just issued,
      // kept on the device or not exactly as the person chose when signing in.
      login({ ...session, ...(response.token ? { apiToken: response.token } : {}) }, { remember });
      setCurrentPassword('');
      setNewPassword('');
      setPasswordSaved(true);
    } catch (error) {
      const fallback = english
        ? 'We could not change the password. Try again.'
        : 'No pudimos cambiar la contraseña. Inténtalo de nuevo.';
      const authCode = error instanceof AuthRequestError ? error.code : null;
      if (authCode === 'credentials') {
        setPasswordError(english ? 'The current password is not correct.' : 'La contraseña actual no es correcta.');
      } else if (authCode === 'response') {
        // Server validation text is technical English; show it only when it already reads as Spanish copy.
        setPasswordError(looksUserFacingSpanish(rawErrorMessage(error)) ? rawErrorMessage(error) : fallback);
      } else {
        setPasswordError(friendlyErrorMessage(error, fallback));
      }
    } finally {
      setPasswordBusy(false);
    }
  };

  const toggleVisibility = (
    <InputAdornment position="end">
      <IconButton
        edge="end"
        onMouseDown={(event) => event.preventDefault()}
        onClick={() => setShowPasswords((current) => !current)}
        aria-label={showPasswords
          ? (english ? 'Hide passwords' : 'Ocultar contraseñas')
          : (english ? 'Show passwords' : 'Mostrar contraseñas')}
        sx={{ minWidth: 44, minHeight: 44 }}
      >
        {showPasswords ? <VisibilityOffIcon /> : <VisibilityIcon />}
      </IconButton>
    </InputAdornment>
  );

  return (
    <Dialog open={open} onClose={passwordBusy ? undefined : onClose} fullWidth maxWidth="sm" aria-labelledby="account-dialog-title">
      <DialogTitle id="account-dialog-title">{english ? 'My account' : 'Mi cuenta'}</DialogTitle>
      <DialogContent dividers>
        <Stack spacing={2.5}>
          <Stack spacing={0.25}>
            <Typography fontWeight={700}>{session.displayName}</Typography>
            <Typography variant="body2" color="text.secondary">{session.username}</Typography>
          </Stack>

          <Stack spacing={1.5}>
            <Typography variant="subtitle1" component="h3" fontWeight={700}>
              {english ? 'Language and appearance' : 'Idioma y apariencia'}
            </Typography>
            {languageError && <Alert severity="error">{languageError}</Alert>}
            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
              <TextField
                select
                fullWidth
                label={english ? 'Language' : 'Idioma'}
                value={localeOptions.some((option) => option.id === preferences.localeId) ? preferences.localeId : ''}
                onChange={(event) => { void changeLanguage(event.target.value); }}
                disabled={preferences.saving || localeOptions.length === 0}
                helperText={localesQuery.isError
                  ? (english ? 'Languages could not be loaded.' : 'No pudimos cargar los idiomas.')
                  : undefined}
              >
                {localeOptions.map((option) => (
                  <MenuItem key={option.id} value={option.id}>{option.name}</MenuItem>
                ))}
              </TextField>
              <TextField
                select
                fullWidth
                label={english ? 'Appearance' : 'Apariencia'}
                value={themePreferenceId}
                onChange={(event) => setModeById(event.target.value)}
              >
                {themeOptions.map((option) => (
                  <MenuItem key={option.id} value={option.id}>{option.label}</MenuItem>
                ))}
              </TextField>
            </Stack>
          </Stack>

          <Divider />

          <Stack spacing={1.5} component="form" onSubmit={(event: FormEvent) => { void submitPassword(event); }} noValidate>
            <Typography variant="subtitle1" component="h3" fontWeight={700}>
              {english ? 'Change password' : 'Cambiar contraseña'}
            </Typography>
            <Typography variant="body2" color="text.secondary">
              {english
                ? 'Changing it signs this account out on your other devices.'
                : 'Al cambiarla se cerrará la sesión de esta cuenta en tus otros dispositivos.'}
            </Typography>
            {passwordError && <Alert severity="error">{passwordError}</Alert>}
            {passwordSaved && (
              <Alert severity="success">
                {english ? 'Password updated.' : 'Contraseña actualizada.'}
              </Alert>
            )}
            <TextField
              label={english ? 'Current password' : 'Contraseña actual'}
              type={showPasswords ? 'text' : 'password'}
              autoComplete="current-password"
              value={currentPassword}
              onChange={(event) => setCurrentPassword(event.target.value)}
              required
              fullWidth
              InputProps={{ endAdornment: toggleVisibility }}
            />
            <TextField
              label={english ? 'New password' : 'Contraseña nueva'}
              type={showPasswords ? 'text' : 'password'}
              autoComplete="new-password"
              value={newPassword}
              onChange={(event) => setNewPassword(event.target.value)}
              required
              fullWidth
              error={newPasswordTooShort || (newPassword !== '' && newPassword === currentPassword)}
              helperText={newPassword !== '' && newPassword === currentPassword
                ? (english ? 'Choose a password different from the current one.' : 'Elige una contraseña distinta a la actual.')
                : (english
                  ? `At least ${ACCOUNT_PASSWORD_MIN_LENGTH} characters.`
                  : `Mínimo ${ACCOUNT_PASSWORD_MIN_LENGTH} caracteres.`)}
              inputProps={{ minLength: ACCOUNT_PASSWORD_MIN_LENGTH }}
            />
            <Button type="submit" variant="contained" disabled={!canSubmitPassword} sx={{ alignSelf: 'flex-start', minHeight: 44 }}>
              {passwordBusy
                ? (english ? 'Saving…' : 'Guardando…')
                : (english ? 'Change password' : 'Cambiar contraseña')}
            </Button>
          </Stack>
        </Stack>
      </DialogContent>
      <DialogActions>
        <Button onClick={onClose} disabled={passwordBusy}>{english ? 'Close' : 'Cerrar'}</Button>
      </DialogActions>
    </Dialog>
  );
}
