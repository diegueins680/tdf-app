import { useState, type FormEvent } from 'react';
import { Alert, AlertTitle, Box, Button, Stack, TextField } from '@mui/material';
import { useTranslation } from 'react-i18next';
import { Fans } from '../api/fans';
import { isSessionRemembered, useSession } from '../session/SessionContext';
import { ACCOUNT_PLACEHOLDER_NAME } from '../utils/signupFields';

const DISMISS_KEY = 'tdf-hq-ui/account-name-prompt-dismissed';
const MAX_NAME_CHARS = 160;

export function needsAccountName(displayName: string | null | undefined, roles: readonly string[]): boolean {
  // The fan profile route that stores the name accepts Fan and Customer.
  const canSave = roles.some((role) => {
    const normalized = role.trim().toLowerCase();
    return normalized === 'fan' || normalized === 'customer';
  });
  return canSave && (displayName ?? '').trim() === ACCOUNT_PLACEHOLDER_NAME;
}

function readDismissed(partyId: number | undefined): boolean {
  try {
    return window.sessionStorage.getItem(DISMISS_KEY) === String(partyId ?? '');
  } catch {
    return false;
  }
}

/**
 * Signup asks only for email and password, so new accounts are named
 * "Cuenta TDF". Ask the owner for a real name; "Ahora no" hides the prompt
 * for this browser session only.
 */
export default function AccountNamePrompt() {
  const { t } = useTranslation();
  const { session, login } = useSession();
  const [name, setName] = useState('');
  const [saving, setSaving] = useState(false);
  const [failed, setFailed] = useState(false);
  const [dismissed, setDismissed] = useState(() => readDismissed(session?.partyId));

  if (!session || dismissed || !needsAccountName(session.displayName, session.roles)) return null;

  const trimmed = name.trim();
  const valid = trimmed.length > 0 && trimmed.length <= MAX_NAME_CHARS && trimmed !== ACCOUNT_PLACEHOLDER_NAME;

  const dismiss = () => {
    try {
      window.sessionStorage.setItem(DISMISS_KEY, String(session.partyId ?? ''));
    } catch {
      // ignore: the prompt simply hides for this page view
    }
    setDismissed(true);
  };

  const save = async (event: FormEvent) => {
    event.preventDefault();
    if (!valid || saving) return;
    setSaving(true);
    setFailed(false);
    try {
      // PUT replaces the whole fan profile: keep what the person already saved.
      const current = await Fans.getProfile();
      const saved = await Fans.updateProfile({
        fpuDisplayName: trimmed,
        fpuAvatarUrl: current.fpAvatarUrl ?? null,
        fpuFavoriteGenreIds: current.fpFavoriteGenreIds ?? [],
        fpuBio: current.fpBio ?? null,
        fpuCity: current.fpCity ?? null,
      });
      login(
        { ...session, displayName: saved.fpDisplayName?.trim() || trimmed },
        { refreshExistingSession: true, remember: isSessionRemembered() },
      );
    } catch {
      setFailed(true);
    } finally {
      setSaving(false);
    }
  };

  return (
    <Box sx={{ maxWidth: 760, mx: 'auto', mb: 2 }}>
      <Alert severity="info" icon={false} role="region" aria-label={t('authEntry.namePromptTitle')}>
        <AlertTitle>{t('authEntry.namePromptTitle')}</AlertTitle>
        {t('authEntry.namePromptBody')}
        <Stack component="form" onSubmit={save} direction={{ xs: 'column', sm: 'row' }} spacing={1.5} sx={{ mt: 1.5 }} alignItems={{ sm: 'flex-start' }}>
          <TextField
            size="small"
            label={t('authEntry.namePromptLabel')}
            value={name}
            onChange={(event) => setName(event.target.value)}
            inputProps={{ maxLength: MAX_NAME_CHARS, autoComplete: 'name' }}
            error={failed}
            helperText={failed ? t('authEntry.namePromptError') : undefined}
            sx={{ flex: 1, bgcolor: 'background.paper' }}
          />
          <Button type="submit" variant="contained" disabled={!valid || saving} sx={{ minHeight: 40 }}>
            {t('authEntry.namePromptSave')}
          </Button>
          <Button type="button" onClick={dismiss} sx={{ minHeight: 40 }}>
            {t('authEntry.namePromptLater')}
          </Button>
        </Stack>
      </Alert>
    </Box>
  );
}
