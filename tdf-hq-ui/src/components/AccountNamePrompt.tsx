import { useState, type FormEvent } from 'react';
import { Alert, AlertTitle, Box, Button, Stack, TextField } from '@mui/material';
import { useQueryClient } from '@tanstack/react-query';
import { useTranslation } from 'react-i18next';
import { Fans } from '../api/fans';
import { getAuthSessionEpoch } from '../auth/authEvents';
import { isSessionRemembered, useSession, type SessionUser } from '../session/SessionContext';
import type { FanProfileDTO } from '../api/types';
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
  const { session } = useSession();
  if (!session || !needsAccountName(session.displayName, session.roles)) return null;
  // Keyed by account so a typed name or a dismissal never carries over to another one.
  return <NamePrompt key={session.partyId ?? 'unknown'} session={session} />;
}

function NamePrompt({ session }: { session: SessionUser }) {
  const { t } = useTranslation();
  const { login } = useSession();
  const queryClient = useQueryClient();
  const [name, setName] = useState('');
  const [saving, setSaving] = useState(false);
  const [failed, setFailed] = useState(false);
  const [dismissed, setDismissed] = useState(() => readDismissed(session.partyId));

  if (dismissed) return null;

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
      // Each request uses whoever is signed in when it is sent, so stop if the
      // session changed while the profile was loading.
      const epoch = getAuthSessionEpoch();
      const current = await Fans.getProfile();
      if (epoch !== getAuthSessionEpoch()) throw new Error('The session changed before saving the name.');
      await Fans.updateProfile({
        fpuDisplayName: trimmed,
        fpuAvatarUrl: current.fpAvatarUrl ?? null,
        fpuFavoriteGenreIds: current.fpFavoriteGenreIds ?? [],
        fpuBio: current.fpBio ?? null,
        fpuCity: current.fpCity ?? null,
      });
      // An open profile editor must not keep, and later save, the old name.
      const profileKey = ['fan-profile', session.partyId];
      queryClient.setQueryData<FanProfileDTO>(profileKey, (cached) => cached && { ...cached, fpDisplayName: trimmed });
      void queryClient.invalidateQueries({ queryKey: profileKey });
      login(
        { ...session, displayName: trimmed },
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
        <Stack component="form" onSubmit={(event: FormEvent) => { void save(event); }} direction={{ xs: 'column', sm: 'row' }} spacing={1.5} sx={{ mt: 1.5 }} alignItems={{ sm: 'flex-start' }}>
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
