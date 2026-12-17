// PROFILE-PHOTO-001: ask named fans and customers without a profile photo to
// add one. "Ahora no" waits a week before asking again on this browser.
import { useState } from 'react';
import { Avatar, Badge, Box, Button, Paper, Snackbar, Stack, Typography } from '@mui/material';
import PhotoCameraIcon from '@mui/icons-material/PhotoCamera';
import { useQuery, useQueryClient } from '@tanstack/react-query';
import { useTranslation } from 'react-i18next';
import { Fans } from '../../api/fans';
import type { FanProfileDTO } from '../../api/types';
import ProfilePhotoDialog from './ProfilePhotoDialog';
import {
  canSaveFanProfile,
  isProfilePhotoPromptSnoozed,
  needsProfilePhoto,
  snoozeProfilePhotoPrompt,
} from './profilePhoto';
import { useSession, type SessionUser } from '../../session/SessionContext';

// The endpoint is missing until the backend is released; stop asking until reload.
let unavailable = false;

export function resetAccountPhotoPromptForTests() {
  unavailable = false;
}

export default function AccountPhotoPrompt() {
  const { session } = useSession();
  if (!session?.partyId || !canSaveFanProfile(session.roles)) return null;
  // Keyed by account so a dismissal or an open dialog never carries over.
  return <PhotoPrompt key={session.partyId} session={session} partyId={session.partyId} />;
}

function initialsOf(name: string): string {
  const words = name.trim().split(/\s+/).filter(Boolean);
  return words.slice(0, 2).map((word) => Array.from(word)[0]?.toUpperCase() ?? '').join('') || '?';
}

function PhotoPrompt({ session, partyId }: { session: SessionUser; partyId: number }) {
  const { t } = useTranslation();
  const queryClient = useQueryClient();
  const [snoozed, setSnoozed] = useState(() => isProfilePhotoPromptSnoozed(partyId));
  const [dialogOpen, setDialogOpen] = useState(false);
  const [saved, setSaved] = useState(false);
  const [hidden, setHidden] = useState(unavailable);
  const profileQuery = useQuery({
    queryKey: ['fan-profile', partyId],
    queryFn: Fans.getProfile,
    enabled: !snoozed && !hidden,
    staleTime: 5 * 60 * 1000,
  });
  const profile = profileQuery.data;
  const asks = !snoozed && !hidden && profileQuery.isSuccess && profile?.fpArtistId === partyId
    && needsProfilePhoto(session.displayName, session.roles, profile.fpAvatarUrl);

  const later = () => {
    snoozeProfilePhotoPrompt(partyId);
    setSnoozed(true);
  };
  const onSaved = (next: FanProfileDTO) => {
    queryClient.setQueryData(['fan-profile', partyId], next);
    void queryClient.invalidateQueries({ queryKey: ['fan-profile', partyId] });
    setDialogOpen(false);
    setSaved(true);
  };
  const onUnavailable = () => {
    unavailable = true;
    setHidden(true);
  };

  return (
    <>
      {asks && (
        <Paper
          component="section"
          aria-labelledby="profile-photo-prompt-title"
          variant="outlined"
          sx={{
            mb: 2, p: { xs: 2, sm: 2.5 }, borderRadius: 3,
            background: (theme) => `linear-gradient(135deg, ${theme.palette.action.hover}, transparent 70%)`,
          }}
        >
          <Stack direction={{ xs: 'column', sm: 'row' }} spacing={{ xs: 2, sm: 2.5 }} alignItems={{ xs: 'flex-start', sm: 'center' }}>
            <Badge
              overlap="circular"
              anchorOrigin={{ vertical: 'bottom', horizontal: 'right' }}
              badgeContent={(
                <Box sx={{ width: 26, height: 26, borderRadius: '50%', display: 'grid', placeItems: 'center', bgcolor: 'primary.main', color: 'primary.contrastText', border: 2, borderColor: 'background.paper' }}>
                  <PhotoCameraIcon sx={{ fontSize: 14 }} />
                </Box>
              )}
            >
              <Avatar aria-hidden sx={{ width: 56, height: 56, borderRadius: '50%', fontSize: 20, fontWeight: 700, border: '2px dashed', borderColor: 'divider', bgcolor: 'background.default', color: 'text.secondary' }}>
                {initialsOf(session.displayName)}
              </Avatar>
            </Badge>
            <Box sx={{ flex: 1, minWidth: 0 }}>
              <Typography id="profile-photo-prompt-title" variant="subtitle1" fontWeight={700}>
                {t('authEntry.photoPromptTitle')}
              </Typography>
              <Typography variant="body2" color="text.secondary">
                {t('authEntry.photoPromptBody')}
              </Typography>
            </Box>
            <Stack direction="row" spacing={1} sx={{ flexShrink: 0, alignSelf: { xs: 'stretch', sm: 'center' } }}>
              <Button variant="contained" onClick={() => setDialogOpen(true)} sx={{ minHeight: 44, flex: { xs: 1, sm: 'none' } }}>
                {t('authEntry.photoPromptAdd')}
              </Button>
              <Button onClick={later} sx={{ minHeight: 44 }}>
                {t('authEntry.photoPromptLater')}
              </Button>
            </Stack>
          </Stack>
        </Paper>
      )}
      <ProfilePhotoDialog
        open={dialogOpen}
        onClose={() => setDialogOpen(false)}
        onSaved={onSaved}
        onUnavailable={onUnavailable}
      />
      <Snackbar
        open={saved}
        autoHideDuration={5000}
        onClose={() => setSaved(false)}
        message={t('authEntry.photoSaved')}
        anchorOrigin={{ vertical: 'bottom', horizontal: 'center' }}
      />
    </>
  );
}
