import { useState, type Dispatch, type SetStateAction } from 'react';
import { Alert, Autocomplete, Avatar, Box, Button, IconButton, Stack, TextField } from '@mui/material';
import PhotoCameraIcon from '@mui/icons-material/PhotoCamera';
import type { FanProfileDTO, FanProfileUpdate } from '../../api/types';
import ProfilePhotoDialog from '../profilePhoto/ProfilePhotoDialog';
import { ProfileSectionCard } from './ProfileSectionCard';

export function FanProfileEditor({
  displayNameFallback,
  genreCatalogError,
  genreCatalogReady,
  genreOptions,
  profileDraft,
  profileReady,
  saving,
  setProfileDraft,
  onPhotoSaved,
  onSave,
}: {
  displayNameFallback?: string | null;
  genreCatalogError: boolean;
  genreCatalogReady: boolean;
  genreOptions: { id: string; name: string }[];
  profileDraft: FanProfileUpdate;
  profileReady: boolean;
  saving: boolean;
  setProfileDraft: Dispatch<SetStateAction<FanProfileUpdate>>;
  /** The photo is stored as soon as the dialog saves it (PROFILE-PHOTO-001). */
  onPhotoSaved: (profile: FanProfileDTO) => void;
  onSave: () => void;
}) {
  const [photoDialogOpen, setPhotoDialogOpen] = useState(false);
  const avatarUrl = profileDraft.fpuAvatarUrl?.trim() ?? '';
  const unavailableGenreIds = profileDraft.fpuFavoriteGenreIds.filter(
    (genreId) => !genreOptions.some((genre) => genre.id === genreId),
  );
  return (
    <ProfileSectionCard
      title="Tu perfil fan"
      description="Personaliza cómo te ve la comunidad cuando sigues a un artista."
      actions={
        <Button
          variant="contained"
          sx={{ alignSelf: 'flex-start' }}
          onClick={onSave}
          disabled={!profileReady || saving || !genreCatalogReady || unavailableGenreIds.length > 0}
        >
          {saving ? 'Guardando…' : 'Guardar perfil'}
        </Button>
      }
    >
      <Box component="fieldset" disabled={!profileReady} sx={{ border: 0, p: 0, m: 0, minWidth: 0 }}>
        <Stack direction={{ xs: 'column', md: 'row' }} spacing={3} alignItems="flex-start">
          <Stack spacing={1.5} alignItems="center" sx={{ minWidth: 140 }}>
            <Box sx={{ position: 'relative', width: 104, height: 104 }}>
              <Avatar
                src={avatarUrl || undefined}
                alt={profileDraft.fpuDisplayName ?? displayNameFallback ?? ''}
                sx={{ width: 104, height: 104 }}
              />
              <IconButton
                size="small"
                onClick={() => setPhotoDialogOpen(true)}
                sx={{
                  position: 'absolute',
                  bottom: -4,
                  right: -4,
                  bgcolor: 'primary.main',
                  color: 'primary.contrastText',
                  border: 2,
                  borderColor: 'background.paper',
                  boxShadow: 2,
                  '&:hover': { bgcolor: 'primary.dark' },
                }}
                aria-label={avatarUrl ? 'Cambiar foto de perfil' : 'Agregar foto de perfil'}
              >
                <PhotoCameraIcon fontSize="small" />
              </IconButton>
            </Box>
            <Stack direction="row" spacing={1}>
              <Button size="small" variant="contained" onClick={() => setPhotoDialogOpen(true)}>
                {avatarUrl ? 'Cambiar foto' : 'Agregar foto'}
              </Button>
              {avatarUrl && (
                <Button
                  size="small"
                  variant="text"
                  onClick={() => setProfileDraft((prev) => ({ ...prev, fpuAvatarUrl: '' }))}
                >
                  Quitar
                </Button>
              )}
            </Stack>
            <ProfilePhotoDialog
              open={photoDialogOpen}
              onClose={() => setPhotoDialogOpen(false)}
              onSaved={(profile) => {
                setPhotoDialogOpen(false);
                onPhotoSaved(profile);
              }}
            />
          </Stack>
          <Stack flex={1} spacing={2}>
            <Stack direction={{ xs: 'column', md: 'row' }} spacing={2}>
              <TextField
                label="Nombre público"
                value={profileDraft.fpuDisplayName ?? ''}
                onChange={(event) => setProfileDraft((prev) => ({ ...prev, fpuDisplayName: event.target.value }))}
                fullWidth
              />
              <TextField
                label="Ciudad"
                value={profileDraft.fpuCity ?? ''}
                onChange={(event) => setProfileDraft((prev) => ({ ...prev, fpuCity: event.target.value }))}
                fullWidth
              />
            </Stack>
            <Stack direction={{ xs: 'column', md: 'row' }} spacing={2}>
              <Autocomplete
                multiple
                disabled={!genreCatalogReady}
                options={genreOptions}
                value={genreOptions.filter((genre) => profileDraft.fpuFavoriteGenreIds.includes(genre.id))}
                getOptionLabel={(genre) => genre.name}
                isOptionEqualToValue={(option, value) => option.id === value.id}
                onChange={(_event, selected) => setProfileDraft((prev) => ({
                  ...prev,
                  fpuFavoriteGenreIds: selected.map((genre) => genre.id),
                }))}
                renderInput={(params) => (
                  <TextField
                    {...params}
                    label="Géneros favoritos"
                    helperText="Selecciona valores del catálogo publicado."
                  />
                )}
                fullWidth
              />
            </Stack>
            {genreCatalogError && (
              <Alert severity="error">
                No se pudo cargar el catálogo de géneros. Intenta nuevamente antes de guardar.
              </Alert>
            )}
            {unavailableGenreIds.length > 0 && genreCatalogReady && (
              <Alert severity="warning">
                Tu perfil referencia géneros inactivos o reemplazados. Sustitúyelos por valores vigentes.
              </Alert>
            )}
            <TextField
              label="Bio"
              multiline
              minRows={2}
              value={profileDraft.fpuBio ?? ''}
              onChange={(event) => setProfileDraft((prev) => ({ ...prev, fpuBio: event.target.value }))}
              fullWidth
            />
          </Stack>
        </Stack>
      </Box>
    </ProfileSectionCard>
  );
}
