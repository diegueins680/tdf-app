import { useEffect, useRef, useState, type ChangeEvent } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Box, Button, CircularProgress, IconButton, Stack, Typography } from '@mui/material';
import AddPhotoAlternateIcon from '@mui/icons-material/AddPhotoAlternate';
import DeleteOutlineIcon from '@mui/icons-material/DeleteOutline';
import {
  ARTIST_PHOTO_ACCEPT,
  ARTIST_PHOTO_MAX_COUNT,
  ArtistPhotos,
  artistPhotoFileProblem,
} from '../api/artistPhotos';

interface ArtistProfilePhotosEditorProps {
  /** The signed-in artist. Mount the editor with this as its key so a session change starts clean. */
  ownerId: number;
}

interface UploadProgress {
  done: number;
  total: number;
}

const errorText = (error: unknown, fallback: string): string =>
  error instanceof Error && error.message.trim() ? error.message : fallback;

/**
 * "Fotos del perfil": the artist adds and removes the photos of the public
 * profile gallery (ART-PROFILE-PHOTOS-001). Files upload one at a time, so a
 * failure names its file and the rest still upload.
 */
export default function ArtistProfilePhotosEditor({ ownerId }: ArtistProfilePhotosEditorProps) {
  const queryClient = useQueryClient();
  const inputRef = useRef<HTMLInputElement>(null);
  const mounted = useRef(true);
  const [progress, setProgress] = useState<UploadProgress | null>(null);
  const [problems, setProblems] = useState<string[]>([]);
  useEffect(() => {
    mounted.current = true;
    return () => {
      mounted.current = false;
    };
  }, []);

  const queryKey = ['my-artist-photos', ownerId];
  const photosQuery = useQuery({ queryKey, queryFn: ArtistPhotos.listMine });
  const photos = photosQuery.data ?? [];
  const refresh = async () => {
    await queryClient.invalidateQueries({ queryKey });
    await queryClient.invalidateQueries({ queryKey: ['artist-photos', ownerId] });
  };
  const removal = useMutation({
    mutationFn: (photoId: number) => ArtistPhotos.remove(photoId),
    onSuccess: refresh,
    onError: (error) => setProblems([errorText(error, 'No se pudo eliminar la foto.')]),
  });

  const uploadFiles = async (event: ChangeEvent<HTMLInputElement>) => {
    const files = Array.from(event.target.files ?? []);
    event.target.value = '';
    if (files.length === 0) return;
    const failed: string[] = [];
    setProblems([]);
    setProgress({ done: 0, total: files.length });
    for (const [index, file] of files.entries()) {
      // A session change unmounts the editor; the rest must not reach another account.
      if (!mounted.current) return;
      const problem = artistPhotoFileProblem(file);
      if (problem) {
        failed.push(`${file.name}: ${problem}`);
      } else {
        try {
          await ArtistPhotos.upload(file);
        } catch (error) {
          failed.push(`${file.name}: ${errorText(error, 'No se pudo subir la foto.')}`);
        }
      }
      if (mounted.current) setProgress({ done: index + 1, total: files.length });
    }
    if (!mounted.current) return;
    setProgress(null);
    setProblems(failed);
    await refresh();
  };

  const busy = progress !== null;
  const full = photos.length >= ARTIST_PHOTO_MAX_COUNT;
  return (
    <Stack spacing={1} component="section" aria-label="Fotos del perfil">
      <Typography variant="body2" fontWeight={700}>
        Fotos del perfil
      </Typography>
      <Typography variant="caption" color="text.secondary">
        Aparecen en tu perfil público. JPG, PNG o WebP de hasta 10 MB · {photos.length} de {ARTIST_PHOTO_MAX_COUNT}.
      </Typography>
      {photosQuery.isError && (
        <Alert severity="warning">No pudimos cargar tus fotos. Recarga la página para intentarlo de nuevo.</Alert>
      )}
      {photos.length > 0 && (
        <Box
          component="ul"
          sx={{
            display: 'grid',
            gap: 1,
            gridTemplateColumns: { xs: 'repeat(3, 1fr)', sm: 'repeat(5, 1fr)' },
            listStyle: 'none',
            m: 0,
            p: 0,
          }}
        >
          {photos.map((photo, index) => (
            <Box component="li" key={photo.appPhotoId} sx={{ position: 'relative' }}>
              <Box
                component="img"
                src={photo.appPublicUrl}
                alt={`Foto ${index + 1} del perfil`}
                loading="lazy"
                sx={{ display: 'block', width: '100%', aspectRatio: '1 / 1', objectFit: 'cover', borderRadius: 1.5 }}
              />
              <IconButton
                size="small"
                aria-label={`Eliminar foto ${index + 1}`}
                disabled={busy || removal.isPending}
                onClick={() => removal.mutate(photo.appPhotoId)}
                sx={{ position: 'absolute', top: 4, right: 4, color: 'common.white', bgcolor: 'rgba(0,0,0,0.55)' }}
              >
                <DeleteOutlineIcon fontSize="small" />
              </IconButton>
            </Box>
          ))}
        </Box>
      )}
      <input
        ref={inputRef}
        type="file"
        hidden
        multiple
        accept={ARTIST_PHOTO_ACCEPT}
        aria-label="Elegir fotos del perfil"
        onChange={(event) => void uploadFiles(event)}
      />
      <Stack direction="row" spacing={1} alignItems="center">
        <Button
          variant="outlined"
          startIcon={busy ? <CircularProgress size={16} /> : <AddPhotoAlternateIcon />}
          disabled={busy || full}
          onClick={() => inputRef.current?.click()}
        >
          {busy ? `Subiendo ${progress.done} de ${progress.total}…` : 'Agregar fotos'}
        </Button>
        {full && (
          <Typography variant="caption" color="text.secondary">
            Llegaste al máximo; elimina una foto para agregar otra.
          </Typography>
        )}
      </Stack>
      {problems.length > 0 && (
        <Alert severity="error" onClose={() => setProblems([])}>
          {problems.map((problem) => (
            <Box key={problem}>{problem}</Box>
          ))}
        </Alert>
      )}
    </Stack>
  );
}
