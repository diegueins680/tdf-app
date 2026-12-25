import { useState } from 'react';
import { useQuery } from '@tanstack/react-query';
import { Box, ButtonBase, Dialog, DialogTitle, Divider, IconButton, Typography } from '@mui/material';
import CloseIcon from '@mui/icons-material/Close';
import { Fans } from '../api/fans';

interface ArtistPhotoGalleryProps {
  artistId: number;
  artistName: string;
}

// The dialog needs a name for assistive technology; the photo itself is the visible content.
const HIDDEN_TITLE_SX = {
  position: 'absolute', width: 1, height: 1, p: 0, m: -1, overflow: 'hidden', clip: 'rect(0 0 0 0)', whiteSpace: 'nowrap', border: 0,
} as const;

const isHttpUrl = (value: string): boolean => /^https?:\/\//i.test(value);

/**
 * Public photo gallery of an artist profile (ART-PROFILE-PHOTOS-001).
 * It renders nothing while loading, when the artist has no photos and when
 * the request fails: the gallery is an optional section of the profile.
 */
export default function ArtistPhotoGallery({ artistId, artistName }: ArtistPhotoGalleryProps) {
  const [openPhotoId, setOpenPhotoId] = useState<number | null>(null);
  const photosQuery = useQuery({
    queryKey: ['artist-photos', artistId],
    queryFn: () => Fans.getArtistPhotos(artistId),
    enabled: Number.isSafeInteger(artistId) && artistId > 0,
    retry: false,
  });
  const photos = (photosQuery.data ?? []).filter((photo) => isHttpUrl(photo.appPublicUrl));
  if (photosQuery.isError || photos.length === 0) return null;
  const openIndex = photos.findIndex((photo) => photo.appPhotoId === openPhotoId);
  const openPhoto = openIndex >= 0 ? photos[openIndex] : undefined;
  const label = (index: number) => `Foto ${index + 1} de ${photos.length} de ${artistName}`;

  return (
    <>
      <Divider />
      <Box component="section" aria-label={`Fotos de ${artistName}`}>
        <Typography component="h2" variant="h6" fontWeight={800} gutterBottom>
          Fotos
        </Typography>
        <Box
          component="ul"
          sx={{
            display: 'grid',
            gap: 1,
            gridTemplateColumns: { xs: 'repeat(2, 1fr)', sm: 'repeat(3, 1fr)', md: 'repeat(4, 1fr)' },
            listStyle: 'none',
            m: 0,
            p: 0,
          }}
        >
          {photos.map((photo, index) => (
            <Box component="li" key={photo.appPhotoId}>
              <ButtonBase
                onClick={() => setOpenPhotoId(photo.appPhotoId)}
                aria-label={`Ampliar ${label(index)}`}
                sx={{ display: 'block', width: '100%', borderRadius: 2, overflow: 'hidden' }}
              >
                <Box
                  component="img"
                  src={photo.appPublicUrl}
                  alt={label(index)}
                  loading="lazy"
                  decoding="async"
                  sx={{ display: 'block', width: '100%', aspectRatio: '1 / 1', objectFit: 'cover' }}
                />
              </ButtonBase>
            </Box>
          ))}
        </Box>
      </Box>
      <Dialog
        open={Boolean(openPhoto)}
        onClose={() => setOpenPhotoId(null)}
        maxWidth="lg"
        aria-label={openPhoto ? label(openIndex) : undefined}
      >
        {openPhoto && (
          <Box sx={{ position: 'relative', bgcolor: 'common.black' }}>
            <DialogTitle sx={HIDDEN_TITLE_SX}>{label(openIndex)}</DialogTitle>
            <IconButton
              aria-label="Cerrar foto"
              onClick={() => setOpenPhotoId(null)}
              sx={{ position: 'absolute', top: 8, right: 8, color: 'common.white', bgcolor: 'rgba(0,0,0,0.5)' }}
            >
              <CloseIcon />
            </IconButton>
            <Box
              component="img"
              src={openPhoto.appPublicUrl}
              alt={label(openIndex)}
              sx={{ display: 'block', maxWidth: '100%', maxHeight: '85vh', margin: '0 auto' }}
            />
          </Box>
        )}
      </Dialog>
    </>
  );
}
