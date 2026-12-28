import { useState } from 'react';
import { Alert, Box, ButtonBase, IconButton, Stack, Typography } from '@mui/material';
import ChevronLeftIcon from '@mui/icons-material/ChevronLeft';
import ChevronRightIcon from '@mui/icons-material/ChevronRight';
import type { MerchProduct } from '../../api/merch';
import { resolveMerchImageUrl } from '../../services/merchImage';

type Photo = NonNullable<MerchProduct['images']>[number];

/** MKT-MERCH-GALLERY-001: every approved photo of a product, one at a time, in the seller's order. */
export default function MerchProductGallery({ images, language }: { images: readonly Photo[]; language: 'es' | 'en' }) {
  const en = language === 'en';
  const [selected, setSelected] = useState(0);
  if (images.length === 0) return <Alert severity="info">{en ? 'Image pending review.' : 'Imagen pendiente de revisión.'}</Alert>;
  const index = Math.min(selected, images.length - 1);
  const current = images[index]!;
  const step = (offset: number) => setSelected((index + offset + images.length) % images.length);
  return (
    <Stack spacing={1.5} role="group" aria-roledescription={en ? 'photo gallery' : 'galería de fotos'} aria-label={en ? 'Product photos' : 'Fotos del producto'}
      onKeyDown={(event) => { if (event.key === 'ArrowLeft') step(-1); if (event.key === 'ArrowRight') step(1); }}>
      <Box sx={{ position: 'relative' }}>
        <Box component="img" src={resolveMerchImageUrl(current.url)} alt={current.altText} sx={{ display: 'block', width: '100%', maxHeight: 620, objectFit: 'contain', borderRadius: 3, bgcolor: 'background.paper' }} />
        {images.length > 1 && <>
          <IconButton aria-label={en ? 'Previous photo' : 'Foto anterior'} onClick={() => step(-1)} sx={{ position: 'absolute', top: '50%', left: 8, transform: 'translateY(-50%)', bgcolor: 'background.paper', '&:hover': { bgcolor: 'background.paper' } }}><ChevronLeftIcon /></IconButton>
          <IconButton aria-label={en ? 'Next photo' : 'Foto siguiente'} onClick={() => step(1)} sx={{ position: 'absolute', top: '50%', right: 8, transform: 'translateY(-50%)', bgcolor: 'background.paper', '&:hover': { bgcolor: 'background.paper' } }}><ChevronRightIcon /></IconButton>
        </>}
      </Box>
      {images.length > 1 && <>
        <Typography variant="caption" color="text.secondary" aria-live="polite">{en ? `Photo ${index + 1} of ${images.length}` : `Foto ${index + 1} de ${images.length}`}</Typography>
        <Stack direction="row" spacing={1} sx={{ overflowX: 'auto', pb: 0.5 }}>
          {images.map((image, position) => (
            <ButtonBase key={image.id} onClick={() => setSelected(position)} aria-label={en ? `Show photo ${position + 1}` : `Ver foto ${position + 1}`} aria-pressed={position === index} sx={{ flex: '0 0 auto', borderRadius: 1.5, border: 2, borderColor: position === index ? 'primary.main' : 'transparent' }}>
              <Box component="img" src={resolveMerchImageUrl(image.url)} alt="" sx={{ width: 64, height: 64, objectFit: 'cover', borderRadius: 1, display: 'block' }} />
            </ButtonBase>
          ))}
        </Stack>
      </>}
    </Stack>
  );
}
