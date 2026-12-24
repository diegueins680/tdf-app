import { useMutation } from '@tanstack/react-query';
import { Alert, Box, IconButton, Stack, Typography } from '@mui/material';
import ArrowBackIcon from '@mui/icons-material/ArrowBack';
import ArrowForwardIcon from '@mui/icons-material/ArrowForward';
import DeleteOutlineIcon from '@mui/icons-material/DeleteOutline';
import { Merch, type MerchProduct } from '../../api/merch';
import { resolveMerchImageUrl } from '../../services/merchImage';

type Photo = NonNullable<MerchProduct['images']>[number];

/** Moves one photo a place earlier (-1) or later (+1); returns null when it cannot move. */
export const movePhoto = (ids: readonly string[], index: number, offset: -1 | 1): string[] | null => {
  const target = index + offset;
  if (index < 0 || index >= ids.length || target < 0 || target >= ids.length) return null;
  const next = [...ids];
  [next[index], next[target]] = [next[target]!, next[index]!];
  return next;
};

interface Props {
  storeId: string;
  productId: string;
  images: readonly Photo[];
  /** False while the product awaits review: the gallery is then shown but locked. */
  editable: boolean;
  language: 'es' | 'en';
  maxPhotos: number;
  onChanged: () => void;
}

/** MKT-MERCH-GALLERY-001: the seller's view of a product gallery. The first photo is the cover. */
export default function MerchProductPhotos({ storeId, productId, images, editable, language, maxPhotos, onChanged }: Props) {
  const en = language === 'en';
  const ids = images.map((image) => image.id);
  const reorder = useMutation({ mutationFn: (next: string[]) => Merch.reorderProductImages(storeId, productId, next), onSuccess: onChanged });
  const remove = useMutation({ mutationFn: (imageId: string) => Merch.deleteProductImage(storeId, productId, imageId), onSuccess: onChanged });
  const busy = reorder.isPending || remove.isPending;
  if (images.length === 0) return null;
  return (
    <Stack spacing={1}>
      <Stack component="ul" direction="row" spacing={1} flexWrap="wrap" useFlexGap aria-label={en ? 'Product photos' : 'Fotos del producto'} sx={{ listStyle: 'none', p: 0, m: 0 }}>
        {images.map((image, index) => {
          const position = en ? `photo ${index + 1}` : `foto ${index + 1}`;
          const earlier = movePhoto(ids, index, -1);
          const later = movePhoto(ids, index, 1);
          return (
            <Stack component="li" key={image.id} alignItems="center" spacing={0.5}>
              <Box component="img" src={resolveMerchImageUrl(image.url)} alt={image.altText} title={index === 0 ? (en ? 'Cover photo' : 'Foto de portada') : undefined} sx={{ width: 88, height: 88, objectFit: 'cover', borderRadius: 1.5, border: index === 0 ? 2 : 1, borderColor: index === 0 ? 'primary.main' : 'divider' }} />
              {editable && <Stack direction="row">
                <IconButton size="small" disabled={busy || !earlier} aria-label={en ? `Move ${position} earlier` : `Mover ${position} antes`} onClick={() => earlier && reorder.mutate(earlier)}><ArrowBackIcon fontSize="small" /></IconButton>
                <IconButton size="small" disabled={busy || !later} aria-label={en ? `Move ${position} later` : `Mover ${position} después`} onClick={() => later && reorder.mutate(later)}><ArrowForwardIcon fontSize="small" /></IconButton>
                <IconButton size="small" disabled={busy} aria-label={en ? `Remove ${position}` : `Quitar ${position}`} onClick={() => remove.mutate(image.id)}><DeleteOutlineIcon fontSize="small" /></IconButton>
              </Stack>}
            </Stack>
          );
        })}
      </Stack>
      <Typography variant="caption" color="text.secondary">
        {en ? `${images.length} of ${maxPhotos} photos. The first one is the cover; TDF reviews them with the product.` : `${images.length} de ${maxPhotos} fotos. La primera es la portada; TDF las revisa junto con el producto.`}
      </Typography>
      {(reorder.isError || remove.isError) && <Alert severity="error">{remove.error instanceof Error ? remove.error.message : reorder.error instanceof Error ? reorder.error.message : (en ? 'The photos changed. Reload and try again.' : 'Las fotos cambiaron. Recarga e inténtalo otra vez.')}</Alert>}
    </Stack>
  );
}
