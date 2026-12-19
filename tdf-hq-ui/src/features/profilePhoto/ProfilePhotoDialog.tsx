// PROFILE-PHOTO-001: choose a photo, frame it in a circle and save it.
import { useCallback, useEffect, useRef, useState, type DragEvent, type KeyboardEvent, type PointerEvent, type WheelEvent } from 'react';
import {
  Alert,
  Box,
  Button,
  CircularProgress,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  IconButton,
  Slider,
  Stack,
  Typography,
  useMediaQuery,
  useTheme,
} from '@mui/material';
import AddAPhotoOutlinedIcon from '@mui/icons-material/AddAPhotoOutlined';
import CloseIcon from '@mui/icons-material/Close';
import ZoomInIcon from '@mui/icons-material/ZoomIn';
import ZoomOutIcon from '@mui/icons-material/ZoomOut';
import { useTranslation } from 'react-i18next';
import { ApiError } from '../../api/client';
import { Fans } from '../../api/fans';
import type { FanProfileDTO } from '../../api/types';
import { getAuthSessionEpoch } from '../../auth/authEvents';
import {
  PROFILE_PHOTO_MAX_SOURCE_BYTES,
  PROFILE_PHOTO_MAX_ZOOM,
  PROFILE_PHOTO_MIN_ZOOM,
  clampCrop,
  imagePlacement,
  renderProfilePhoto,
  zoomCrop,
  type CropState,
  type ImageSize,
} from './profilePhoto';

const FRAME_PX = 288;
const ACCEPTED_TYPES = 'image/jpeg,image/png,image/webp,image/heic,image/heif';
const KEY_STEP_PX = 12;

// The failure is the suffix of its authEntry.photoError_* message.
interface Picked {
  url: string;
  size: ImageSize;
}

export interface ProfilePhotoDialogProps {
  open: boolean;
  onClose: () => void;
  /** Called with the saved profile; the server already stored the photo. */
  onSaved: (profile: FanProfileDTO) => void;
  /** The endpoint is missing (backend not released yet). */
  onUnavailable?: () => void;
}

export default function ProfilePhotoDialog({ open, onClose, onSaved, onUnavailable }: ProfilePhotoDialogProps) {
  const { t } = useTranslation();
  const theme = useTheme();
  const fullScreen = useMediaQuery(theme.breakpoints.down('sm'));
  // Phones and tablets: no drag-and-drop or keyboard hints; pinch to zoom.
  const touch = useMediaQuery('(pointer: coarse)');
  const [picked, setPicked] = useState<Picked | null>(null);
  const [crop, setCrop] = useState<CropState>({ x: 0, y: 0, zoom: 1 });
  const [failure, setFailure] = useState<string | null>(null);
  const [saving, setSaving] = useState(false);
  const [dragOver, setDragOver] = useState(false);
  // The crop logic works in a FRAME_PX square; narrow screens draw that square
  // smaller, so drags and the picture are scaled by the width actually shown.
  const [shown, setShown] = useState(FRAME_PX);
  const frameObserver = useRef<ResizeObserver | null>(null);
  const measureFrame = useCallback((node: HTMLDivElement | null) => {
    frameObserver.current?.disconnect();
    frameObserver.current = null;
    if (!node) return;
    const measure = () => {
      const width = node.getBoundingClientRect().width;
      if (width > 0) setShown(Math.min(FRAME_PX, width));
    };
    measure();
    if (typeof ResizeObserver !== 'undefined') {
      frameObserver.current = new ResizeObserver(measure);
      frameObserver.current.observe(node);
    }
  }, []);
  const inputRef = useRef<HTMLInputElement>(null);
  const imageRef = useRef<HTMLImageElement | null>(null);
  const pointers = useRef(new Map<number, { x: number; y: number }>());
  const pinch = useRef<{ distance: number; zoom: number } | null>(null);

  const reset = useCallback(() => {
    setPicked((current) => {
      if (current) URL.revokeObjectURL(current.url);
      return null;
    });
    setCrop({ x: 0, y: 0, zoom: 1 });
    setFailure(null);
    setSaving(false);
    pointers.current.clear();
    pinch.current = null;
  }, []);

  useEffect(() => {
    if (!open) reset();
  }, [open, reset]);
  useEffect(() => () => {
    if (picked) URL.revokeObjectURL(picked.url);
  }, [picked]);

  const choose = (file: File | undefined) => {
    if (!file) return;
    setFailure(null);
    if (file.size > PROFILE_PHOTO_MAX_SOURCE_BYTES) {
      setFailure('too_large');
      return;
    }
    const url = URL.createObjectURL(file);
    const image = new Image();
    image.onload = () => {
      if (!image.naturalWidth || !image.naturalHeight) {
        URL.revokeObjectURL(url);
        setFailure('unreadable');
        return;
      }
      imageRef.current = image;
      setPicked((current) => {
        if (current) URL.revokeObjectURL(current.url);
        return { url, size: { width: image.naturalWidth, height: image.naturalHeight } };
      });
      setCrop({ x: 0, y: 0, zoom: 1 });
    };
    image.onerror = () => {
      URL.revokeObjectURL(url);
      setFailure('unreadable');
    };
    image.src = url;
  };

  const update = (next: CropState) => {
    if (picked) setCrop(clampCrop(next, picked.size, FRAME_PX));
  };
  const zoomTo = (zoom: number) => {
    if (picked) setCrop((current) => zoomCrop(current, picked.size, FRAME_PX, zoom));
  };

  const onPointerDown = (event: PointerEvent<HTMLDivElement>) => {
    event.currentTarget.setPointerCapture?.(event.pointerId);
    pointers.current.set(event.pointerId, { x: event.clientX, y: event.clientY });
    if (pointers.current.size === 2) {
      const [a, b] = [...pointers.current.values()];
      pinch.current = { distance: Math.hypot(a!.x - b!.x, a!.y - b!.y), zoom: crop.zoom };
    }
  };
  const onPointerMove = (event: PointerEvent<HTMLDivElement>) => {
    const previous = pointers.current.get(event.pointerId);
    if (!previous || !picked) return;
    pointers.current.set(event.pointerId, { x: event.clientX, y: event.clientY });
    if (pointers.current.size === 2 && pinch.current) {
      const [a, b] = [...pointers.current.values()];
      const distance = Math.hypot(a!.x - b!.x, a!.y - b!.y);
      zoomTo(pinch.current.zoom * (distance / pinch.current.distance));
      return;
    }
    const scale = FRAME_PX / shown;
    update({ ...crop, x: crop.x + (event.clientX - previous.x) * scale, y: crop.y + (event.clientY - previous.y) * scale });
  };
  const onPointerEnd = (event: PointerEvent<HTMLDivElement>) => {
    pointers.current.delete(event.pointerId);
    if (pointers.current.size < 2) pinch.current = null;
  };
  const onWheel = (event: WheelEvent<HTMLDivElement>) => {
    zoomTo(crop.zoom * Math.exp(-event.deltaY * 0.0015));
  };
  const onKeyDown = (event: KeyboardEvent<HTMLDivElement>) => {
    const step = event.shiftKey ? KEY_STEP_PX * 3 : KEY_STEP_PX;
    const moves: Record<string, [number, number]> = {
      ArrowLeft: [-step, 0], ArrowRight: [step, 0], ArrowUp: [0, -step], ArrowDown: [0, step],
    };
    const move = moves[event.key];
    if (move) {
      event.preventDefault();
      update({ ...crop, x: crop.x + move[0], y: crop.y + move[1] });
    } else if (event.key === '+' || event.key === '=') {
      event.preventDefault();
      zoomTo(crop.zoom + 0.1);
    } else if (event.key === '-' || event.key === '_') {
      event.preventDefault();
      zoomTo(crop.zoom - 0.1);
    }
  };

  const onDrop = (event: DragEvent<HTMLElement>) => {
    event.preventDefault();
    setDragOver(false);
    choose(event.dataTransfer.files?.[0]);
  };

  const save = async () => {
    const image = imageRef.current;
    if (!picked || !image || saving) return;
    setSaving(true);
    setFailure(null);
    const epoch = getAuthSessionEpoch();
    try {
      const photo = await renderProfilePhoto(image, crop, FRAME_PX);
      if (epoch !== getAuthSessionEpoch()) throw new Error('session_changed');
      const profile = await Fans.uploadAvatar(photo);
      if (epoch !== getAuthSessionEpoch()) return;
      onSaved(profile);
    } catch (error) {
      if (epoch !== getAuthSessionEpoch()) return;
      const status = error instanceof ApiError ? error.status : null;
      if (status === 404 || status === 405) {
        setFailure('unavailable');
        onUnavailable?.();
      } else if (status === 413 || status === 415 || status === 400) {
        setFailure('rejected');
      } else {
        setFailure('save');
      }
      setSaving(false);
    }
  };

  const tr = (key: string) => t(`authEntry.photo${key}`);
  const placement = picked ? imagePlacement(crop, picked.size, FRAME_PX, shown) : null;

  return (
    <Dialog
      open={open}
      onClose={saving ? undefined : onClose}
      fullScreen={fullScreen}
      fullWidth
      maxWidth="xs"
      aria-labelledby="profile-photo-dialog-title"
    >
      <DialogTitle id="profile-photo-dialog-title" sx={{ pr: 7 }}>
        {picked ? tr('DialogCropTitle') : tr('DialogTitle')}
        <IconButton
          aria-label={tr('Close')}
          onClick={onClose}
          disabled={saving}
          sx={{ position: 'absolute', right: 12, top: 12 }}
        >
          <CloseIcon />
        </IconButton>
      </DialogTitle>
      <DialogContent>
        <input
          ref={inputRef}
          type="file"
          accept={ACCEPTED_TYPES}
          hidden
          data-testid="profile-photo-input"
          onChange={(event) => {
            choose(event.target.files?.[0]);
            event.target.value = '';
          }}
        />
        {!picked ? (
          <Box
            component="section"
            aria-label={tr('DropZone')}
            onDragOver={(event) => { event.preventDefault(); setDragOver(true); }}
            onDragLeave={() => setDragOver(false)}
            onDrop={onDrop}
            sx={{
              border: '2px dashed',
              borderColor: dragOver ? 'primary.main' : 'divider',
              bgcolor: dragOver ? 'action.hover' : 'transparent',
              borderRadius: 3,
              px: 3,
              py: 5,
              textAlign: 'center',
              transition: 'border-color 120ms ease, background-color 120ms ease',
            }}
          >
            <Stack spacing={2} alignItems="center">
              <Box
                aria-hidden
                sx={{
                  width: 72, height: 72, borderRadius: '50%', display: 'grid', placeItems: 'center',
                  bgcolor: 'primary.main', color: 'primary.contrastText',
                }}
              >
                <AddAPhotoOutlinedIcon fontSize="large" />
              </Box>
              <Typography variant="body1" fontWeight={600}>{touch ? tr('DropTitleTouch') : tr('DropTitle')}</Typography>
              <Typography variant="body2" color="text.secondary">{tr('DropHint')}</Typography>
              <Button variant="contained" size="large" onClick={() => inputRef.current?.click()} sx={{ minHeight: 44 }}>
                {tr('Choose')}
              </Button>
            </Stack>
          </Box>
        ) : (
          <Stack spacing={2.5} alignItems="center">
            <Box
              role="group"
              tabIndex={0}
              aria-label={tr('CropArea')}
              aria-describedby="profile-photo-crop-help"
              onPointerDown={onPointerDown}
              onPointerMove={onPointerMove}
              onPointerUp={onPointerEnd}
              onPointerCancel={onPointerEnd}
              onWheel={onWheel}
              onKeyDown={onKeyDown}
              data-testid="profile-photo-crop"
              ref={measureFrame}
              sx={{
                position: 'relative',
                width: '100%',
                maxWidth: FRAME_PX,
                aspectRatio: '1 / 1',
                overflow: 'hidden',
                borderRadius: 3,
                bgcolor: 'grey.900',
                cursor: 'grab',
                touchAction: 'none',
                userSelect: 'none',
                '&:active': { cursor: 'grabbing' },
                '&:focus-visible': { outline: '3px solid', outlineColor: 'primary.main', outlineOffset: 3 },
              }}
            >
              <Box
                component="img"
                src={picked.url}
                alt=""
                draggable={false}
                sx={{ position: 'absolute', maxWidth: 'none', pointerEvents: 'none', ...placement }}
              />
              {/* Dim everything outside the circle the profile will show. */}
              <Box
                aria-hidden
                sx={{
                  position: 'absolute', inset: 0, borderRadius: '50%', pointerEvents: 'none',
                  boxShadow: '0 0 0 9999px rgba(0, 0, 0, 0.55)', border: '2px solid rgba(255, 255, 255, 0.9)',
                }}
              />
            </Box>
            <Typography id="profile-photo-crop-help" variant="body2" color="text.secondary" textAlign="center">
              {touch ? tr('CropHelpTouch') : tr('CropHelp')}
            </Typography>
            <Stack direction="row" spacing={1.5} alignItems="center" sx={{ width: '100%', maxWidth: FRAME_PX }}>
              <IconButton aria-label={tr('ZoomOut')} onClick={() => zoomTo(crop.zoom - 0.25)} disabled={crop.zoom <= PROFILE_PHOTO_MIN_ZOOM}>
                <ZoomOutIcon />
              </IconButton>
              <Slider
                aria-label={tr('Zoom')}
                min={PROFILE_PHOTO_MIN_ZOOM}
                max={PROFILE_PHOTO_MAX_ZOOM}
                step={0.01}
                value={crop.zoom}
                onChange={(_, value) => zoomTo(Array.isArray(value) ? value[0]! : value)}
                getAriaValueText={(value) => `${Math.round(value * 100)} %`}
              />
              <IconButton aria-label={tr('ZoomIn')} onClick={() => zoomTo(crop.zoom + 0.25)} disabled={crop.zoom >= PROFILE_PHOTO_MAX_ZOOM}>
                <ZoomInIcon />
              </IconButton>
            </Stack>
            <Stack direction="row" spacing={2} alignItems="center" aria-label={tr('PreviewLabel')} role="group">
              {[72, 40].map((size) => {
                const preview = imagePlacement(crop, picked.size, FRAME_PX, size);
                return (
                  <Box
                    key={size}
                    aria-hidden
                    sx={{ position: 'relative', width: size, height: size, borderRadius: '50%', overflow: 'hidden', bgcolor: 'grey.200', boxShadow: 1 }}
                  >
                    <Box component="img" src={picked.url} alt="" sx={{ position: 'absolute', maxWidth: 'none', ...preview }} />
                  </Box>
                );
              })}
              <Typography variant="caption" color="text.secondary">{tr('PreviewLabel')}</Typography>
            </Stack>
          </Stack>
        )}
        {failure && (
          <Alert severity={failure === 'unavailable' ? 'info' : 'error'} sx={{ mt: 2 }} role="alert">
            {tr(`Error_${failure}`)}
          </Alert>
        )}
      </DialogContent>
      {picked && (
        <DialogActions sx={{ px: 3, pb: 2.5, gap: 1, flexWrap: 'wrap' }}>
          <Button onClick={() => inputRef.current?.click()} disabled={saving} sx={{ mr: 'auto', minHeight: 44 }}>
            {tr('Replace')}
          </Button>
          <Button onClick={onClose} disabled={saving} sx={{ minHeight: 44 }}>{tr('Cancel')}</Button>
          <Button
            variant="contained"
            onClick={() => { void save(); }}
            disabled={saving || failure === 'unavailable'}
            startIcon={saving ? <CircularProgress size={18} color="inherit" /> : undefined}
            sx={{ minHeight: 44 }}
          >
            {saving ? tr('Saving') : tr('Save')}
          </Button>
        </DialogActions>
      )}
    </Dialog>
  );
}
