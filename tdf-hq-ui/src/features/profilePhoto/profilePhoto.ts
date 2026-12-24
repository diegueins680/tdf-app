// PROFILE-PHOTO-001: who is asked for a profile photo, how long "Ahora no"
// lasts, and the crop geometry shared by the editor and its previews.
import { ACCOUNT_PLACEHOLDER_NAME } from '../../utils/signupFields';

/** Side of the square photo sent to the server, in pixels. */
export const PROFILE_PHOTO_OUTPUT_PX = 512;
/** Larger originals are refused before decoding them in the browser. */
export const PROFILE_PHOTO_MAX_SOURCE_BYTES = 25 * 1024 * 1024;
export const PROFILE_PHOTO_MIN_ZOOM = 1;
export const PROFILE_PHOTO_MAX_ZOOM = 4;
const SNOOZE_MS = 7 * 24 * 60 * 60 * 1000;
const SNOOZE_KEY = 'tdf-hq-ui/profile-photo-prompt-snoozed';

export function canSaveFanProfile(roles: readonly string[] | undefined): boolean {
  // The fan profile routes accept Fan and Customer.
  return (roles ?? []).some((role) => {
    const normalized = role.trim().toLowerCase();
    return normalized === 'fan' || normalized === 'customer';
  });
}

/**
 * Ask for a photo once the person has a real name: the name prompt comes first,
 * so nobody sees two requests at once.
 */
export function needsProfilePhoto(
  displayName: string | null | undefined,
  roles: readonly string[] | undefined,
  avatarUrl: string | null | undefined,
): boolean {
  const named = (displayName ?? '').trim() !== '' && (displayName ?? '').trim() !== ACCOUNT_PLACEHOLDER_NAME;
  return canSaveFanProfile(roles) && named && (avatarUrl ?? '').trim() === '';
}

const snoozeKey = (partyId: number) => `${SNOOZE_KEY}:${partyId}`;

export function isProfilePhotoPromptSnoozed(partyId: number, now = Date.now()): boolean {
  try {
    const until = Number(window.localStorage.getItem(snoozeKey(partyId)));
    return Number.isFinite(until) && until > now;
  } catch {
    return false;
  }
}

export function snoozeProfilePhotoPrompt(partyId: number, now = Date.now()): void {
  try {
    window.localStorage.setItem(snoozeKey(partyId), String(now + SNOOZE_MS));
  } catch {
    // Storage can be blocked; the prompt then hides for this page view only.
  }
}

export interface CropState {
  /** Image centre relative to the frame centre, in frame pixels. */
  x: number;
  y: number;
  zoom: number;
}

export interface ImageSize {
  width: number;
  height: number;
}

const clamp = (value: number, min: number, max: number) => Math.min(max, Math.max(min, value));

/** Frame pixels per source pixel: at zoom 1 the short side fills the frame. */
export function cropScale(image: ImageSize, frame: number, zoom: number): number {
  return (frame / Math.min(image.width, image.height)) * zoom;
}

/** Keep the image covering the whole frame, whatever the zoom and position. */
export function clampCrop(crop: CropState, image: ImageSize, frame: number): CropState {
  const zoom = clamp(crop.zoom, PROFILE_PHOTO_MIN_ZOOM, PROFILE_PHOTO_MAX_ZOOM);
  const scale = cropScale(image, frame, zoom);
  const maxX = Math.max(0, (image.width * scale - frame) / 2);
  const maxY = Math.max(0, (image.height * scale - frame) / 2);
  return { x: clamp(crop.x, -maxX, maxX), y: clamp(crop.y, -maxY, maxY), zoom };
}

/** Change the zoom while keeping the point under the frame centre in place. */
export function zoomCrop(crop: CropState, image: ImageSize, frame: number, zoom: number): CropState {
  const next = clamp(zoom, PROFILE_PHOTO_MIN_ZOOM, PROFILE_PHOTO_MAX_ZOOM);
  const ratio = next / crop.zoom;
  return clampCrop({ x: crop.x * ratio, y: crop.y * ratio, zoom: next }, image, frame);
}

/** The square of the source image that the frame shows. */
export function sourceRect(crop: CropState, image: ImageSize, frame: number) {
  const scale = cropScale(image, frame, crop.zoom);
  const size = frame / scale;
  const centreX = image.width / 2 - crop.x / scale;
  const centreY = image.height / 2 - crop.y / scale;
  return {
    x: clamp(centreX - size / 2, 0, image.width - size),
    y: clamp(centreY - size / 2, 0, image.height - size),
    size,
  };
}

/** Where to draw the image inside a frame of the given size (for previews too). */
export function imagePlacement(crop: CropState, image: ImageSize, frame: number, displayFrame = frame) {
  const ratio = displayFrame / frame;
  const scale = cropScale(image, frame, crop.zoom) * ratio;
  const width = image.width * scale;
  const height = image.height * scale;
  return {
    width,
    height,
    left: displayFrame / 2 + crop.x * ratio - width / 2,
    top: displayFrame / 2 + crop.y * ratio - height / 2,
  };
}

/** Draw the chosen square at 512 px and encode it as a JPEG. */
export function renderProfilePhoto(image: HTMLImageElement, crop: CropState, frame: number): Promise<Blob> {
  const size = { width: image.naturalWidth, height: image.naturalHeight };
  const rect = sourceRect(crop, size, frame);
  const canvas = document.createElement('canvas');
  canvas.width = PROFILE_PHOTO_OUTPUT_PX;
  canvas.height = PROFILE_PHOTO_OUTPUT_PX;
  const context = canvas.getContext('2d');
  if (!context) return Promise.reject(new Error('canvas_unavailable'));
  // Transparent PNGs get a white background instead of black.
  context.fillStyle = '#ffffff';
  context.fillRect(0, 0, canvas.width, canvas.height);
  context.imageSmoothingQuality = 'high';
  context.drawImage(image, rect.x, rect.y, rect.size, rect.size, 0, 0, canvas.width, canvas.height);
  return new Promise((resolve, reject) => {
    canvas.toBlob((blob) => (blob ? resolve(blob) : reject(new Error('encode_failed'))), 'image/jpeg', 0.9);
  });
}
