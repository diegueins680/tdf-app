import {
  PROFILE_PHOTO_MAX_ZOOM,
  clampCrop,
  imagePlacement,
  isProfilePhotoPromptSnoozed,
  needsProfilePhoto,
  snoozeProfilePhotoPrompt,
  sourceRect,
  zoomCrop,
} from './profilePhoto';

const landscape = { width: 1200, height: 800 };
const FRAME = 300;

describe('needsProfilePhoto', () => {
  it('asks named fans and customers without a photo', () => {
    expect(needsProfilePhoto('Ana', ['Fan'], null)).toBe(true);
    expect(needsProfilePhoto('Ana', ['customer'], '   ')).toBe(true);
  });

  it('waits for the name prompt and never asks people who have a photo', () => {
    expect(needsProfilePhoto('Cuenta TDF', ['Fan'], null)).toBe(false);
    expect(needsProfilePhoto('', ['Fan'], null)).toBe(false);
    expect(needsProfilePhoto('Ana', ['Fan'], 'https://api.tdfrecords.net/assets/serve/avatars/7/a.jpg')).toBe(false);
  });

  it('does not ask accounts that cannot save a fan profile', () => {
    expect(needsProfilePhoto('Ana', ['Admin'], null)).toBe(false);
    expect(needsProfilePhoto('Ana', undefined, null)).toBe(false);
  });
});

describe('profile photo snooze', () => {
  beforeEach(() => window.localStorage.clear());

  it('waits a week, per account', () => {
    const now = Date.UTC(2026, 11, 17);
    snoozeProfilePhotoPrompt(7, now);
    expect(isProfilePhotoPromptSnoozed(7, now + 6 * 86_400_000)).toBe(true);
    expect(isProfilePhotoPromptSnoozed(7, now + 7 * 86_400_000 + 1)).toBe(false);
    expect(isProfilePhotoPromptSnoozed(8, now)).toBe(false);
  });
});

describe('crop geometry', () => {
  it('fills the frame with the short side at zoom 1 and keeps the image covering it', () => {
    const crop = clampCrop({ x: 10_000, y: 10_000, zoom: 1 }, landscape, FRAME);
    expect(crop).toEqual({ x: 75, y: 0, zoom: 1 });
    const placed = imagePlacement(crop, landscape, FRAME);
    expect(placed.height).toBe(FRAME);
    expect(placed.left).toBe(0);
  });

  it('bounds the zoom', () => {
    expect(clampCrop({ x: 0, y: 0, zoom: 99 }, landscape, FRAME).zoom).toBe(PROFILE_PHOTO_MAX_ZOOM);
    expect(clampCrop({ x: 0, y: 0, zoom: 0.1 }, landscape, FRAME).zoom).toBe(1);
  });

  it('keeps the centred point in place while zooming', () => {
    const zoomed = zoomCrop({ x: 50, y: 0, zoom: 1 }, landscape, FRAME, 2);
    expect(zoomed).toEqual({ x: 100, y: 0, zoom: 2 });
  });

  it('exports the square the frame shows', () => {
    expect(sourceRect({ x: 0, y: 0, zoom: 1 }, landscape, FRAME)).toEqual({ x: 200, y: 0, size: 800 });
    expect(sourceRect({ x: 75, y: 0, zoom: 1 }, landscape, FRAME)).toEqual({ x: 0, y: 0, size: 800 });
    expect(sourceRect({ x: 0, y: 0, zoom: 2 }, landscape, FRAME)).toEqual({ x: 400, y: 200, size: 400 });
  });

  it('scales previews to their own size', () => {
    const big = imagePlacement({ x: 30, y: 0, zoom: 1.5 }, landscape, FRAME);
    const small = imagePlacement({ x: 30, y: 0, zoom: 1.5 }, landscape, FRAME, 60);
    expect(small.width).toBeCloseTo(big.width / 5);
    expect(small.left).toBeCloseTo(big.left / 5);
  });
});
