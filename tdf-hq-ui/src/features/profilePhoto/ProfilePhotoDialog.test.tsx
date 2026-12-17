import { jest } from '@jest/globals';
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import type { FanProfileDTO } from '../../api/types';
import '../../i18n';

const uploadAvatar = jest.fn<(photo: Blob) => Promise<Partial<FanProfileDTO>>>();
const renderProfilePhoto = jest.fn<(...args: unknown[]) => Promise<Blob>>();
const actual = await import('./profilePhoto');
jest.unstable_mockModule('../../api/fans', () => ({ Fans: { uploadAvatar } }));
jest.unstable_mockModule('./profilePhoto', () => ({ ...actual, renderProfilePhoto }));

const { ApiError } = await import('../../api/client');
const { default: ProfilePhotoDialog } = await import('./ProfilePhotoDialog');

// jsdom does not decode images: report a 1200×800 photo as loaded.
class LoadedImage {
  naturalWidth = 1200;
  naturalHeight = 800;
  onload: (() => void) | null = null;
  onerror: (() => void) | null = null;
  set src(_value: string) {
    setTimeout(() => this.onload?.(), 0);
  }
}

const photo = (size = 1000) => new File([new Uint8Array(size)], 'me.jpg', { type: 'image/jpeg' });

const pick = (file: File) => {
  fireEvent.change(screen.getByTestId('profile-photo-input'), { target: { files: [file] } });
};

const open = (props: Partial<Parameters<typeof ProfilePhotoDialog>[0]> = {}) => {
  const onSaved = jest.fn();
  const onClose = jest.fn();
  const onUnavailable = jest.fn();
  render(<ProfilePhotoDialog open onClose={onClose} onSaved={onSaved} onUnavailable={onUnavailable} {...props} />);
  return { onSaved, onClose, onUnavailable };
};

const save = () => fireEvent.click(screen.getByRole('button', { name: /Guardar foto|Save photo/ }));

beforeEach(() => {
  jest.clearAllMocks();
  (globalThis as { Image: unknown }).Image = LoadedImage;
  URL.createObjectURL = jest.fn(() => 'blob:photo');
  URL.revokeObjectURL = jest.fn();
  renderProfilePhoto.mockResolvedValue(new Blob(['x'], { type: 'image/jpeg' }));
});

describe('ProfilePhotoDialog', () => {
  it('starts with a choose-or-drop step', () => {
    open();
    expect(screen.getByRole('button', { name: /Elegir foto|Choose photo/ })).toBeTruthy();
    expect(screen.queryByRole('slider')).toBeNull();
  });

  it('crops, uploads and hands back the saved profile', async () => {
    uploadAvatar.mockResolvedValue({ fpArtistId: 7, fpAvatarUrl: 'https://x/avatars/7/a.jpg' });
    const { onSaved } = open();
    pick(photo());
    expect(await screen.findByRole('slider')).toBeTruthy();
    save();
    await waitFor(() => expect(onSaved).toHaveBeenCalledWith({ fpArtistId: 7, fpAvatarUrl: 'https://x/avatars/7/a.jpg' }));
    expect(uploadAvatar).toHaveBeenCalledTimes(1);
  });

  it('moves the framing with the keyboard and zooms with + and -', async () => {
    open();
    pick(photo());
    const area = await screen.findByTestId('profile-photo-crop');
    const slider = screen.getByRole('slider');
    fireEvent.keyDown(area, { key: '+' });
    expect(Number(slider.getAttribute('aria-valuenow'))).toBeCloseTo(1.1);
    fireEvent.keyDown(area, { key: 'ArrowRight' });
    fireEvent.click(screen.getByRole('button', { name: /^(Alejar|Zoom out)$/ }));
    expect(Number(slider.getAttribute('aria-valuenow'))).toBe(1);
    save();
    await waitFor(() => expect(renderProfilePhoto).toHaveBeenCalled());
    // Moving right shows more of the left side; zooming out keeps that framing.
    const crop = renderProfilePhoto.mock.calls[0]![1] as { x: number; y: number; zoom: number };
    expect(crop.zoom).toBe(1);
    expect(crop.y).toBe(0);
    expect(crop.x).toBeGreaterThan(0);
  });

  it('refuses huge originals before reading them', () => {
    open();
    pick(photo(26 * 1024 * 1024));
    expect(screen.getByRole('alert').textContent).toMatch(/25 MB/);
    expect(URL.createObjectURL).not.toHaveBeenCalled();
  });

  it('keeps the photo and offers a retry when saving fails', async () => {
    uploadAvatar.mockRejectedValueOnce(new Error('offline'));
    uploadAvatar.mockResolvedValueOnce({ fpArtistId: 7 });
    const { onSaved } = open();
    pick(photo());
    await screen.findByRole('slider');
    save();
    expect((await screen.findByRole('alert')).textContent).toMatch(/conexión|connection/);
    save();
    await waitFor(() => expect(onSaved).toHaveBeenCalled());
  });

  it('explains a rejected image', async () => {
    uploadAvatar.mockRejectedValue(new ApiError('too big', 413));
    open();
    pick(photo());
    await screen.findByRole('slider');
    save();
    expect((await screen.findByRole('alert')).textContent).toMatch(/no aceptó|did not accept/);
  });

  it('reports a backend without the endpoint', async () => {
    uploadAvatar.mockRejectedValue(new ApiError('Not Found', 404));
    const { onUnavailable } = open();
    pick(photo());
    await screen.findByRole('slider');
    save();
    await waitFor(() => expect(onUnavailable).toHaveBeenCalled());
    expect(screen.getByRole('button', { name: /Guardar foto|Save photo/ }).hasAttribute('disabled')).toBe(true);
  });
});
