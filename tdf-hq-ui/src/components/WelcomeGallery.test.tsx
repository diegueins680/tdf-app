import { jest } from '@jest/globals';
import { act, fireEvent, render, screen } from '@testing-library/react';
import { GalleryRotation } from './WelcomeGallery';

it('keeps the current photo until the next loads, skips failures and resumes after pause', () => {
  jest.useFakeTimers();
  try {
    const photos = ['one', 'two', 'three'].map(id => ({
      id, title: id, alt: id, visible: true, imageUrl: `https://example.com/${id}.jpg`,
    }));
    const { container } = render(<GalleryRotation payload={{ schemaVersion: 1, photos }} />);
    const incoming = () => container.querySelector<HTMLImageElement>('img[alt=""]')!;
    const visible = () => screen.getByRole<HTMLImageElement>('img').src;
    const tick = (ms: number) => act(() => { jest.advanceTimersByTime(ms); });
    fireEvent.error(incoming());
    const first = incoming().src;
    fireEvent.load(incoming());
    tick(800);
    expect(visible()).toBe(first);
    fireEvent.click(screen.getByRole('button'));
    tick(10000);
    expect(visible()).toBe(first);
    fireEvent.click(screen.getByRole('button'));
    tick(5000);
    expect(visible()).toBe(first);
    const second = incoming().src;
    expect(second).not.toBe(first);
    fireEvent.load(incoming());
    tick(800);
    expect(visible()).toBe(second);
  } finally {
    jest.useRealTimers();
  }
});
