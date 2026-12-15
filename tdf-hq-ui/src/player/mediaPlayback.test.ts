import { jest } from '@jest/globals';
import { claimMedia, installMediaPlayback, ownsMedia, releaseMedia } from './mediaPlayback';

it('lets a native video interrupt a pending source and pauses it when another player takes over', () => {
  const dispose = installMediaPlayback();
  const video = document.createElement('video');
  document.body.append(video);
  Object.defineProperty(video, 'paused', { configurable: true, value: false });
  const pause = jest.spyOn(video, 'pause').mockImplementation(() => undefined);
  const cancelPending = jest.fn();
  const radio = {};
  try {
    claimMedia(radio, cancelPending);
    video.dispatchEvent(new Event('play'));
    expect(cancelPending).toHaveBeenCalledTimes(1);
    expect(ownsMedia(video)).toBe(true);
    claimMedia(radio, cancelPending);
    expect(pause).toHaveBeenCalledTimes(1);
    releaseMedia(video);
    expect(ownsMedia(radio)).toBe(true);
  } finally {
    dispose();
    video.remove();
  }
});

it('ignores a late native play event from a superseded managed player', () => {
  const dispose = installMediaPlayback();
  const audio = document.createElement('audio');
  audio.setAttribute('data-managed-playback', 'radio');
  document.body.append(audio);
  Object.defineProperty(audio, 'paused', { configurable: true, value: false });
  const pause = jest.spyOn(audio, 'pause').mockImplementation(() => undefined);
  const current = {};
  try {
    claimMedia(current, jest.fn());
    audio.dispatchEvent(new Event('play'));
    expect(pause).toHaveBeenCalledTimes(1);
    expect(ownsMedia(current)).toBe(true);
  } finally {
    dispose();
    audio.remove();
  }
});

it('pauses this tab on a newer remote claim and ignores delayed older claims', () => {
  let receive: (message: { data: { clock: number; tab: string } }) => void = () => undefined;
  const sent: { clock: number; tab: string }[] = [];
  const descriptor = Object.getOwnPropertyDescriptor(window, 'BroadcastChannel');
  class Channel {
    set onmessage(handler: typeof receive) { receive = handler; }
    postMessage(message: (typeof sent)[number]) { sent.push(message); }
    close() {}
  }
  Object.defineProperty(window, 'BroadcastChannel', { configurable: true, value: Channel });
  const dispose = installMediaPlayback();
  const stop = jest.fn();
  try {
    claimMedia({}, stop);
    const timestamp = sent[0]!.clock;
    receive({ data: { clock: timestamp - 1, tab: 'remote' } });
    expect(stop).not.toHaveBeenCalled();
    receive({ data: { clock: timestamp + 1, tab: 'remote' } });
    expect(stop).toHaveBeenCalledTimes(1);
  } finally {
    dispose();
    if (descriptor) Object.defineProperty(window, 'BroadcastChannel', descriptor);
    else Reflect.deleteProperty(window, 'BroadcastChannel');
  }
});

it('releases a shared element only for the renderer whose claim is still current', () => {
  const element = {};
  const radioStop = jest.fn();
  const musicStop = jest.fn();
  claimMedia(element, radioStop);
  claimMedia(element, musicStop);
  releaseMedia(element, radioStop);
  expect(ownsMedia(element)).toBe(true);
  releaseMedia(element, musicStop);
  expect(ownsMedia(element)).toBe(false);
});
