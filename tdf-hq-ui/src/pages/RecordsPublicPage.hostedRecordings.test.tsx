import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';
import { Records, type RecordsFeedDTO } from '../api/records';

jest.unstable_mockModule('../session/SessionContext', () => ({ useSession: () => ({ session: null }), getActiveSession: () => null, getStoredSessionToken: () => null }));
jest.unstable_mockModule('../features/interactions/InteractionPanel', () => ({ InteractionPanel: () => null }));
jest.unstable_mockModule('../features/records/RecordThumbnail', () => ({ default: () => <span>Preview</span> }));
const { default: RecordsPublicPage } = await import('./RecordsPublicPage');

const video = 'https://media.invalid/session.mp4';
const audio = 'https://media.invalid/session.m4a';
const native = (extra: object) => ({ tdfNative: { schemaVersion: 1, kind: 'session', state: 'ready', artist: 'Synthetic artist',
  sources: [{ url: video, mediaType: 'video/mp4', quality: 'high' }, { url: audio, mediaType: 'audio/mp4', quality: 'high' }], ...extra } });
const hosted = (code: string, extra: object) => ({ id: `${code}-tdf`, providerCode: 'tdf', externalCode: `native:${code}`, kind: 'video',
  url: video, primary: true, sortOrder: 1, durationMs: 1322613, providerMetadata: native(extra) });
const recording = (code: string, resources: object[]) => ({ id: code, code, title: code, contributors: [], sortOrder: 0, resources });
const youtube = { id: 'yt', providerCode: 'youtube', externalCode: 'Synthetic001', kind: 'video', availability: 'available',
  url: 'https://www.youtube.com/watch?v=Synthetic001', primary: true, sortOrder: 0 };

let client: QueryClient;
let play: jest.SpiedFunction<HTMLMediaElement['play']>;
let pause: jest.SpiedFunction<HTMLMediaElement['pause']>;
beforeEach(() => {
  play = jest.spyOn(HTMLMediaElement.prototype, 'play').mockResolvedValue(undefined);
  pause = jest.spyOn(HTMLMediaElement.prototype, 'pause').mockImplementation(() => undefined);
});
afterEach(() => { cleanup(); client.clear(); jest.restoreAllMocks(); });

async function card(title: string, resources: object[]) {
  jest.spyOn(Records, 'getFeed').mockResolvedValue({ locale: 'es', revision: 1, collections: [], sessions: [], releases: [],
    recordings: [recording(title, resources)] } as unknown as RecordsFeedDTO);
  client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } });
  render(<QueryClientProvider client={client}><MemoryRouter initialEntries={['/records']}><RecordsPublicPage /></MemoryRouter></QueryClientProvider>);
  const article = (await screen.findByRole('link', { name: title })).closest<HTMLElement>('.MuiCard-root')!;
  return { article, player: article.querySelector('video') };
}

test('a song published from a session plays only its own part of the file', async () => {
  const { article, player } = await card('Song', [hosted('Song', { isTrack: true, startMs: 12000, endMs: 337000 })]);
  expect(player!.getAttribute('src')).toBe(video);
  expect(within(article).getByText('5:25')).toBeTruthy();
  expect(within(article).getByText('Synthetic artist')).toBeTruthy();
  fireEvent.loadedMetadata(player!);
  expect(player!.currentTime).toBe(12);
  player!.currentTime = 336;
  fireEvent.timeUpdate(player!);
  expect(pause).not.toHaveBeenCalled();
  player!.currentTime = 337;
  fireEvent.timeUpdate(player!);
  expect(pause).toHaveBeenCalledTimes(1);
  fireEvent.play(player!);
  expect(player!.currentTime).toBe(12);
  player!.currentTime = 900;
  fireEvent.seeking(player!);
  expect(player!.currentTime).toBe(337);
});

test('a full session prefers the TDF copy, lists its songs and keeps the YouTube link', async () => {
  const { article, player } = await card('Session', [youtube, hosted('Session', { chapters: [
    { id: 'one', title: 'Uno', startMs: 12000, endMs: 337000 }, { id: 'two', title: 'Dos', startMs: 337000, endMs: 675000 },
    { id: 'broken', title: 'Rota', startMs: 9, endMs: 1 }] })]);
  expect(player!.getAttribute('src')).toBe(video);
  expect(within(article).queryByRole('button', { name: /Rota/ })).toBeNull();
  expect(within(article).getByRole('link', { name: 'Ver en YouTube' }).getAttribute('href')).toBe(youtube.url);
  fireEvent.click(within(article).getByRole('button', { name: '5:37 · Dos' }));
  expect(play).toHaveBeenCalledTimes(1);
  fireEvent.loadedMetadata(player!);
  expect(player!.currentTime).toBe(337);
});

test('switching to audio keeps the position and keeps playing', async () => {
  const { article, player } = await card('Switch', [hosted('Switch', { startMs: 12000, endMs: 337000 })]);
  fireEvent.loadedMetadata(player!);
  player!.currentTime = 100;
  Object.defineProperty(player!, 'paused', { configurable: true, value: false });
  fireEvent.click(within(article).getByRole('button', { name: 'Solo audio' }));
  expect(player!.getAttribute('src')).toBe(audio);
  expect(play).toHaveBeenCalledTimes(1);
  player!.currentTime = 0;
  fireEvent.loadedMetadata(player!);
  expect(player!.currentTime).toBe(100);
});

test('a recording that is not ready keeps its YouTube card', async () => {
  const { article, player } = await card('Pending', [youtube, hosted('Pending', { state: 'processing' })]);
  expect(player).toBeNull();
  expect(within(article).getByRole('link', { name: 'Ver video' }).getAttribute('href')).toBe(youtube.url);
});
