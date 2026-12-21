import { get } from './client';
import type { components } from './generated/types';

export type RecordsContributorDTO = components['schemas']['RecordsContributor'];
export type RecordsResourceDTO = components['schemas']['RecordsResource'];
export type RecordsCollectionDTO = components['schemas']['RecordsCollection'];
export type RecordsReleaseDTO = components['schemas']['RecordsRelease'];
export type RecordsRecordingDTO = components['schemas']['RecordsRecording'];
export type RecordsSessionDTO = components['schemas']['RecordsSession'];
export type RecordsFeedDTO = components['schemas']['RecordsFeed'];

export interface NativeSessionChapter {
  id: string;
  title: string;
  startMs: number;
  endMs: number;
}

export interface NativeSessionMedia {
  audio: string;
  video: string;
  artist?: string;
  /** A song published on its own plays only this part of the session file. */
  range?: { startMs: number; endMs: number };
  chapters?: NativeSessionChapter[];
}

const validRange = (value: { startMs?: unknown; endMs?: unknown }): value is { startMs: number; endMs: number } =>
  typeof value.startMs === 'number' && typeof value.endMs === 'number'
    && Number.isFinite(value.startMs) && Number.isFinite(value.endMs)
    && value.startMs >= 0 && value.endMs > value.startMs;

function nativeSessionDetails(native: object): Pick<NativeSessionMedia, 'artist' | 'range' | 'chapters'> {
  const { artist, startMs, endMs, chapters } = native as Record<string, unknown>;
  const range = { startMs, endMs };
  const songs = Array.isArray(chapters) ? (chapters as unknown[]).filter((chapter): chapter is NativeSessionChapter => {
    if (!chapter || typeof chapter !== 'object') return false;
    const { id, title } = chapter as Record<string, unknown>;
    return typeof id === 'string' && typeof title === 'string' && validRange(chapter);
  }) : [];
  return {
    ...(typeof artist === 'string' && artist ? { artist } : {}),
    ...(validRange(range) ? { range } : {}),
    ...(songs.length > 0 ? { chapters: songs } : {}),
  };
}

export function nativeSessionMedia(resource: RecordsResourceDTO, artist?: number): NativeSessionMedia | undefined {
  if (resource.providerCode !== 'tdf' || resource.availability === 'unavailable') return;
  const native = resource.providerMetadata?.['tdfNative'];
  if (!native || typeof native !== 'object' || !('state' in native) || native.state !== 'ready') return;
  if (artist !== undefined && (!('artistPartyIds' in native) || !Array.isArray(native.artistPartyIds) || !native.artistPartyIds.includes(artist))) return;
  if (!('sources' in native) || !Array.isArray(native.sources)) return;
  let audio: string | undefined;
  let video: string | undefined;
  for (const source of native.sources) {
    if (typeof source?.url !== 'string' || !source.url.startsWith('https://') || typeof source.mediaType !== 'string') continue;
    if (source.mediaType.startsWith('audio/')) audio ??= source.url;
    if (source.mediaType.startsWith('video/')) video ??= source.url;
  }
  return audio && video ? { audio, video, ...nativeSessionDetails(native) } : undefined;
}

export const Records = {
  getFeed: (locale = 'es') => get<RecordsFeedDTO>(`/records/feed?locale=${encodeURIComponent(locale)}`),
};
