import { get } from './client';
import type { components } from './generated/types';

export type RecordsContributorDTO = components['schemas']['RecordsContributor'];
export type RecordsResourceDTO = components['schemas']['RecordsResource'];
export type RecordsCollectionDTO = components['schemas']['RecordsCollection'];
export type RecordsReleaseDTO = components['schemas']['RecordsRelease'];
export type RecordsRecordingDTO = components['schemas']['RecordsRecording'];
export type RecordsSessionDTO = components['schemas']['RecordsSession'];
export type RecordsFeedDTO = components['schemas']['RecordsFeed'];

export interface NativeSessionMedia {
  audio: string;
  video: string;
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
  return audio && video ? { audio, video } : undefined;
}

export const Records = {
  getFeed: (locale = 'es') => get<RecordsFeedDTO>(`/records/feed?locale=${encodeURIComponent(locale)}`),
};
