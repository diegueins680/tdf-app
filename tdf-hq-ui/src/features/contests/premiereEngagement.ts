import { useEffect, useRef, type SyntheticEvent } from 'react';
import { contests } from './contest';

/** The contest entry whose winning premiere a published Records session holds. */
export interface PremiereEntry { edition: string; entry: number }

/** Reads the entry identity that the production studio stores on a published premiere. */
export function premiereEntry(metadata: Record<string, unknown> | null | undefined): PremiereEntry | undefined {
  const native = metadata?.['tdfNative'];
  if (!native || typeof native !== 'object' || !('contest' in native)) return;
  const contest = native.contest;
  if (!contest || typeof contest !== 'object' || !('edition' in contest) || !('entry' in contest)) return;
  const { edition, entry } = contest;
  return typeof edition === 'string' && edition.length > 0 && typeof entry === 'number' && Number.isSafeInteger(entry)
    ? { edition, entry } : undefined;
}

/**
 * Counts a signed-in fan's return once the premiere is shown, and one listen after
 * 30 seconds of real playback. Shared by every player of the premiere, so the
 * contest page and the canonical Records link report the same entry.
 */
export function usePremiereEngagement(premiere: PremiereEntry | undefined, signedIn: boolean, shown: boolean) {
  const elapsed = useRef(0), previous = useRef<number | null>(null), sent = useRef(false);
  const edition = premiere?.edition, entry = premiere?.entry;
  useEffect(() => {
    if (signedIn && shown && edition && entry !== undefined) void contests.act(edition, 'visit', { entry }).catch(() => undefined);
  }, [edition, entry, signedIn, shown]);
  return {
    onPlaying: (e: SyntheticEvent<HTMLMediaElement>) => { previous.current = e.currentTarget.currentTime; },
    onSeeking: () => { previous.current = null; },
    onPause: () => { previous.current = null; },
    onTimeUpdate: (e: SyntheticEvent<HTMLMediaElement>) => {
      const media = e.currentTarget, now = media.currentTime, delta = previous.current === null ? 0 : now - previous.current;
      previous.current = now;
      if (media.paused || media.seeking || delta <= 0 || delta > 1.5) return;
      elapsed.current += delta;
      if (signedIn && edition && entry !== undefined && !sent.current && elapsed.current >= 30) {
        sent.current = true;
        void contests.act(edition, 'listen', { entry }).catch(() => { sent.current = false; });
      }
    },
  };
}
