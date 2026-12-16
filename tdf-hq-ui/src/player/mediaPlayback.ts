// Each renderer takes the same playback slot before starting or resolving media.
let active: { owner: object; stop: () => void } | null = null;
let channel: BroadcastChannel | undefined;
let clock = 0;
let latestTab = '';
const tab = typeof crypto !== 'undefined' && crypto.randomUUID ? crypto.randomUUID() : Math.random().toString(36);

export function pauseActiveMedia() {
  const previous = active;
  active = null;
  previous?.stop();
}

export function claimMedia(owner: object, stop: () => void) {
  if (active?.owner === owner) {
    active.stop = stop;
    return;
  }
  pauseActiveMedia();
  active = { owner, stop };
  latestTab = tab;
  clock = Math.max(Date.now(), clock + 1);
  channel?.postMessage({ clock, tab });
}

// Renderers that share one element (radio and music use the same <audio>) pass the
// stop callback they claimed with, so a later claim on that element survives.
export function releaseMedia(owner: object, stop?: () => void) {
  if (active?.owner === owner && (!stop || active.stop === stop)) active = null;
}

export function ownsMedia(owner: object) {
  return active?.owner === owner;
}

export function installMediaPlayback() {
  const capturePlay = (event: Event) => {
    const media = event.target;
    if (!(media instanceof HTMLMediaElement) || media.paused || ownsMedia(media)) return;
    // A superseded managed play() may deliver its DOM event after another claim.
    if (media.hasAttribute('data-managed-playback')) { media.pause(); return; }
    claimMedia(media, () => media.pause());
  };
  document.addEventListener('play', capturePlay, true);
  try {
    if (typeof window.BroadcastChannel === 'function') {
      channel = new window.BroadcastChannel('tdf-media-playback');
      channel.onmessage = ({ data }) => {
        if (!data || !Number.isSafeInteger(data.clock) || typeof data.tab !== 'string') return;
        if (data.clock < clock || (data.clock === clock && data.tab <= latestTab)) return;
        clock = data.clock;
        latestTab = data.tab;
        pauseActiveMedia();
      };
    }
  } catch { /* Same-page ownership also works when browser messaging is unavailable. */ }
  return () => {
    document.removeEventListener('play', capturePlay, true);
    channel?.close();
    channel = undefined;
    pauseActiveMedia();
  };
}
