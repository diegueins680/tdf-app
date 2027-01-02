import type { ProductionDesk } from './ProductionStudio';
import { get, post } from '../../api/client';
import { resolveApiBase } from '../../config/apiBase';

export interface Recording {
  id: number; artist: number; song: string; genre: string; media: string; media_type: string;
}
export interface Ranked extends Recording {
  position: number; points: number; fans: number; reactions: number; artist_name: string;
  winner: boolean; reason: string | null; credits: string; session_path: string | null;
}
export interface Contest {
  title: string; venue: string; showDate: string; genres: string[]; opens: string; closes: string;
  feeMinor: number; asOf: string; terms: string; eventId: number | null; tierId: number | null;
  registrationStarts: string; registrationEnds: string;
  openCall?: { announcement: string; recordingStarts: string; recordingEnds: string; finalistLimit: number; board?: FanBoard | null; result?: ContestResult | null;
    jury?: PublicJuror[]; jurySize?: number } | null;
  ranking: Ranked[]; phase: 'draft' | 'registration' | 'admission' | 'upcoming' | 'voting' | 'closed';
}
export interface Entry extends Recording {
  checkoutKey:string|null; approved: boolean; name: string; credits: string; payment: string | null;
  verified: boolean; orderId: number | null; members: number[];
}
export interface Application extends Recording {
  mine: boolean; name: string; credits: string; withdrawn: boolean; contactName: string; contactPhone: string; city: string;
  links: string[]; lineup: string[]; hasMinors: boolean; updatedAt: string; shortlisted?: boolean; reviewNote?: string;
  paid?: boolean; orderId?: number | null; payment?: string | null; paymentFinal?: boolean; feeExempt?: boolean;
}
export interface OpenCallDesk { staff: boolean; director: boolean; draftTerms: string | null; applications: Application[] }
export interface FanBoardRow { entry: number; artist: number; name: string; points: number; supporters: number; members: number; fanScore: number }
export interface FanBoard { provisional: boolean; opensAt: string; closesAt: string; rows: FanBoardRow[] }
export interface FanSupport { entry: number; member: boolean; reacted: number; commented: number; points: number }
export interface FanSupporter extends FanSupport { fan: number; name: string }
export interface FanDesk { mine: FanSupport[]; supporters: FanSupporter[] | null; excluded: { entry: number; fan: number; name: string }[] | null }
export interface ResultRow { entry: number; artist: number; name: string; fanScore: number; juryScore: number; final: number; members: number; position: number }
export interface ContestResult { winner: number; name: string; reason: string; rows: ResultRow[]; tied: number[]; passed: { entry: number; reason: string }[]; announcedAt: string }
export interface PublicJuror { artist: number; name: string; photo: string | null; since: string }
export interface JuryInvitationStatus { ready: boolean; seated: boolean; withdrawn: boolean; waiting: number }
export interface JuryInvite {
  id: number; name: string; handle: string; createdAt: string; acceptedBy: number | null; acceptedName: string | null;
  acceptedAt: string | null; readyAt: string | null; declinedAt: string | null; revokedAt: string | null; withdrawnAt: string | null; seated: boolean;
}
export interface JuryMark { score: number | null; abstained: boolean; note: string }
export interface JuryFinalist { entry: number; artist: number; name: string; song: string; media: string; media_type: string; links: string[]; conflict: boolean; mine: JuryMark | null }
export interface JuryDesk {
  juror: boolean; complete: boolean; announced: boolean; finalists: JuryFinalist[] | null; size: number;
  invitation: JuryInvitationStatus | null; invites: JuryInvite[] | null;
  jurors: { party: number; name: string; marked: number }[] | null; preview: ResultRow[] | null;
}
export interface FanIdentity { google: boolean; whatsapp: boolean; code: string | null; expiresAt: string | null; problem: 'phone-in-use' | null }
export interface Desk {
  openCall?: OpenCallDesk | null;
  identity?: FanIdentity | null;
  fans?: FanDesk | null;
  jury?: JuryDesk | null;
  studio?: ProductionDesk | null;
  entries: Entry[]; supported: number[];
  cohorts: {id:number; song:string; acquired:number; retained:number|null; returned:number|null; listened:number|null}[];
  observations: { id: number; reason: string; resolution: string | null }[];
}
export const contests = {
  page: (key: string) => get<Contest>(`/contests/${encodeURIComponent(key)}`),
  desk: (key: string) => get<Desk>(`/contests/${encodeURIComponent(key)}/desk`, { cache: 'no-store' }),
  act: (key: string, action: string, body: Record<string, unknown>) =>
    post<{ saved: boolean; token?: string; invite?: number }>(`/contests/${encodeURIComponent(key)}/${action}`, body),
};
const ext: Record<string, string> = {
  'audio/mpeg': 'mp3', 'audio/mp3': 'mp3', 'audio/wav': 'wav', 'audio/x-wav': 'wav',
  'audio/ogg': 'ogg', 'audio/flac': 'flac', 'audio/mp4': 'm4a', 'audio/x-m4a': 'm4a',
  'video/mp4': 'mp4', 'video/webm': 'webm',
};
export function recordingUrl(r: Pick<Recording, 'media' | 'media_type'>) {
  return `${resolveApiBase().replace(/\/$/, '')}/assets/serve/content/${r.media}.${ext[r.media_type]}`;
}
export const genreName = (code: string) => ({ electronic: 'Electrónica', 'hip-hop': 'Hip-hop' })[code]
  ?? code.charAt(0).toUpperCase() + code.slice(1);
export const localTime = (iso: string) => new Date(iso).toLocaleString('es-EC', { timeZone: 'America/Guayaquil' });

export function textField(form: FormData, name: string) {
  const value = form.get(name);
  return typeof value === 'string' ? value.trim() : '';
}

const uploadKeys = new WeakMap<File, string>();
export function contestUploadKey(file: File): string {
  const previous = uploadKeys.get(file);
  if (previous) return previous;
  const key = Array.from(crypto.getRandomValues(new Uint8Array(32)), b => b.toString(16).padStart(2, '0')).join('');
  uploadKeys.set(file, key);
  return key;
}
