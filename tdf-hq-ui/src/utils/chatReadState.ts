import type { ChatThreadDTO } from '../api/types';
import { hasImpossibleIsoCalendarDate } from './isoDate';

export const CHAT_READ_STATE_STORAGE_KEY = 'tdf-chat-last-seen-v1';
export const CHAT_READ_STATE_EVENT = 'tdf-chat-read-state';

export type ChatReadMap = Record<string, string>;

const parsePositiveSafeThreadId = (value: unknown): number | null => {
  if (typeof value !== 'number') return null;
  if (!Number.isSafeInteger(value) || value <= 0) return null;
  return value;
};

const normalizeThreadIdKey = (value: string): string | null => {
  if (!/^\d+$/.test(value)) return null;
  const parsed = Number.parseInt(value, 10);
  return parsePositiveSafeThreadId(parsed) === null ? null : String(parsed);
};

const parseDateMs = (value: string | null | undefined): number | null => {
  const trimmed = value?.trim();
  if (!trimmed) return null;
  if (hasImpossibleIsoCalendarDate(trimmed)) return null;
  const parsed = new Date(trimmed);
  const ms = parsed.getTime();
  return Number.isNaN(ms) ? null : ms;
};

// Unscoped storage remains readable only by explicit legacy callers. Do not copy
// it into an account: its owner cannot be established on a shared device.
const storageKey = (partyId?: number) => partyId === undefined
  ? CHAT_READ_STATE_STORAGE_KEY : `${CHAT_READ_STATE_STORAGE_KEY}:party:${partyId}`;

const readStorage = (partyId?: number): ChatReadMap => {
  if (typeof window === 'undefined') return {};
  try {
    const raw = window.localStorage.getItem(storageKey(partyId));
    if (!raw) return {};
    const parsed = JSON.parse(raw) as unknown;
    if (!parsed || typeof parsed !== 'object') return {};
    const next: ChatReadMap = {};
    Object.entries(parsed as Record<string, unknown>).forEach(([key, value]) => {
      if (typeof value !== 'string') return;
      const normalizedKey = normalizeThreadIdKey(key);
      if (!normalizedKey) return;
      if (parseDateMs(value) === null) return;
      next[normalizedKey] = value;
    });
    return next;
  } catch {
    return {};
  }
};

const writeStorage = (map: ChatReadMap, partyId?: number) => {
  if (typeof window === 'undefined') return;
  try {
    window.localStorage.setItem(storageKey(partyId), JSON.stringify(map));
  } catch {
    // ignore storage write issues
  }
};

export const loadChatReadMap = (partyId?: number): ChatReadMap => readStorage(partyId);

export const getThreadLastSeenAt = (map: ChatReadMap, threadId: number): string | null => {
  const normalizedThreadId = parsePositiveSafeThreadId(threadId);
  if (normalizedThreadId === null) return null;
  return map[String(normalizedThreadId)] ?? null;
};

export const markThreadSeen = (threadId: number, lastSeenAt: string, partyId?: number) => {
  if (typeof window === 'undefined') return;
  const normalizedThreadId = parsePositiveSafeThreadId(threadId);
  if (normalizedThreadId === null) return;
  if (parseDateMs(lastSeenAt) === null) return;
  const map = readStorage(partyId);
  const key = String(normalizedThreadId);
  const prevMs = parseDateMs(map[key]);
  const nextMs = parseDateMs(lastSeenAt);
  if (nextMs === null) return;
  if (prevMs !== null && nextMs <= prevMs) return;
  map[key] = lastSeenAt;
  writeStorage(map, partyId);
  window.dispatchEvent(new Event(CHAT_READ_STATE_EVENT));
};

export const isThreadUnread = (thread: ChatThreadDTO, map: ChatReadMap, partyId?: number | null): boolean => {
  if (thread.ctOtherPartyId === partyId) return false;
  const threadId = parsePositiveSafeThreadId(thread.ctThreadId);
  if (threadId === null) return false;
  const lastMessageAtMs = parseDateMs(thread.ctLastMessageAt);
  if (lastMessageAtMs === null) return false;
  const lastSeenAt = getThreadLastSeenAt(map, threadId);
  const lastSeenAtMs = parseDateMs(lastSeenAt);
  if (lastSeenAtMs === null) return true;
  return lastMessageAtMs > lastSeenAtMs;
};

export const countUnreadThreads = (threads: ChatThreadDTO[], map: ChatReadMap, partyId?: number | null): number => {
  return threads.reduce((acc, thread) => (isThreadUnread(thread, map, partyId) ? acc + 1 : acc), 0);
};

export const subscribeToChatReadState = (onChange: () => void, partyId?: number): (() => void) => {
  if (typeof window === 'undefined') return () => undefined;
  const handle = () => onChange();
  const handleStorage = (event: StorageEvent) => {
    // `localStorage.clear()` dispatches a storage event with `key === null`.
    if (event.key === null || event.key === storageKey(partyId)) onChange();
  };
  window.addEventListener(CHAT_READ_STATE_EVENT, handle);
  window.addEventListener('storage', handleStorage);
  return () => {
    window.removeEventListener(CHAT_READ_STATE_EVENT, handle);
    window.removeEventListener('storage', handleStorage);
  };
};
