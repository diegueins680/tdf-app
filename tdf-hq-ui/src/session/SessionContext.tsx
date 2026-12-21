import { beginLogoutIntent, clearLogoutIntent, finishLogoutIntent, getLogoutRevision, hasLogoutIntent, subscribeLogoutIntent, trackLogoutRequest } from '../auth/logoutIntent';
import { logger } from '../utils/logger';
import type { ReactNode } from 'react';
import { createContext, useCallback, useContext, useEffect, useMemo, useRef, useState } from 'react';

import { loadSessionSnapshot, logoutSessionRequest, reconcileOnboardingProgress } from '../api/session';
import { captureReconciledFirstValue } from '../analytics/onboardingCompletionAnalytics';
import { advanceAuthSessionEpoch, AUTH_SESSION_EXPIRED_EVENT } from '../auth/authEvents';
import { reportClientError } from '../analytics/errorReporting';
import type { LocalePreferences } from '../api/preferences';
import { reconcileSessionPersonalData } from '../utils/sessionPersonalData';
import { retireLegacyDriveCredentials } from '../services/storageCredentials';

export interface SessionUser {
  username: string;
  displayName: string;
  roles: string[];
  apiToken?: string | null;
  modules?: string[];
  featureFlags?: string[];
  partyId?: number;
  preferences?: LocalePreferences;
}

export interface LoginOptions {
  remember?: boolean;
  refreshExistingSession?: boolean;
}

type SessionStorageScope = 'local' | 'session';

let currentSession: SessionUser | null = null;
let transientApiToken: string | null = null;

export interface SessionContextValue {
  session: SessionUser | null;
  loading: boolean;
  login: (user: SessionUser, options?: LoginOptions) => void;
  logout: () => void;
  setApiToken: (token: string | null) => void;
}

export const SESSION_STORAGE_KEY = 'tdf-hq-ui/session';

const SessionContext = createContext<SessionContextValue | undefined>(undefined);

const normalizeNonEmptyString = (value: unknown): string | null => {
  if (typeof value !== 'string') return null;
  const trimmed = value.trim();
  return trimmed === '' ? null : trimmed;
};

interface NormalizeStringArrayOptions {
  lowerCase?: boolean;
  dedupeCaseInsensitive?: boolean;
}

const normalizeStringArray = (
  value: unknown,
  options: NormalizeStringArrayOptions = {},
): string[] => {
  const { lowerCase = false, dedupeCaseInsensitive = false } = options;
  if (!Array.isArray(value)) return [];
  const seen = new Set<string>();
  const normalized: string[] = [];
  value.forEach((entry) => {
    if (typeof entry !== 'string') return;
    const trimmed = entry.trim();
    if (trimmed === '') return;
    const normalizedEntry = lowerCase ? trimmed.toLowerCase() : trimmed;
    const dedupeKey = dedupeCaseInsensitive ? normalizedEntry.toLowerCase() : normalizedEntry;
    if (seen.has(dedupeKey)) return;
    seen.add(dedupeKey);
    normalized.push(normalizedEntry);
  });
  return normalized;
};

const normalizeApiToken = (value: unknown): string | null => normalizeNonEmptyString(value);

const normalizePositivePartyId = (value: unknown): number | undefined => {
  if (typeof value === 'number') {
    return Number.isSafeInteger(value) && value > 0 ? value : undefined;
  }
  if (typeof value === 'string') {
    const trimmed = value.trim();
    if (!/^\d+$/.test(trimmed)) return undefined;
    const parsed = Number.parseInt(trimmed, 10);
    return Number.isSafeInteger(parsed) && parsed > 0 ? parsed : undefined;
  }
  return undefined;
};

const normalizeSessionUser = (
  value: {
    username: unknown;
    displayName?: unknown;
    roles?: unknown;
    apiToken?: unknown;
    modules?: unknown;
    featureFlags?: unknown;
    partyId?: unknown;
    preferences?: unknown;
  },
): SessionUser => {
  const username = normalizeNonEmptyString(value.username) ?? 'usuario';
  const displayName = normalizeNonEmptyString(value.displayName) ?? username;
  const roles = normalizeStringArray(value.roles, { lowerCase: true, dedupeCaseInsensitive: true });
  const modules = normalizeStringArray(value.modules, { lowerCase: true, dedupeCaseInsensitive: true });
  const featureFlags = normalizeStringArray(value.featureFlags, { dedupeCaseInsensitive: true });
  const apiToken = normalizeApiToken(value.apiToken);
  const partyId = normalizePositivePartyId(value.partyId);
  const preferences = value.preferences && typeof value.preferences === 'object'
    ? value.preferences as LocalePreferences
    : undefined;

  return {
    username,
    displayName,
    roles,
    ...(apiToken ? { apiToken } : {}),
    ...(modules.length > 0 ? { modules } : {}),
    ...(featureFlags.length > 0 ? { featureFlags } : {}),
    ...(partyId !== undefined ? { partyId } : {}),
    ...(preferences ? { preferences } : {}),
  };
};

const sanitizeSessionForStorage = (value: SessionUser): Omit<SessionUser, 'apiToken'> => {
  const normalized = normalizeSessionUser(value);
  const { apiToken: _apiToken, ...persisted } = normalized;
  return persisted;
};

export const parseStoredSession = (raw: string): SessionUser | null => {
  try {
    const parsed = JSON.parse(raw) as unknown;
    if (!parsed || typeof parsed !== 'object') return null;
    const value = parsed as Record<string, unknown>;
    const username = normalizeNonEmptyString(value['username']);
    if (!username) return null;
    const displayName = normalizeNonEmptyString(value['displayName']) ?? username;
    return normalizeSessionUser({
      username,
      displayName,
      roles: value['roles'],
      modules: value['modules'],
      featureFlags: value['featureFlags'],
      partyId: value['partyId'],
      preferences: value['preferences'],
    });
  } catch {
    return null;
  }
};

function readStoredSessionFrom(storage: Storage | undefined): SessionUser | null {
  if (!storage) return null;
  try {
    const raw = storage.getItem(SESSION_STORAGE_KEY);
    if (!raw) return null;
    const parsed = parseStoredSession(raw);
    if (!parsed) {
      storage.removeItem(SESSION_STORAGE_KEY);
      return null;
    }
    return parsed;
  } catch {
    return null;
  }
}

function readStoredSession(): { session: SessionUser | null; scope: SessionStorageScope } {
  if (typeof window === 'undefined' || hasLogoutIntent()) {
    currentSession = null;
    return { session: null, scope: 'local' };
  }

  const readAvailableStorage = (scope: 'sessionStorage' | 'localStorage') => {
    try {
      return readStoredSessionFrom(window[scope]);
    } catch {
      // Access to the storage object itself can throw in restricted contexts.
      return null;
    }
  };
  const fromSession = readAvailableStorage('sessionStorage');
  if (fromSession) {
    currentSession = fromSession;
    return { session: fromSession, scope: 'session' };
  }

  const fromLocal = readAvailableStorage('localStorage');
  currentSession = fromLocal;
  return { session: fromLocal, scope: 'local' };
}

function persistSession(value: SessionUser | null, scope: SessionStorageScope) {
  if (typeof window === 'undefined') return;
  try {
    window.localStorage.removeItem(SESSION_STORAGE_KEY);
    window.sessionStorage.removeItem(SESSION_STORAGE_KEY);
    if (!value) {
      return;
    }

    const serialized = JSON.stringify(sanitizeSessionForStorage(value));
    const target = scope === 'session' ? window.sessionStorage : window.localStorage;
    target.setItem(SESSION_STORAGE_KEY, serialized);
  } catch (error) {
    logger.warn('Failed to persist session', error);
  }
}

interface SessionProviderProps {
  children: ReactNode;
}

export const SESSION_BOOTSTRAP_TIMEOUT_MS = 12_000;

export function SessionProvider({ children }: SessionProviderProps) {
  const [initialStoredState] = useState(() => {
    retireLegacyDriveCredentials();
    return readStoredSession();
  });
  const [session, setSession] = useState<SessionUser | null>(initialStoredState.session);
  const [loading, setLoading] = useState(true);
  const [persistScope, setPersistScope] = useState<SessionStorageScope>(initialStoredState.scope);
  const sessionVersionRef = useRef(0);
  const adoptingLocalSession = useRef(false);
  const pendingLogoutTarget = useRef<{ revision: string; token: string | null } | null>(null);

  const updateSessionState = useCallback((next: SessionUser | null) => {
    reconcileSessionPersonalData(currentSession?.partyId, next?.partyId);
    currentSession = next;
    setSession(next);
  }, []);

  const clearLocalSessionState = useCallback(() => {
    sessionVersionRef.current += 1;
    advanceAuthSessionEpoch();
    setLoading(false);
    updateSessionState(null);
    transientApiToken = null;
    pendingLogoutTarget.current = null;
  }, [updateSessionState]);

  useEffect(() => {
    persistSession(session, persistScope);
  }, [session, persistScope]);

  useEffect(() => {
    if (typeof window === 'undefined') return undefined;
    const handleAuthExpired = () => {
      clearLocalSessionState();
    };
    window.addEventListener(AUTH_SESSION_EXPIRED_EVENT, handleAuthExpired);
    return () => {
      window.removeEventListener(AUTH_SESSION_EXPIRED_EVENT, handleAuthExpired);
    };
  }, [clearLocalSessionState]);

  useEffect(() => {
    let revision = getLogoutRevision();
    return subscribeLogoutIntent(() => {
      const next = getLogoutRevision();
      // A different document may already have cleared its logout intent by
      // logging in again before this tab receives either storage event. Any
      // unseen auth revision invalidates our old account/cache occurrence.
      if (next !== revision && !adoptingLocalSession.current) clearLocalSessionState();
      revision = next;
    });
  }, [clearLocalSessionState]);

  useEffect(() => {
    if (hasLogoutIntent()) {
      clearLocalSessionState();
      return undefined;
    }
    let cancelled = false;
    const versionAtStart = sessionVersionRef.current;

    // A stalled request on a flaky mobile network must not keep every
    // protected route (and /login) on a loading state indefinitely.
    const controller = typeof AbortController === 'undefined' ? null : new AbortController();
    const timeout = controller
      ? setTimeout(() => controller.abort(), SESSION_BOOTSTRAP_TIMEOUT_MS)
      : null;

    void (async () => {
      try {
        const snapshot = await loadSessionSnapshot(controller ? { signal: controller.signal } : {});
        if (cancelled || hasLogoutIntent() || versionAtStart !== sessionVersionRef.current) return;

        advanceAuthSessionEpoch();
        if (!snapshot) {
          updateSessionState(null);
          return;
        }

        setSession((prev) => {
          const next = normalizeSessionUser({
            username: snapshot.username,
            displayName: snapshot.displayName,
            roles: snapshot.roles,
            modules: snapshot.modules,
            featureFlags: snapshot.featureFlags,
            partyId: snapshot.partyId,
            preferences: snapshot.preferences,
            apiToken: prev?.apiToken,
          });
          reconcileSessionPersonalData(prev?.partyId, next.partyId);
          currentSession = next;
          return next;
        });
      } catch (error) {
        if (cancelled || versionAtStart !== sessionVersionRef.current) return;
        // Keep the stored session; the server stays authoritative on the
        // next request (401 clears it through AUTH_SESSION_EXPIRED_EVENT).
        logger.warn('Failed to bootstrap session from server', error);
        reportClientError('session_bootstrap', error, {
          timed_out: controller?.signal.aborted ?? false,
          had_stored_session: Boolean(currentSession),
        });
      } finally {
        if (timeout) clearTimeout(timeout);
        if (!cancelled && versionAtStart === sessionVersionRef.current) {
          setLoading(false);
        }
      }
    })();

    return () => {
      cancelled = true;
      if (timeout) clearTimeout(timeout);
    };
  }, [clearLocalSessionState, updateSessionState]);

  const login = useCallback((user: SessionUser, options?: LoginOptions) => {
    const next = normalizeSessionUser(user);
    if (options?.refreshExistingSession) {
      // Role grants do not create another credential occurrence. Keep the
      // current party's drafts and do not log out its other tabs.
      if (hasLogoutIntent() || currentSession?.partyId == null
        || next.partyId !== currentSession.partyId
        || normalizeApiToken(next.apiToken) !== normalizeApiToken(currentSession.apiToken)) return;
    } else {
      // This document adopts the authenticated result below. Remote revisions
      // still invalidate their old scopes; never reconcile through null here.
      adoptingLocalSession.current = true;
      try { clearLogoutIntent(); } finally { adoptingLocalSession.current = false; }
    }
    pendingLogoutTarget.current = null;
    sessionVersionRef.current += 1;
    advanceAuthSessionEpoch();
    setPersistScope(options?.remember === false ? 'session' : 'local');
    setLoading(false);
    updateSessionState(next);
    transientApiToken = null;
  }, [updateSessionState]);

  const logout = useCallback(() => {
    const apiToken = getStoredSessionToken() ?? pendingLogoutTarget.current?.token ?? null;
    const revision = beginLogoutIntent();
    clearLocalSessionState();
    // Retain only in memory and only for revocation; never restore it as login.
    pendingLogoutTarget.current = { revision, token: apiToken };
    const request = logoutSessionRequest(apiToken ?? undefined).then(() => {
      finishLogoutIntent(revision, true);
      if (pendingLogoutTarget.current?.revision === revision) pendingLogoutTarget.current = null;
    }, () => {
      finishLogoutIntent(revision, false);
      logger.warn('Server sign-out is unconfirmed');
    });
    trackLogoutRequest(request);
  }, [clearLocalSessionState]);

  const setApiToken = useCallback((token: string | null) => {
    sessionVersionRef.current += 1;
    advanceAuthSessionEpoch();
    const normalized = normalizeApiToken(token);

    setSession((prev) => {
      if (!prev) {
        currentSession = prev;
        return prev;
      }
      const updatedSession = normalized
        ? { ...prev, apiToken: normalized }
        : { ...prev, apiToken: undefined };
      currentSession = updatedSession;
      return updatedSession;
    });
  }, []);

  // Identify the user in analytics whenever the session changes. Reset on
  // logout so the next user does not inherit the previous distinct id.
  useEffect(() => {
    const partyId = session?.partyId;
    let cancelled = false;
    void import('../analytics/posthog')
      .then(({ getAnalyticsClient }) => {
        if (cancelled) return;
        const analytics = getAnalyticsClient();
        if (!analytics.ready) return;
        if (partyId != null) analytics.identify(String(partyId));
        else analytics.reset();
      })
      .catch(() => undefined);
    return () => {
      cancelled = true;
    };
  }, [session]);

  useEffect(() => {
    const partyId = session?.partyId;
    if (partyId == null) return undefined;
    const apiToken = session?.apiToken ?? undefined;
    const versionAtStart = sessionVersionRef.current;
    let cancelled = false;
    let inFlight: Promise<void> | null = null;
    const ownsSession = () => !cancelled
      && versionAtStart === sessionVersionRef.current
      && currentSession?.partyId === partyId;

    const reconcile = (): Promise<void> => {
      if (!ownsSession()) return Promise.resolve();
      if (inFlight) return inFlight;
      inFlight = reconcileOnboardingProgress(apiToken)
        .then(async (result) => {
          if (!ownsSession()) return;
          const { getAnalyticsClient } = await import('../analytics/posthog');
          if (!ownsSession()) return;
          captureReconciledFirstValue(getAnalyticsClient(), partyId, result);
        })
        .catch((error) => {
          if (!ownsSession()) return;
          logger.warn('Failed to reconcile onboarding progress', error);
        })
        .finally(() => { inFlight = null; });
      return inFlight;
    };
    const handleOnline = () => { void reconcile(); };

    void reconcile();
    window.addEventListener('online', handleOnline);

    return () => {
      cancelled = true;
      window.removeEventListener('online', handleOnline);
    };
  }, [session?.apiToken, session?.partyId]);

  const value = useMemo<SessionContextValue>(
    () => ({ session, loading, login, logout, setApiToken }),
    [session, loading, login, logout, setApiToken],
  );

  return <SessionContext.Provider value={value}>{children}</SessionContext.Provider>;
}

export function useOptionalSession(): SessionContextValue | undefined {
  return useContext(SessionContext);
}

export function useSession(): SessionContextValue {
  const context = useContext(SessionContext);
  if (!context) {
    throw new Error('useSession must be used within a SessionProvider');
  }
  return context;
}

/**
 * Whether the current sign-in is kept on this device after the tab closes.
 * A sign-in made without "remember me" lives only in sessionStorage.
 */
export function isSessionRemembered(): boolean {
  if (typeof window === 'undefined') return true;
  try {
    return window.sessionStorage.getItem(SESSION_STORAGE_KEY) === null;
  } catch {
    return true;
  }
}

export function getStoredSessionToken(): string | null {
  if (hasLogoutIntent()) return null;
  if (currentSession?.apiToken) {
    return currentSession.apiToken;
  }
  return transientApiToken;
}

export function getActiveSession(): SessionUser | null {
  return currentSession;
}

export function setTransientApiToken(token: string | null | undefined): void {
  const normalized = normalizeApiToken(token);
  if (normalized !== transientApiToken) advanceAuthSessionEpoch();
  transientApiToken = normalized;
}
