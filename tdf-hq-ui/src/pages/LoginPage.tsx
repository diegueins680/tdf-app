import { getLogoutRevision, getLogoutStatus, hasLogoutIntent, ownsLogoutRevision, subscribeLogoutIntent } from '../auth/logoutIntent';
import { AuthRequestError, authErrorMessage } from '../utils/authErrorMessage';
import { logger } from '../utils/logger';
import { useCallback, useEffect, useMemo, useRef, useState, useSyncExternalStore, type FormEvent } from 'react';
import {
  Alert,
  Autocomplete,
  Box,
  Button,
  Checkbox,
  Chip,
  CircularProgress,
  Container,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  Divider,
  FormControlLabel,
  IconButton,
  InputAdornment,
  Link,
  Paper,
  Stack,
  TextField,
  Tooltip,
  Typography,
  useMediaQuery,
} from '@mui/material';
import { alpha, useTheme } from '@mui/material/styles';
import { useMutation, useQuery } from '@tanstack/react-query';
import { Trans, useTranslation } from 'react-i18next';
import DarkModeIcon from '@mui/icons-material/DarkMode';
import LightModeIcon from '@mui/icons-material/LightMode';
import VisibilityIcon from '@mui/icons-material/Visibility';
import VisibilityOffIcon from '@mui/icons-material/VisibilityOff';
import { Navigate, useNavigate, Link as RouterLink, useLocation } from 'react-router-dom';
import { type SessionUser, useSession } from '../session/SessionContext';
import { useThemeMode } from '../theme/AppThemeProvider';
import { useDocumentTitle } from '../hooks/useDocumentTitle';
import { googleLoginRequest, loginRequest, requestPasswordReset, signupRequest } from '../api/auth';
import { Meta } from '../api/meta';
import { loadSessionSnapshot, redeemArtistInvitation } from '../api/session';
import { Fans } from '../api/fans';
import { buildSignupPayload, deriveEffectiveRoles } from '../utils/roles';
import { parsePositiveSafeInt } from '../utils/ids';
import { parseGoogleIdToken } from '../utils/googleIdToken';
import {
  readArtistInvitation,
  readOnboardingIntent,
  readSafeRedirectPath,
  resolvePostAuthPath,
  type OnboardingIntent,
} from '../utils/loginRouting';
import { useAnalytics } from '../analytics/useAnalytics';
import { captureGrowthEvent } from '../analytics/growthAttribution';
import { deriveSignupDisplayName, validateSignupFields } from '../utils/signupFields';
import { reportClientError } from '../analytics/errorReporting';
import { env } from '../utils/env';
import { InAppBrowserNotice, useInAppBrowser } from '../components/InAppBrowserNotice';
import { isDesktopShell } from '../desktop/shell';
import { persistOnboardingIntentWithRetry } from '../session/onboardingIntentRecovery';

const ACCOUNT_TERMS_VERSION = 'tdf-account-terms-v1';
const GOOGLE_SIGNUP_CONSENT_REQUIRED_ERROR =
  'Accept the terms and privacy policy through the signup flow before creating a Google account';

export const isGoogleSignupConsentRequiredError = (error: unknown): boolean =>
  error instanceof Error && error.message.trim() === GOOGLE_SIGNUP_CONSENT_REQUIRED_ERROR;

// The server refuses to create a second account for an email that already
// signs in to TDF; the only way forward is connecting that account.
const GOOGLE_EMAIL_IN_USE_ERROR =
  'Ya existe una cuenta TDF con este correo. Inicia sesión con tu contraseña para conectar Google.';

export const isGoogleEmailInUseError = (error: unknown): boolean =>
  error instanceof Error && error.message.trim() === GOOGLE_EMAIL_IN_USE_ERROR;

// The open transition can finish after the user has already moved into a
// field (slow phones). Focusing email then would route typed passwords into it.
export const focusSignupEmailUnlessFieldActive = (
  dialogNode: HTMLElement,
  emailInput: HTMLInputElement | null,
): void => {
  const active = document.activeElement;
  if (active instanceof HTMLElement && dialogNode.contains(active) && active.matches('input, textarea, select')) {
    return;
  }
  emailInput?.focus();
};

const ONBOARDING_INTENT_LABELS: Record<OnboardingIntent, string> = {
  events: 'authEntry.intentEvents',
  follow_artists: 'authEntry.intentFollow',
  artist_profile: 'authEntry.intentArtist',
  internships: 'authEntry.intentIntern',
  learning: 'authEntry.intentLearning',
  professional_tools: 'authEntry.intentPro',
};

declare global {
  interface Window {
    google?: {
      accounts?: {
        id?: {
          initialize: (options: Record<string, unknown>) => void;
          renderButton: (element: HTMLElement, options: Record<string, unknown>) => void;
          prompt: (callback?: (notification: unknown) => void) => void;
        };
      };
    };
  }
}

const secondaryActionSx = {
  textTransform: 'none',
  px: 0.5,
  minWidth: 0,
  fontSize: '0.8125rem',
  fontWeight: 500,
  color: 'rgba(248,250,252,0.78)',
  textDecoration: 'underline',
  textUnderlineOffset: '3px',
  '&:hover': { textDecoration: 'underline', color: '#f8fafc' },
} as const;

const GOOGLE_SCRIPT_SRC = 'https://accounts.google.com/gsi/client';
let googleScriptPromise: Promise<void> | null = null;

const GOOGLE_SCRIPT_ERROR_MESSAGE = 'No se pudo cargar Google Sign-In.';

const createGoogleScriptPromise = () =>
  new Promise<void>((resolve, reject) => {
    if (typeof window === 'undefined') {
      resolve();
      return;
    }

    const watchScript = (script: HTMLScriptElement) => {
      const cleanup = () => {
        script.removeEventListener('load', onLoad);
        script.removeEventListener('error', onError);
      };
      const onLoad = () => {
        script.dataset['loaded'] = 'true';
        cleanup();
        resolve();
      };
      const onError = () => {
        script.dataset['loaded'] = 'error';
        cleanup();
        script.remove();
        reject(new Error(GOOGLE_SCRIPT_ERROR_MESSAGE));
      };
      script.addEventListener('load', onLoad, { once: true });
      script.addEventListener('error', onError, { once: true });
    };

    const existing = document.querySelector<HTMLScriptElement>(`script[src="${GOOGLE_SCRIPT_SRC}"]`);
    if (existing) {
      if (existing.dataset['loaded'] === 'true' || Boolean(window.google?.accounts?.id)) {
        existing.dataset['loaded'] = 'true';
        resolve();
        return;
      }
      if (existing.dataset['loaded'] !== 'error') {
        watchScript(existing);
        return;
      }
      existing.remove();
    }
    const script = document.createElement('script');
    script.src = GOOGLE_SCRIPT_SRC;
    script.async = true;
    script.defer = true;
    script.dataset['loaded'] = 'false';
    watchScript(script);
    document.head.appendChild(script);
  });

const loadGoogleScript = () => {
  googleScriptPromise ??= createGoogleScriptPromise().catch((error) => {
    googleScriptPromise = null;
    throw error;
  });
  return googleScriptPromise;
};

export default function LoginPage({ onAuthenticated }: { onAuthenticated?: () => void } = {}) {
  const { t, i18n } = useTranslation();
  const servicePreparingMessage = t('authEntry.servicePreparing');
  const [identifier, setIdentifier] = useState('');
  const [password, setPassword] = useState('');
  const [showPassword, setShowPassword] = useState(false);
  const [showSignupPassword, setShowSignupPassword] = useState(false);
  const [rememberDevice, setRememberDevice] = useState(true);
  const [formError, setFormError] = useState<string | null>(null);
  const [resetDialogOpen, setResetDialogOpen] = useState(false);
  const [googleLinkToken, setGoogleLinkToken] = useState<string | null>(null);
  const [googleLinkAccount, setGoogleLinkAccount] = useState({ username: '', password: '' });
  const [googleLinkOnly, setGoogleLinkOnly] = useState(false);
  const [resetEmail, setResetEmail] = useState('');
  const [resetEmailError, setResetEmailError] = useState<string | null>(null);
  const resetEmailInput = useRef<HTMLInputElement>(null);
  const [signupDialogOpen, setSignupDialogOpen] = useState(false);
  const [signupForm, setSignupForm] = useState({
    firstName: '',
    lastName: '',
    email: '',
    phone: '',
    password: '',
  });
  const [signupIntent, setSignupIntent] = useState<OnboardingIntent | null>(null);
  const [signupFieldErrors, setSignupFieldErrors] = useState<{ email?: string; password?: string }>({});
  const [googleCreating, setGoogleCreating] = useState(false);
  const [claimArtistId, setClaimArtistId] = useState<number | null>(null);
  const [signupFeedback, setSignupFeedback] = useState<{ type: 'success' | 'error' | 'info'; message: string } | null>(null);
  const { session, loading, login, logout } = useSession();
  const logoutStatus = useSyncExternalStore(subscribeLogoutIntent, getLogoutStatus, () => 'cleared' as const);
  const navigate = useNavigate();
  const location = useLocation();
  const artistInvitation = useMemo(() => readArtistInvitation(location.search), [location.search]);
  const analytics = useAnalytics();
  const passwordHint = t('authEntry.signupPasswordHint');
  const googleClientId = env.read('VITE_GOOGLE_CLIENT_ID') ?? '';
  // Social in-app browsers (Instagram, Facebook…) cannot complete Google
  // Sign-In with passkeys, so there we offer the system browser instead.
  const inAppBrowser = useInAppBrowser();
  // Google Identity Services rejects embedded shells; the desktop app signs in
  // with TDF credentials only (see tdf-desktop/docs/limitations).
  const desktopShell = isDesktopShell();
  const googleButtonRef = useRef<HTMLDivElement | null>(null);
  const googleSignupButtonRef = useRef<HTMLDivElement | null>(null);
  const identifierInputRef = useRef<HTMLInputElement | null>(null);
  const signupEmailInputRef = useRef<HTMLInputElement | null>(null);
  const signupPasswordInputRef = useRef<HTMLInputElement | null>(null);
  const googleInitRef = useRef(false);
  const googleCredentialHandlerRef = useRef<(response: { credential?: string }) => void | Promise<void>>(
    () => undefined,
  );
  const [googleButtonWidth, setGoogleButtonWidth] = useState(320);
  const [googleStatus, setGoogleStatus] = useState<string | null>(null);
  const [googleError, setGoogleError] = useState<string | null>(null);
  const textFieldSx = useMemo(
    () => ({
      '& .MuiInputLabel-root': {
        color: 'rgba(248,250,252,0.75)',
        '&.Mui-focused': { color: '#f8fafc' },
      },
      '& .MuiOutlinedInput-root': {
        bgcolor: 'rgba(255,255,255,0.05)',
        borderRadius: 2,
        color: '#f8fafc',
        '& fieldset': { borderColor: 'rgba(255,255,255,0.18)' },
        '&:hover fieldset': { borderColor: 'rgba(255,255,255,0.3)' },
        '&.Mui-focused fieldset': {
          borderColor: '#8ab4ff',
          boxShadow: '0 0 0 1px rgba(138,180,255,0.4)',
        },
      },
      '& .MuiFormHelperText-root': { color: 'rgba(248,250,252,0.78)' },
      '& .MuiInputBase-input::placeholder': { color: 'rgba(248,250,252,0.6)' },
    }),
    [],
  );

  const buildResolvedSession = useCallback(async (fallback: SessionUser): Promise<SessionUser> => {
    try {
      const snapshot = await loadSessionSnapshot();
      if (!snapshot) return fallback;
      return {
        username: snapshot.username,
        displayName: snapshot.displayName,
        roles: Array.from(new Set((snapshot.roles ?? []).map((role) => role.toLowerCase()))),
        modules: snapshot.modules,
        partyId: snapshot.partyId,
        apiToken: fallback.apiToken,
      };
    } catch (error) {
      logger.warn('Authenticated session snapshot could not load', error);
      return fallback;
    }
  }, []);
  const resolveAuthenticatedSession = useCallback(async (fallback: SessionUser): Promise<SessionUser> => {
    if (!artistInvitation) return buildResolvedSession(fallback);
    const snapshot = await redeemArtistInvitation(artistInvitation, fallback.apiToken);
    return {
      username: snapshot.username,
      displayName: snapshot.displayName,
      roles: Array.from(new Set((snapshot.roles ?? []).map((role) => role.toLowerCase()))),
      modules: snapshot.modules,
      partyId: snapshot.partyId,
      apiToken: fallback.apiToken,
    };
  }, [artistInvitation, buildResolvedSession]);
  const theme = useTheme();
  const focusColor = theme.palette.primary.main;
  const focusOnWhite = theme.palette.mode === 'light' ? theme.palette.primary.dark : theme.palette.primary.contrastText;
  const dialogFieldSx = useMemo(
    () => ({
      '& .MuiInputLabel-root': {
        color: '#334155',
        '&.MuiInputLabel-shrink': {
          bgcolor: '#ffffff',
          color: '#0f172a',
          px: 0.5,
        },
        // The shrunk label sits on a white chip in both modes.
        '&.Mui-focused': { color: focusOnWhite },
      },
      '& .MuiOutlinedInput-root': {
        bgcolor: '#ffffff',
        color: '#0f172a',
        '& fieldset': { borderColor: 'rgba(15,23,42,0.25)' },
        '&:hover fieldset': { borderColor: 'rgba(15,23,42,0.45)' },
        '&.Mui-focused fieldset': {
          borderColor: focusColor,
          boxShadow: `0 0 0 1px ${alpha(focusColor, 0.35)}`,
        },
      },
      '& .MuiFormHelperText-root': { color: 'text.secondary' },
      '& .MuiInputBase-input::placeholder': { color: 'rgba(15,23,42,0.45)', opacity: 1 },
    }),
    [focusColor, focusOnWhite],
  );

  const { mode, toggleMode } = useThemeMode();
  const isMobile = useMediaQuery('(max-width:600px)');
  const loginMutation = useMutation({
    mutationFn: (payload: { username: string; password: string }) => loginRequest(payload),
  });
  const googleLoginMutation = useMutation({
    mutationFn: googleLoginRequest,
  });
  const resetMutation = useMutation({
    mutationFn: (email: string) => requestPasswordReset(email, redirectPath, i18n.resolvedLanguage ?? i18n.language),
  });
  const signupMutation = useMutation({
    mutationFn: signupRequest,
  });
  const healthQuery = useQuery({
    queryKey: ['meta', 'health', 'login'],
    queryFn: Meta.health,
    staleTime: 0,
    retry: 1,
    refetchInterval: (query) => {
      const status = String(query.state.data?.status ?? '').toLowerCase();
      return status === 'ok' ? false : 5000;
    },
  });
  const redirectPath = useMemo(() => {
    return readSafeRedirectPath(location.search);
  }, [location.search]);
  const requestedIntent = useMemo(() => readOnboardingIntent(location.search), [location.search]);
  const serviceStatus = String(healthQuery.data?.status ?? '').toLowerCase();
  const serviceChecking = healthQuery.isLoading && !healthQuery.data;
  const servicePreparing = serviceChecking || (serviceStatus !== '' && serviceStatus !== 'ok');
  const googleSlotVisible = Boolean(googleClientId) && !servicePreparing && !desktopShell && !inAppBrowser;
  useDocumentTitle(t('authEntry.signIn'));
  const loginDisabled = loginMutation.isPending || servicePreparing;

  const signupPreset = useMemo(() => {
    const params = new URLSearchParams(location.search);
    const intent = readOnboardingIntent(location.search);
    const openSignup = params.get('recover') !== '1' && (params.get('signup') === '1'
      || intent !== null);
    const claimRaw = params.get('claimArtistId') ?? params.get('claim');
    const claimArtistId = parsePositiveSafeInt(claimRaw);

    return {
      openSignup,
      claimArtistId,
      intent,
    };
  }, [location.search]);

  const appliedSignupPresetRef = useRef<string | null>(null);
  useEffect(() => {
    if (!signupPreset.openSignup) return;
    if (appliedSignupPresetRef.current === location.search) return;
    // The form starts empty. Only a later preset change (new campaign link in
    // the same page) clears it; clearing on mount ran after the first paint
    // and could wipe what someone had already typed on a slow device.
    const isFirstPreset = appliedSignupPresetRef.current === null;
    appliedSignupPresetRef.current = location.search;
    setSignupDialogOpen(true);
    setSignupFeedback(null);
    if (!isFirstPreset) {
      setSignupForm({
        firstName: '',
        lastName: '',
        email: '',
        phone: '',
        password: '',
      });
    }
    setClaimArtistId(signupPreset.claimArtistId);
    setSignupIntent(signupPreset.intent);
    setSignupFieldErrors({});
    captureGrowthEvent(analytics, 'signup_started', {
      route: '/login',
      entry: 'campaign_link',
      intent: signupPreset.intent ?? 'general',
    });
    if (signupPreset.intent) {
      captureGrowthEvent(analytics, 'onboarding_intent_selected', { route: '/login', intent: signupPreset.intent });
    }
    signupMutation.reset();
  }, [analytics, location.search, signupPreset.claimArtistId, signupPreset.intent, signupPreset.openSignup, signupMutation]);

  useEffect(() => {
    captureGrowthEvent(analytics, 'auth_mode_viewed', {
      route: '/login',
      mode: signupPreset.openSignup ? 'signup' : 'login',
      intent: requestedIntent ?? 'general',
    });
  }, [analytics, requestedIntent, signupPreset.openSignup]);

  const fanArtistsQuery = useQuery({
    queryKey: ['signup', 'artists'],
    queryFn: Fans.listArtists,
    enabled: signupDialogOpen && (signupIntent === 'artist_profile' || claimArtistId !== null),
    staleTime: 5 * 60 * 1000,
  });
  const fanArtists = useMemo(() => fanArtistsQuery.data ?? [], [fanArtistsQuery.data]);
  const claimableArtists = useMemo(
    () => fanArtists.filter((artist) => artist.apHasUserAccount === false),
    [fanArtists],
  );
  const selectedClaim = useMemo(
    () => claimableArtists.find((artist) => artist.apArtistId === claimArtistId) ?? null,
    [claimArtistId, claimableArtists],
  );
  const handleSubmit = async (event: FormEvent<HTMLFormElement>) => {
    event.preventDefault();
    const authRevision = getLogoutRevision();
    setFormError(null);

    if (servicePreparing) {
      setFormError(servicePreparingMessage);
      return;
    }

    const normalizedIdentifier = identifier.trim();
    const normalizedPassword = password.trim();
    if (!normalizedIdentifier || !normalizedPassword) {
      captureGrowthEvent(analytics, 'login_validation_failed', { route: '/login', reason: 'missing_credentials' });
      setFormError(t('authEntry.credentialsRequired'));
      return;
    }

    const displayName =
      normalizedIdentifier.charAt(0).toUpperCase() + normalizedIdentifier.slice(1);

    try {
      const response = await loginMutation.mutateAsync({
        username: normalizedIdentifier,
        password: normalizedPassword,
      });
      if (!ownsLogoutRevision(authRevision)) return;
      const nextSession = await resolveAuthenticatedSession({
        username: normalizedIdentifier,
        displayName,
        roles: Array.from(new Set((response.roles ?? []).map((role) => role.toLowerCase()))),
        apiToken: response.token,
        modules: response.modules,
        partyId: response.partyId,
      });
      const targetPath = resolvePostAuthPath(requestedIntent, nextSession.roles, nextSession.modules, redirectPath);

      if (!ownsLogoutRevision(authRevision)) return;
      login(nextSession, { remember: rememberDevice });
      if (requestedIntent) {
        void persistOnboardingIntentWithRetry(
          nextSession.partyId,
          requestedIntent,
          response.token,
        );
      }
      captureGrowthEvent(analytics, 'login_completed', { route: '/login', method: 'password' });
      if (onAuthenticated) onAuthenticated();
      else navigate(targetPath, { replace: true });
    } catch (error) {
      captureGrowthEvent(analytics, 'login_failed', { route: '/login', method: 'password' });
      setFormError(authErrorMessage(error, t, 'authEntry.loginError'));
    }
  };

  const openSignupDialog = useCallback((
    intent: OnboardingIntent | null = requestedIntent,
    entry = 'quick_route',
  ) => {
    const signupParams = new URLSearchParams(window.location.search);
    signupParams.set('signup', '1');
    if (intent) signupParams.set('intent', intent);
    else signupParams.delete('intent');
    signupParams.delete('claimArtistId');
    signupParams.delete('claim');
    window.history.replaceState(
      window.history.state,
      '',
      `${window.location.pathname}?${signupParams.toString()}${window.location.hash}`,
    );
    setSignupDialogOpen(true);
    setSignupFeedback(null);
    setGoogleError(null);
    setFormError(null);
    setShowSignupPassword(false);
    setSignupForm({
      firstName: '',
      lastName: '',
      email: '',
      phone: '',
      password: '',
    });
    setClaimArtistId(null);
    setSignupIntent(intent);
    setSignupFieldErrors({});
    captureGrowthEvent(analytics, 'signup_started', {
      route: '/login',
      entry,
      intent: intent ?? 'general',
    });
    if (intent) captureGrowthEvent(analytics, 'onboarding_intent_selected', { route: '/login', intent });
    signupMutation.reset();
  }, [analytics, requestedIntent, signupMutation]);

  const handleGoogleCredential = useCallback(
    async (
      credentialResponse: { credential?: string },
      linkAccount?: { username: string; password: string },
      createAccount = false,
    ) => {
      // Account creation happens from the signup dialog or from the explicit
      // "create my account with Google" choice offered after a login-card
      // attempt finds no TDF account for this Google identity.
      const authRevision = getLogoutRevision();
      const creatingAccount = signupDialogOpen || createAccount;
      // The Google login contract cannot claim an existing artist. Keep the
      // selected claim in the email signup form, including late popup callbacks.
      if (claimArtistId !== null) {
        setSignupFeedback({ type: 'info', message: t('authEntry.claimReviewAfterSignup') });
        return;
      }
      if (servicePreparing) {
        const message = servicePreparingMessage;
        if (signupDialogOpen) {
          setSignupFeedback({ type: 'error', message });
        } else {
          setFormError(message);
        }
        return;
      }
      const credential = credentialResponse?.credential;
      const parsed = credential ? parseGoogleIdToken(credential) : null;
      const fallbackName = parsed?.name ?? parsed?.email ?? t('authEntry.googleAccount');
      const fallbackUsername = parsed?.email ?? 'google-user';
      if (!credential) {
        const message = t('authEntry.googleCredentialError');
        if (signupDialogOpen) {
          setSignupFeedback({ type: 'error', message });
        } else {
          setFormError(message);
        }
        return;
      }
      try {
        setGoogleStatus(t('authEntry.googleConnecting'));
        setGoogleError(null);
        const response = await googleLoginMutation.mutateAsync({
          idToken: credential,
          ...(linkAccount ? { linkAccount } : {}),
          ...(creatingAccount ? {
            createNewAccount: true,
            marketingOptIn: false,
            termsAccepted: true,
            termsVersion: ACCOUNT_TERMS_VERSION,
            ...(signupIntent ? { onboardingIntent: signupIntent } : {}),
          } : {}),
        });
        setGoogleLinkToken(null);
        setGoogleLinkAccount({ username: '', password: '' });
        if (!ownsLogoutRevision(authRevision)) return;
        const nextSession = await resolveAuthenticatedSession({
          username: fallbackUsername,
          displayName: fallbackName,
          roles: Array.from(new Set((response.roles ?? []).map((role) => role.toLowerCase()))),
          apiToken: response.token,
          modules: response.modules,
          partyId: response.partyId,
        });
        const activeIntent = signupDialogOpen ? signupIntent : requestedIntent;
        setGoogleCreating(false);
        const googleTargetPath = resolvePostAuthPath(activeIntent, nextSession.roles, nextSession.modules, redirectPath);
        if (!ownsLogoutRevision(authRevision)) return;
        login(nextSession, { remember: rememberDevice });
        if (activeIntent && !signupDialogOpen) {
          void persistOnboardingIntentWithRetry(
            nextSession.partyId,
            activeIntent,
            response.token,
          );
        }
        const googleCreatedAccount = response.accountCreated === true;
        captureGrowthEvent(analytics, googleCreatedAccount ? 'signup_completed' : 'login_completed', {
          route: '/login',
          method: 'google',
          ...(googleCreatedAccount ? { intent: signupIntent ?? 'general' } : {}),
        });
        setSignupDialogOpen(false);
        setSignupFeedback(null);
        if (onAuthenticated) onAuthenticated();
        else navigate(googleTargetPath, { replace: true, ...(googleCreatedAccount ? { state: { mobileInvitation: true } } : {}) });
      } catch (err) {
        setGoogleCreating(false);
        if (!creatingAccount && isGoogleSignupConsentRequiredError(err)) {
          setGoogleLinkOnly(false);
          setGoogleLinkToken(credential);
          setGoogleLinkAccount({ username: '', password: '' });
          return;
        }
        if (!linkAccount && isGoogleEmailInUseError(err)) {
          setGoogleLinkOnly(true);
          setGoogleError(null);
          setGoogleLinkToken(credential);
          setGoogleLinkAccount({ username: parsed?.email ?? '', password: '' });
          return;
        }
        const message = authErrorMessage(err, t, 'authEntry.googleLoginError');
        reportClientError('auth_flow', err, { method: 'google', creating_account: creatingAccount, linking: Boolean(linkAccount) });
        captureGrowthEvent(analytics, creatingAccount ? 'signup_failed' : 'login_failed', {
          route: '/login',
          method: 'google',
          ...(creatingAccount ? { intent: signupIntent ?? 'general' } : {}),
        });
        setGoogleError(message);
        if (signupDialogOpen) {
          setSignupFeedback({ type: 'error', message });
        } else if (!linkAccount && !createAccount) {
          setFormError(message);
        }
      } finally {
        setGoogleStatus(null);
      }
    },
    [analytics, claimArtistId, googleLoginMutation, login, navigate, onAuthenticated, redirectPath, rememberDevice, requestedIntent, resolveAuthenticatedSession, servicePreparing, servicePreparingMessage, signupDialogOpen, signupIntent, t],
  );

  useEffect(() => {
    googleCredentialHandlerRef.current = handleGoogleCredential;
  }, [handleGoogleCredential]);

  useEffect(() => {
    if (serviceStatus === 'ok') {
      setFormError((current) => (current === servicePreparingMessage ? null : current));
      setSignupFeedback((current) => (
        current?.message === servicePreparingMessage ? null : current
      ));
    }
  }, [servicePreparingMessage, serviceStatus]);

  useEffect(() => {
    if (typeof window === 'undefined') return;
    const clampWidth = (value: number) => Math.max(200, Math.min(Math.round(value), 400));
    const measureWidth = () => {
      const widths = [googleButtonRef.current, googleSignupButtonRef.current]
        .map((node) => node?.getBoundingClientRect().width ?? 0)
        .filter((value) => value > 0);
      // One width feeds both buttons: the narrowest slot keeps each inside its card.
      const widest = widths.length > 0 ? Math.min(...widths) : 0;
      if (widest > 0) {
        setGoogleButtonWidth((prev) => {
          const next = clampWidth(widest);
          return Math.abs(prev - next) > 1 ? next : prev;
        });
      }
    };
    measureWidth();
    window.addEventListener('resize', measureWidth);
    // The button slots mount after the service check, and the card is narrower
    // than the default on phones: follow the slot, not only window resizes.
    const observer = typeof ResizeObserver === 'undefined' ? null : new ResizeObserver(measureWidth);
    if (observer && googleButtonRef.current) observer.observe(googleButtonRef.current);
    if (observer && googleSignupButtonRef.current) observer.observe(googleSignupButtonRef.current);
    return () => {
      window.removeEventListener('resize', measureWidth);
      observer?.disconnect();
    };
  }, [signupDialogOpen, googleSlotVisible]);

  useEffect(() => {
    if (!googleClientId || desktopShell) return;
    let cancelled = false;
    void (async () => {
      try {
        await loadGoogleScript();
        if (cancelled) return;
        const google = window.google?.accounts?.id;
        if (!google) return;
        if (!googleInitRef.current) {
          google.initialize({
            client_id: googleClientId,
            callback: (credentialResponse: { credential?: string }) => {
              void googleCredentialHandlerRef.current(credentialResponse);
            },
            ux_mode: 'popup',
            // FedCM button mode shows the browser's native account chooser
            // (Android Chrome bottom sheet) instead of a popup tab, which on
            // mobile could be left blank/white when the tab hand-off failed.
            // Browsers without FedCM fall back to the popup automatically.
            use_fedcm_for_button: true,
            auto_select: false,
          });
          googleInitRef.current = true;
        }
        const renderGoogleButton = (target: HTMLElement, text: 'continue_with' | 'signup_with') => {
          target.innerHTML = '';
          google.renderButton(target, {
            theme: 'outline',
            size: isMobile ? 'medium' : 'large',
            width: googleButtonWidth,
            text,
            shape: 'pill',
          });
        };
        if (googleButtonRef.current) {
          renderGoogleButton(googleButtonRef.current, 'continue_with');
        }
        if (signupDialogOpen && googleSignupButtonRef.current) {
          renderGoogleButton(googleSignupButtonRef.current, 'signup_with');
        }
      } catch (error) {
        const message = t('authEntry.googleScriptError');
        if (!cancelled) {
          setGoogleError(message);
          setGoogleStatus(null);
        }
        logger.warn('Google Sign-In initialization failed', error);
      }
    })();
    return () => {
      cancelled = true;
    };
  }, [desktopShell, googleButtonWidth, googleClientId, handleGoogleCredential, isMobile, signupDialogOpen, t]);

  useEffect(() => {
    const params = new URLSearchParams(location.search);
    if (params.get('recover') === '1') {
      setResetDialogOpen(true);
      return;
    }
    setResetDialogOpen(false);
    const wantsSignup = params.get('signup');
    const shouldOpenSignup = wantsSignup && wantsSignup.toLowerCase() !== 'false' && wantsSignup !== '0';
    if (shouldOpenSignup) {
      setSignupDialogOpen(true);
    }
  }, [location.search]);

  useEffect(() => {
    const frame = window.requestAnimationFrame(() => {
      // A dialog or user interaction may take focus before this deferred frame.
      // Do not redirect pending keyboard input into the background login form.
      if (document.activeElement === document.body && !document.querySelector('[role="dialog"]')) {
        identifierInputRef.current?.focus();
      }
    });
    return () => window.cancelAnimationFrame(frame);
  }, []);

  const openResetDialog = () => {
    setResetDialogOpen(true);
    setResetEmail(identifier.includes('@') ? identifier.trim() : '');
    setResetEmailError(null);
    resetMutation.reset();
  };

  const closeResetDialog = () => {
    const params = new URLSearchParams(location.search);
    params.delete('recover');
    const query = params.toString();
    navigate(`${location.pathname}${query ? `?${query}` : ''}${location.hash}`, { replace: true });
    setResetDialogOpen(false);
    setResetEmailError(null);
    resetMutation.reset();
  };

  const handleResetSubmit = () => {
    if (servicePreparing || resetMutation.isPending) return;
    const email = resetEmail.trim();
    const fieldError = email
      ? validateSignupFields(email, null, t).email
      : t('authEntry.resetEmailRequired');
    if (fieldError) {
      setResetEmailError(fieldError);
      resetEmailInput.current?.focus();
      return;
    }
    resetMutation.mutate(email, {
      onError: (error) => {
        if (error instanceof AuthRequestError && error.code === 'invalid-email') {
          setResetEmailError(t('authEntry.emailInvalid'));
          resetEmailInput.current?.focus();
        }
      },
    });
  };

  const closeSignupDialog = () => {
    const signupParams = new URLSearchParams(window.location.search);
    signupParams.delete('signup');
    signupParams.delete('intent');
    signupParams.delete('claimArtistId');
    signupParams.delete('claim');
    const query = signupParams.toString();
    window.history.replaceState(
      window.history.state,
      '',
      `${window.location.pathname}${query ? `?${query}` : ''}${window.location.hash}`,
    );
    setSignupDialogOpen(false);
    setSignupFeedback(null);
    setShowSignupPassword(false);
    setClaimArtistId(null);
    setSignupIntent(null);
    setSignupFieldErrors({});
    signupMutation.reset();
  };

  const handleSignupSubmit = async () => {
    const authRevision = getLogoutRevision();
    if (servicePreparing) {
      setSignupFeedback({ type: 'error', message: servicePreparingMessage });
      return;
    }

    // Only email + password are asked for. The account API still needs a
    // display-name part. Start with a neutral label so private email details
    // cannot become public before people choose a name in their profile.
    const payload = {
      ...buildSignupPayload(
        { ...signupForm, firstName: deriveSignupDisplayName(signupForm.email), lastName: '' },
        [],
      ),
      marketingOptIn: false,
      // Acceptance is given by pressing the create button next to the terms
      // notice (clickwrap); the server records the accepted version.
      termsAccepted: true as const,
      termsVersion: ACCOUNT_TERMS_VERSION,
      ...(signupIntent ? { onboardingIntent: signupIntent } : {}),
    };
    const fieldErrors = validateSignupFields(payload.email, payload.password, t);
    setSignupFieldErrors(fieldErrors);
    if (fieldErrors.email || fieldErrors.password) {
      captureGrowthEvent(analytics, 'signup_validation_failed', {
        route: '/login',
        reason: fieldErrors.email ? 'invalid_email' : 'invalid_password',
        intent: signupIntent ?? 'general',
      });
      setSignupFeedback(null);
      if (fieldErrors.email) signupEmailInputRef.current?.focus();
      else signupPasswordInputRef.current?.focus();
      return;
    }
    setSignupFeedback(null);
    try {
      const response = await signupMutation.mutateAsync(payload);
      const effectiveRoles = deriveEffectiveRoles(response.roles);
      if (!ownsLogoutRevision(authRevision)) return;
      const nextSession = await resolveAuthenticatedSession({
        username: payload.email,
        displayName: payload.firstName || payload.email,
        roles: effectiveRoles,
        apiToken: response.token,
        modules: response.modules,
        partyId: response.partyId,
      });
      const targetPath = claimArtistId === null
        ? resolvePostAuthPath(signupIntent, nextSession.roles, nextSession.modules, redirectPath)
        : `/artista/crear?claimArtistId=${claimArtistId}`;
      if (!ownsLogoutRevision(authRevision)) return;
      login(nextSession, { remember: rememberDevice });
      captureGrowthEvent(analytics, 'signup_completed', {
        route: '/login',
        method: 'password',
        intent: signupIntent ?? 'general',
        destination: targetPath.split('?')[0],
      });
      if (onAuthenticated) onAuthenticated();
      else navigate(targetPath, { replace: true, state: { mobileInvitation: true } });
    } catch (err) {
      captureGrowthEvent(analytics, 'signup_failed', { route: '/login', method: 'password', intent: signupIntent ?? 'general' });
      setSignupFeedback({
        type: 'error',
        message: authErrorMessage(err, t, 'authEntry.signupError'),
      });
    }
  };

  const sessionHasArtistAccess = (session?.roles ?? []).some((role) => {
    const normalized = role.trim().toLowerCase();
    return normalized === 'artist' || normalized === 'artista' || normalized === 'admin';
  });
  const invitationRedemptionKey = session && artistInvitation
    ? `${session.partyId}:${artistInvitation}`
    : null;
  const invitationRedemptionAttemptRef = useRef<string | null>(null);
  const [invitationRedemptionError, setInvitationRedemptionError] = useState<string | null>(null);

  useEffect(() => {
    if (!session || hasLogoutIntent() || !artistInvitation || sessionHasArtistAccess || !invitationRedemptionKey) return;
    const authRevision = getLogoutRevision();
    if (invitationRedemptionAttemptRef.current === invitationRedemptionKey) return;
    invitationRedemptionAttemptRef.current = invitationRedemptionKey;
    setInvitationRedemptionError(null);
    void redeemArtistInvitation(artistInvitation, session.apiToken)
      .then((snapshot) => {
        if (!ownsLogoutRevision(authRevision)) return;
        login({
          username: snapshot.username,
          displayName: snapshot.displayName,
          roles: Array.from(new Set((snapshot.roles ?? []).map((role) => role.toLowerCase()))),
          modules: snapshot.modules,
          partyId: snapshot.partyId,
          apiToken: session.apiToken,
        }, { remember: rememberDevice, refreshExistingSession: true });
      })
      .catch((error: unknown) => {
        setInvitationRedemptionError(
          error instanceof Error ? error.message : 'No pudimos activar tu invitación de artista.',
        );
      });
  }, [artistInvitation, invitationRedemptionKey, login, rememberDevice, session, sessionHasArtistAccess]);

  if (loading && !session) {
    return (
      <Box
        sx={{
          minHeight: '100vh',
          display: 'flex',
          alignItems: 'center',
          justifyContent: 'center',
          background: 'linear-gradient(135deg, #0b1224 0%, #0f172a 35%, #0b1224 100%)',
        }}
      >
        <CircularProgress color="inherit" />
      </Box>
    );
  }

  if (session && artistInvitation && !sessionHasArtistAccess) {
    return (
      <Box sx={{ minHeight: '100vh', display: 'grid', placeItems: 'center', p: 3 }}>
        {invitationRedemptionError ? (
          <Alert severity="error">
            No pudimos activar automáticamente tu invitación de artista: {invitationRedemptionError}
          </Alert>
        ) : (
          <Stack spacing={2} alignItems="center">
            <CircularProgress />
            <Typography>Activando tu acceso de artista…</Typography>
          </Stack>
        )}
      </Box>
    );
  }

  if (session) {
    if (onAuthenticated) return null;
    const landing = resolvePostAuthPath(requestedIntent, session.roles ?? [], session.modules, redirectPath);
    return <Navigate to={landing} replace />;
  }

  return (
    <Box
      sx={{
        minHeight: '100vh',
        background: 'linear-gradient(135deg, #0b1224 0%, #0f172a 35%, #0b1224 100%)',
        position: 'relative',
        display: 'flex',
        flexDirection: 'column',
        alignItems: 'center',
        justifyContent: { xs: 'flex-start', sm: 'center' },
        px: { xs: 2.5, sm: 4 },
        pt: { xs: 4, sm: 6 },
        pb: { xs: `calc(env(safe-area-inset-bottom, 18px) + 20px)`, sm: 6 },
        isolation: 'isolate',
        '@supports (min-height: 100dvh)': {
          minHeight: { xs: '100dvh', sm: '100vh' },
        },
      }}
    >
      <Box
        sx={{
          position: 'absolute',
          inset: 0,
          pointerEvents: 'none',
          background:
            'radial-gradient(40% 40% at 18% 20%, rgba(56,189,248,0.14), transparent 60%), radial-gradient(32% 36% at 82% 10%, rgba(167,139,250,0.16), transparent 55%), radial-gradient(26% 30% at 48% 78%, rgba(52,211,153,0.12), transparent 60%)',
          filter: 'blur(0px)',
        }}
      />
      <Container maxWidth="lg" sx={{ display: 'flex', justifyContent: 'center' }}>
        <Stack
          direction={{ xs: 'column', md: 'row' }}
          spacing={{ xs: 2.5, md: 3 }}
          alignItems="stretch"
          sx={{ width: '100%', maxWidth: 980 }}
        >
          <Box sx={{ width: '100%', maxWidth: 440 }}>
            <Paper
              component="form"
              elevation={6}
              onSubmit={(event) => {
                void handleSubmit(event);
              }}
              sx={{
                width: '100%',
                maxWidth: 440,
                p: { xs: 2.5, sm: 4 },
                borderRadius: { xs: 3, sm: 4 },
                boxShadow: '0 30px 90px rgba(0,0,0,0.55)',
                background: 'linear-gradient(145deg, rgba(15,23,42,0.95), rgba(18,24,38,0.9))',
                border: '1px solid rgba(255,255,255,0.08)',
                backdropFilter: 'blur(12px)',
                color: '#f8fafc',
              }}
            >
              <Stack spacing={isMobile ? 2.5 : 3}>
                <Stack spacing={1} alignItems="flex-start">
                  <Stack direction="row" spacing={1} alignItems="center" flexWrap="wrap">
                    <Chip
                      label="TDF Records"
                      size="small"
                      sx={{
                        bgcolor: 'rgba(148,163,184,0.16)',
                        color: '#e2e8f0',
                        borderColor: 'rgba(148,163,184,0.45)',
                        letterSpacing: 0.8,
                        fontWeight: 700,
                        textTransform: 'uppercase',
                      }}
                      variant="outlined"
                    />
                    <Tooltip title={mode === 'light' ? t('authEntry.darkTheme') : t('authEntry.lightTheme')}>
                      <IconButton
                        size="small"
                        onClick={toggleMode}
                        aria-label={t('authEntry.changeTheme')}
                        sx={{ color: '#e2e8f0', border: '1px solid rgba(148,163,184,0.35)' }}
                      >
                        {mode === 'light' ? <DarkModeIcon fontSize="small" /> : <LightModeIcon fontSize="small" />}
                      </IconButton>
                    </Tooltip>
                  </Stack>
                  <Typography component="h1" variant="h5" fontWeight={700}>
                    {t('authEntry.signIn')}
                  </Typography>
                </Stack>

                <Stack spacing={2.25}>
                  <Stack spacing={2}>
                    <TextField
                      label={t('authEntry.identifier')}
                      type="text"
                      value={identifier}
                      onChange={(event) => setIdentifier(event.target.value)}
                      inputRef={identifierInputRef}
                      fullWidth
                      autoComplete="username"
                      inputProps={{ autoCapitalize: 'none', autoCorrect: 'off', spellCheck: false }}
                      sx={textFieldSx}
                    />

                    <TextField
                      label={t('authEntry.passwordRequired')}
                      type={showPassword ? 'text' : 'password'}
                      value={password}
                      onChange={(event) => setPassword(event.target.value)}
                      fullWidth
                      autoComplete="current-password"
                      inputProps={{ autoCapitalize: 'none', autoCorrect: 'off', spellCheck: false }}
                      InputProps={{
                        endAdornment: (
                          <InputAdornment position="end">
                            <IconButton
                              edge="end"
                              size="small"
                              aria-label={showPassword ? t('authEntry.hidePassword') : t('authEntry.showPassword')}
                              onClick={() => setShowPassword((prev) => !prev)}
                              onMouseDown={(event) => event.preventDefault()}
                              sx={{ color: 'rgba(248,250,252,0.78)' }}
                            >
                              {showPassword ? <VisibilityOffIcon fontSize="small" /> : <VisibilityIcon fontSize="small" />}
                            </IconButton>
                          </InputAdornment>
                        ),
                      }}
                      sx={textFieldSx}
                    />
                  </Stack>
                </Stack>

                {servicePreparing && (
                  <Alert severity="info">
                    {serviceChecking
                      ? t('authEntry.startupNotice')
                      : servicePreparingMessage}
                  </Alert>
                )}

                {googleClientId && desktopShell && (
                  <Alert severity="info" data-testid="google-desktop-unavailable">
                    {t('authEntry.googleDesktopUnavailable')}
                  </Alert>
                )}
                {googleClientId && !servicePreparing && !desktopShell && inAppBrowser && (
                  <InAppBrowserNotice host={inAppBrowser} context="login" />
                )}
                {googleClientId && !servicePreparing && !desktopShell && !inAppBrowser && (
                  <Stack spacing={1} alignItems="center">
                    <Typography variant="body2" sx={{ color: 'rgba(248,250,252,0.82)' }}>
                      {t('authEntry.googleContinue')}
                    </Typography>
                    <Box
                      ref={googleButtonRef}
                      sx={{ display: 'flex', justifyContent: 'center', minHeight: 44, width: '100%', maxWidth: '100%', overflow: 'hidden' }}
                    />
                    {/* First-time Google users are offered one-tap account creation
                        after this same sign-in (no second form or popup). */}
                    <Typography variant="caption" sx={{ color: 'rgba(248,250,252,0.78)', textAlign: 'center', '& a': { color: '#bfdbfe' } }}>
                      <Trans
                        i18nKey="authEntry.googleClickwrap"
                        components={{
                          terms: <Link href={i18n.resolvedLanguage?.startsWith('es') ? '/account/terms-es.html' : '/account/terms.html'} target="_blank" rel="noreferrer" />,
                          privacy: <Link href={i18n.resolvedLanguage?.startsWith('es') ? '/account/privacy-es.html' : '/account/privacy.html'} target="_blank" rel="noreferrer" />,
                        }}
                      />
                    </Typography>
                    {googleStatus && (
                      <Typography variant="caption" color="text.secondary">
                        {googleStatus}
                      </Typography>
                    )}
                    {googleError && (
                      <Alert severity="warning" sx={{ width: '100%' }}>
                        {googleError}
                      </Alert>
                    )}
                  </Stack>
                )}
                {googleClientId && servicePreparing && !desktopShell && (
                  <Alert severity="info">
                    {t('authEntry.googleWaiting')}
                  </Alert>
                )}

                <FormControlLabel
                  control={
                    <Checkbox
                      checked={rememberDevice}
                      onChange={(event) => setRememberDevice(event.target.checked)}
                    />
                  }
                  label={t('authEntry.rememberDevice')}
                />

                {(logoutStatus === 'pending' || logoutStatus === 'unconfirmed') && (
                  <Alert severity="warning" action={logoutStatus === 'unconfirmed' ? (
                    <Button color="inherit" onClick={logout}>{t('authEntry.retryLogout')}</Button>
                  ) : undefined}>
                    {t(logoutStatus === 'pending' ? 'authEntry.logoutPending' : 'authEntry.logoutUnconfirmed')}
                  </Alert>
                )}
                {formError && <Alert severity="warning">{formError}</Alert>}

                <Stack spacing={1}>
                  <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ xs: 'stretch', sm: 'center' }}>
                    <Button
                      variant="contained"
                      type="submit"
                      size="large"
                      disabled={loginDisabled}
                      sx={{ textTransform: 'none' }}
                    >
                      {loginMutation.isPending ? t('authEntry.signingIn') : servicePreparing ? t('authEntry.preparing') : t('authEntry.enter')}
                    </Button>
                    <Button
                      variant="outlined"
                      size="large"
                      onClick={() => openSignupDialog(null)}
                      sx={{ minWidth: 180, textTransform: 'none' }}
                    >
                      {t('authEntry.generalAccount')}
                    </Button>
                  </Stack>
                </Stack>

                <Stack spacing={0.5} textAlign="center">
                  <Typography variant="body2">
                    {t('authEntry.forgotPassword')}{' '}
                    <Link
                      component="button"
                      type="button"
                      underline="hover"
                      onClick={openResetDialog}
                      sx={{ cursor: 'pointer', p: 0 }}
                    >
                      {t('authEntry.recover')}</Link>
                  </Typography>
                </Stack>

                {/* Secondary routes share one quiet line so sign-in, Google, account
                    creation and password recovery stay the visible choices. */}
                <Stack
                  direction="row"
                  flexWrap="wrap"
                  justifyContent="center"
                  columnGap={2}
                  rowGap={0}
                  data-testid="login-secondary-actions"
                >
                  <Button
                    component={RouterLink}
                    to="/fans"
                    variant="text"
                    size="small"
                    color="inherit"
                    sx={secondaryActionSx}
                  >
                    {t('authEntry.exploreGuest')}
                  </Button>
                  <Button
                    variant="text"
                    size="small"
                    color="inherit"
                    onClick={() => openSignupDialog('artist_profile')}
                    sx={secondaryActionSx}
                  >
                    {t('authEntry.artist')}
                  </Button>
                  <Button
                    variant="text"
                    size="small"
                    color="inherit"
                    onClick={() => openSignupDialog('internships')}
                    sx={secondaryActionSx}
                  >
                    {t('authEntry.intern')}
                  </Button>
                </Stack>
              </Stack>
            </Paper>
          </Box>
        </Stack>
      </Container>
      <Dialog open={googleLinkToken !== null} fullWidth maxWidth="xs"
        onClose={() => { setGoogleLinkToken(null); setGoogleLinkAccount({ username: '', password: '' }); }}>
        <DialogTitle>{t(googleLinkOnly ? 'authEntry.googleLinkTitle' : 'authEntry.googleNewAccountTitle')}</DialogTitle>
        <Box component="form" onSubmit={(event: FormEvent<HTMLFormElement>) => {
          event.preventDefault();
          if (googleLinkToken) void handleGoogleCredential({ credential: googleLinkToken }, googleLinkAccount);
        }}>
          <DialogContent>
            <Stack spacing={2}>
              {googleLinkOnly ? (
                <Typography>{t('authEntry.googleExistingAccountBody')}</Typography>
              ) : (
                <>
                  <Typography>{t('authEntry.googleNewAccountBody')}</Typography>
                  <Button
                    variant="contained"
                    size="large"
                    fullWidth
                    disabled={googleLoginMutation.isPending}
                    aria-busy={googleCreating}
                    startIcon={googleCreating ? <CircularProgress size={16} color="inherit" /> : undefined}
                    onClick={() => {
                      if (!googleLinkToken) return;
                      setGoogleCreating(true);
                      void handleGoogleCredential({ credential: googleLinkToken }, undefined, true);
                    }}
                  >
                    {googleCreating ? t('authEntry.googleCreating') : t('authEntry.googleCreateWithGoogle')}
                  </Button>
                  <Typography variant="body2" color="text.secondary">
                    <Trans
                      i18nKey="authEntry.signupClickwrap"
                      components={{
                        terms: <Link href={i18n.resolvedLanguage?.startsWith('es') ? '/account/terms-es.html' : '/account/terms.html'} target="_blank" rel="noreferrer" />,
                        privacy: <Link href={i18n.resolvedLanguage?.startsWith('es') ? '/account/privacy-es.html' : '/account/privacy.html'} target="_blank" rel="noreferrer" />,
                      }}
                    />
                  </Typography>
                  <Divider />
                  <Typography variant="subtitle2">{t('authEntry.googleLinkInstead')}</Typography>
                </>
              )}
              <TextField required autoComplete="username" label={t('authEntry.googleLinkUsername')}
                value={googleLinkAccount.username} onChange={event => setGoogleLinkAccount(value => ({ ...value, username: event.target.value }))} />
              <TextField required type="password" autoComplete="current-password" label={t('authEntry.googleLinkPassword')}
                value={googleLinkAccount.password} onChange={event => setGoogleLinkAccount(value => ({ ...value, password: event.target.value }))} />
              {googleError && <Alert severity="error">{googleError}</Alert>}
              <Button onClick={() => { openResetDialog(); setResetEmail(googleLinkAccount.username); setGoogleLinkToken(null); setGoogleLinkAccount({ username: '', password: '' }); }}>
                {t('authEntry.googleLinkReset')}
              </Button>
            </Stack>
          </DialogContent>
          <DialogActions>
            <Button disabled={googleLoginMutation.isPending} onClick={() => {
              setGoogleLinkToken(null); setGoogleLinkAccount({ username: '', password: '' });
            }}>{t('common.cancel', { defaultValue: 'Cancelar' })}</Button>
            <Button type="submit" variant="outlined" disabled={googleLoginMutation.isPending}>{t('authEntry.googleLinkConnect')}</Button>
          </DialogActions>
        </Box>
      </Dialog>
      {/* Dismissal must not leave a modal mounted behind an exit transition. */}
      {resetDialogOpen && <Dialog
        open={resetDialogOpen}
        onClose={closeResetDialog}
        fullWidth
        maxWidth="xs"
        aria-labelledby="login-reset-dialog-title"
      >
        <DialogTitle id="login-reset-dialog-title">{t('login.resetDialog.title')}</DialogTitle>
        <Box
          component="form"
          noValidate
          onSubmit={(event: FormEvent<HTMLFormElement>) => {
            event.preventDefault();
            handleResetSubmit();
          }}
        >
          <DialogContent>
            <Stack spacing={2} sx={{ pt: 1 }}>
            <TextField
              label={t('authEntry.accountEmail')}
              type="email"
              name="email"
              autoComplete="email"
              required
              value={resetEmail}
              inputRef={resetEmailInput}
              error={Boolean(resetEmailError)}
              helperText={resetEmailError}
              onChange={(event) => {
                setResetEmail(event.target.value);
                setResetEmailError(null);
                resetMutation.reset();
              }}
              fullWidth
              placeholder="tu.correo@tdf.com"
              sx={dialogFieldSx}
            />
            {resetMutation.isSuccess && <Alert severity="success">{t('authEntry.resetSent')}</Alert>}
            {resetMutation.isError && !resetEmailError && <Alert severity="error">{t('authEntry.resetRequestError')}</Alert>}
            <Typography variant="body2" color="text.secondary">
              {t('authEntry.resetExplanation')}
            </Typography>
            </Stack>
          </DialogContent>
          <DialogActions>
            <Button type="button" onClick={closeResetDialog}>{t('authEntry.close')}</Button>
            <Button type="submit" disabled={resetMutation.isPending || servicePreparing}>
              {resetMutation.isPending ? t('authEntry.sending') : servicePreparing ? t('authEntry.preparing') : t('authEntry.sendLink')}
            </Button>
          </DialogActions>
        </Box>
      </Dialog>}
      <Dialog
        open={signupDialogOpen}
        onClose={closeSignupDialog}
        fullWidth
        maxWidth="sm"
        fullScreen={isMobile}
        TransitionProps={{
          onEntered: (node: HTMLElement) => focusSignupEmailUnlessFieldActive(node, signupEmailInputRef.current),
        }}
        aria-labelledby="login-signup-dialog-title"
      >
        <DialogTitle id="login-signup-dialog-title">{t('login.signupDialog.title')}</DialogTitle>
        <Box
          component="form"
          noValidate
          onSubmit={(event: FormEvent<HTMLFormElement>) => {
            event.preventDefault();
            void handleSignupSubmit();
          }}
        >
          <DialogContent>
            <Stack spacing={2} sx={{ pt: 1 }}>
            {signupIntent && (
              <Alert severity="info">
                {t(artistInvitation ? 'authEntry.continueIntentInvitation' : 'authEntry.continueIntent', { intent: t(ONBOARDING_INTENT_LABELS[signupIntent]) })}
              </Alert>
            )}
            {signupFeedback?.type === 'info' && (
              <Alert severity="info">{signupFeedback.message}</Alert>
            )}
            <Typography variant="body2" color="text.secondary">
              {t('authEntry.signupIntro')}
            </Typography>
            {claimArtistId !== null && (
              <Alert severity="info">
                {t('authEntry.claimReviewAfterSignup')}
              </Alert>
            )}
            {googleClientId && claimArtistId === null && desktopShell && (
              <Alert severity="info">
                {t('authEntry.googleDesktopUnavailable')}
              </Alert>
            )}
            {googleClientId && claimArtistId === null && !desktopShell && inAppBrowser && (
              <InAppBrowserNotice host={inAppBrowser} context="signup" />
            )}
            {googleClientId && claimArtistId === null && !desktopShell && !inAppBrowser && (
              <Stack spacing={1} alignItems="center">
                <Typography variant="body2" color="text.secondary">
                  {t('authEntry.googleCreateEnter')}
                </Typography>
                <Box
                  ref={googleSignupButtonRef}
                  sx={{ display: 'flex', justifyContent: 'center', minHeight: 44, width: '100%' }}
                />
                {googleStatus && (
                  <Typography variant="caption" color="text.secondary">
                    {googleStatus}
                  </Typography>
                )}
                {googleError && (
                  <Alert severity="warning" sx={{ width: '100%' }}>
                    {googleError}
                  </Alert>
                )}
              </Stack>
            )}
            <TextField
              label={t('authEntry.email')}
              inputRef={signupEmailInputRef}
              type="email"
              name="email"
              autoComplete="email"
              required
              value={signupForm.email}
              onChange={(event) => {
                const { value } = event.target;
                setSignupForm((prev) => ({ ...prev, email: value }));
                if (signupFieldErrors.email) setSignupFieldErrors((prev) => ({ ...prev, email: undefined }));
              }}
              onBlur={() => {
                if (signupForm.email.trim()) {
                  setSignupFieldErrors((prev) => ({ ...prev, email: validateSignupFields(signupForm.email, null, t).email }));
                }
              }}
              error={Boolean(signupFieldErrors.email)}
              helperText={signupFieldErrors.email}
              inputProps={{ inputMode: 'email', autoCapitalize: 'none', autoCorrect: 'off', spellCheck: false }}
              fullWidth
              placeholder="nombre@gmail.com"
              sx={dialogFieldSx}
            />
            {(signupIntent === 'artist_profile' || claimArtistId !== null) && (
              <Stack spacing={1}>
                <Typography variant="subtitle2">{t('authEntry.existingArtist')}</Typography>
                <Autocomplete
                  options={claimableArtists}
                  getOptionLabel={(option) => option.apDisplayName}
                  value={selectedClaim}
                  loading={fanArtistsQuery.isFetching}
                  onChange={(_, option) => setClaimArtistId(option?.apArtistId ?? null)}
                  noOptionsText={fanArtistsQuery.isFetching ? t('authEntry.searchingArtists') : t('authEntry.noClaims')}
                  renderInput={(params) => (
                    <TextField
                      {...params}
                      label={t('authEntry.claimOptional')}
                      helperText={t('authEntry.claimHint')}
                      sx={dialogFieldSx}
                      InputProps={{
                        ...params.InputProps,
                        endAdornment: (
                          <>
                            {fanArtistsQuery.isFetching ? <CircularProgress color="inherit" size={16} /> : null}
                            {params.InputProps.endAdornment}
                          </>
                        ),
                      }}
                    />
                  )}
                />
                {claimArtistId && !selectedClaim && (
                  <Alert severity="warning">{t('authEntry.chosenClaimUnavailable')}</Alert>
                )}
              </Stack>
            )}
            <TextField
              label={t('authEntry.password')}
              inputRef={signupPasswordInputRef}
              type={showSignupPassword ? 'text' : 'password'}
              name="newPassword"
              autoComplete="new-password"
              required
              value={signupForm.password}
              onChange={(event) => {
                const { value } = event.target;
                setSignupForm((prev) => ({ ...prev, password: value }));
                if (signupFieldErrors.password) setSignupFieldErrors((prev) => ({ ...prev, password: undefined }));
              }}
              fullWidth
              error={Boolean(signupFieldErrors.password)}
              helperText={signupFieldErrors.password ?? passwordHint}
              InputProps={{
                endAdornment: (
                  <InputAdornment position="end">
                    <IconButton
                      edge="end"
                      size="small"
                      aria-label={showSignupPassword ? t('authEntry.hidePassword') : t('authEntry.showPassword')}
                      onClick={() => setShowSignupPassword((prev) => !prev)}
                      onMouseDown={(event) => event.preventDefault()}
                    >
                      {showSignupPassword ? <VisibilityOffIcon fontSize="small" /> : <VisibilityIcon fontSize="small" />}
                    </IconButton>
                  </InputAdornment>
                ),
              }}
              sx={dialogFieldSx}
            />
            {signupFeedback && signupFeedback.type !== 'info' && (
              <Alert severity={signupFeedback.type}>
                {signupFeedback.message}
              </Alert>
            )}
            </Stack>
          </DialogContent>
          <Typography id="signup-consent-notice" variant="body2" color="text.secondary" sx={{ px: 3, pb: 1 }}>
            <Trans
              i18nKey="authEntry.signupClickwrap"
              components={{
                terms: <Link href={i18n.resolvedLanguage?.startsWith('es') ? '/account/terms-es.html' : '/account/terms.html'} target="_blank" rel="noreferrer" />,
                privacy: <Link href={i18n.resolvedLanguage?.startsWith('es') ? '/account/privacy-es.html' : '/account/privacy.html'} target="_blank" rel="noreferrer" />,
              }}
            />
          </Typography>
          <DialogActions>
            <Button type="button" onClick={closeSignupDialog}>{t('authEntry.haveAccount')}</Button>
            <Button
              type="submit"
              variant="contained"
              disabled={signupMutation.isPending || servicePreparing}
              aria-describedby="signup-consent-notice"
              aria-busy={signupMutation.isPending}
              startIcon={signupMutation.isPending ? <CircularProgress size={16} color="inherit" /> : undefined}
            >
              {signupMutation.isPending ? t('authEntry.creating') : servicePreparing ? t('authEntry.preparing') : t('authEntry.createEnter')}
            </Button>
          </DialogActions>
        </Box>
      </Dialog>

    </Box>
  );
}
