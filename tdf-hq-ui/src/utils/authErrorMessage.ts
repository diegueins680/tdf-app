import type { TFunction } from 'i18next';

type AuthErrorCode = 'network' | 'timeout' | 'credentials' | 'invalid-email' | 'reset-token' | 'starting' | 'response';

// Preserve the existing API message for non-UI consumers; views translate stable codes.
export class AuthRequestError extends Error {
  constructor(readonly code: AuthErrorCode, message: string) {
    super(message);
    this.name = 'AuthRequestError';
  }
}

export function authErrorMessage(error: unknown, t: TFunction, fallback: string): string {
  if (error instanceof AuthRequestError) {
    switch (error.code) {
      case 'network': return t('authEntry.networkError');
      case 'timeout': return t('authEntry.timeoutError');
      case 'invalid-email': return t('authEntry.emailInvalid');
      case 'credentials': return t('authEntry.invalidCredentials');
      case 'reset-token': return t('authEntry.resetTokenExpired');
      case 'starting': return t('authEntry.servicePreparing');
    }
  }
  // The sign-up API answers an already registered email in English.
  if (error instanceof Error && /^account already exists for this email\.?$/i.test(error.message.trim())) {
    return t('authEntry.accountExists');
  }
  return error instanceof Error && error.message.trim() ? error.message : t(fallback);
}
