/**
 * A 404 from the API. The web app can be deployed before the API routes it
 * calls, so optional sections hide themselves on this answer and appear once
 * the API is released.
 */
export const isNotFoundError = (error: unknown): boolean =>
  typeof error === 'object' && error !== null && 'status' in error && error.status === 404;

/** React Query retry rule: never repeat a request the API answered with 404. */
export const retryUnlessNotFound = (failures: number, error: unknown): boolean =>
  !isNotFoundError(error) && failures < 3;
