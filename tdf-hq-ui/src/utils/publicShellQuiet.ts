import { createContext, useContext, useEffect } from 'react';

/**
 * A page that ended in a dead end (a missing artist, a withdrawn event, a 404)
 * tells the public shell, so the shell stops inviting the visitor to try TDF
 * Mobile next to the news that what they came for is not there.
 */
export const PublicShellQuietContext = createContext<((quiet: boolean) => void) | null>(null);

export function useQuietPublicShell(active = true): void {
  const report = useContext(PublicShellQuietContext);
  useEffect(() => {
    if (!active || !report) return undefined;
    report(true);
    return () => report(false);
  }, [active, report]);
}
