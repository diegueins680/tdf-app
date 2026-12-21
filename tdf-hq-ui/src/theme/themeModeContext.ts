import { createContext, useContext } from 'react';
import type { PaletteMode } from '@mui/material';

// Kept apart from AppThemeProvider so a shell can offer the appearance choice
// without loading the provider's catalogue and API modules.
export type ThemeModePreference = PaletteMode | 'system';

export interface ThemeModeContextValue {
  /** Resolved palette mode currently rendered by MUI. */
  mode: PaletteMode;
  /** Persisted user choice. `system` follows the OS in real time. */
  preference: ThemeModePreference;
  preferenceId: string;
  options: readonly ThemeModeOption[];
  catalogSource: 'network' | 'emergency';
  catalogLoading: boolean;
  catalogError: boolean;
  toggleMode: () => void;
  setModeById: (modeId: string) => void;
}

export interface ThemeModeOption {
  id: string;
  code: ThemeModePreference;
  label: string;
}

export const ThemeModeContext = createContext<ThemeModeContextValue | undefined>(undefined);

/** For shells that also render outside the provider (isolated tests, embeds): no appearance control there. */
export function useOptionalThemeMode(): ThemeModeContextValue | undefined {
  return useContext(ThemeModeContext);
}
