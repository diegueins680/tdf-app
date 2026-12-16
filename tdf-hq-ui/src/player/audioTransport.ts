import { createContext, type RefObject } from 'react';

export type AudioMode = 'radio' | 'music';
export const AudioTransport = createContext<{
  element: RefObject<HTMLAudioElement | null>;
  mode: AudioMode;
  select: (mode: AudioMode) => void;
  hasMusic: boolean;
} | null>(null);
