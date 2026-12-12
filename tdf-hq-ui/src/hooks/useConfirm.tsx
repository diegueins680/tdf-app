import { useCallback, useRef, useState, type ReactNode } from 'react';
import ConfirmDialog from '../components/ConfirmDialog';

export interface ConfirmOptions {
  title: string;
  description: string;
  confirmLabel: string;
  cancelLabel?: string;
  severity?: 'danger' | 'warning' | 'info';
}

/**
 * In-app replacement for `window.confirm`: `await confirm({...})` resolves to true only when
 * the person presses the confirm button. Render `confirmDialog` once in the component.
 */
export function useConfirm(): { confirm: (options: ConfirmOptions) => Promise<boolean>; confirmDialog: ReactNode } {
  const [options, setOptions] = useState<ConfirmOptions | null>(null);
  const [open, setOpen] = useState(false);
  const resolver = useRef<((confirmed: boolean) => void) | null>(null);

  const confirm = useCallback((next: ConfirmOptions) => new Promise<boolean>((resolve) => {
    // A second request while one is open answers the first as "no".
    resolver.current?.(false);
    resolver.current = resolve;
    setOptions(next);
    setOpen(true);
  }), []);

  const settle = (confirmed: boolean) => {
    resolver.current?.(confirmed);
    resolver.current = null;
    setOpen(false);
  };

  return {
    confirm,
    confirmDialog: options ? (
      <ConfirmDialog
        open={open}
        title={options.title}
        description={options.description}
        confirmLabel={options.confirmLabel}
        cancelLabel={options.cancelLabel ?? 'Volver'}
        severity={options.severity ?? 'warning'}
        onClose={() => settle(false)}
        onConfirm={() => settle(true)}
      />
    ) : null,
  };
}
