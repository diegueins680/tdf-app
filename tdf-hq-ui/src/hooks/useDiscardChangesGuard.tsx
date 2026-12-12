import { useEffect, useRef, useState, type ReactNode } from 'react';
import ConfirmDialog from '../components/ConfirmDialog';

interface DiscardChangesGuardOptions {
  /** Whether the guarded dialog is open. */
  open: boolean;
  /** Serialized form values; the form is dirty when this differs from its value before the person touched it. */
  snapshot: string;
  /** Closes the guarded dialog (discarding what was typed). */
  onClose: () => void;
  /** While true (e.g. saving) close requests are ignored. */
  busy?: boolean;
}

interface DiscardChangesGuard {
  /** Spread on the guarded `<Dialog>`: records that the person started editing. */
  interactionProps: {
    onChangeCapture: () => void;
    onInputCapture: () => void;
    onKeyDownCapture: () => void;
    onPointerDownCapture: () => void;
  };
  /** Use as the `<Dialog onClose>`: a backdrop click never drops a dirty form; Esc asks first. */
  handleDialogClose: (event: unknown, reason?: string) => void;
  /** Use on Cancelar / close buttons: asks before discarding a dirty form. */
  requestClose: () => void;
  /** Render next to the guarded dialog. */
  discardDialog: ReactNode;
}

/**
 * Protects a form dialog from losing typed data: values set by the page when the dialog opens
 * are the baseline; once the person interacts, any difference from that baseline is "dirty".
 */
export function useDiscardChangesGuard({ open, snapshot, onClose, busy = false }: DiscardChangesGuardOptions): DiscardChangesGuard {
  const baseline = useRef(snapshot);
  const interacted = useRef(false);
  const [confirmOpen, setConfirmOpen] = useState(false);

  useEffect(() => {
    if (open) return;
    interacted.current = false;
    setConfirmOpen(false);
  }, [open]);

  useEffect(() => {
    if (!interacted.current) baseline.current = snapshot;
  });

  const markInteracted = () => {
    interacted.current = true;
  };
  const isDirty = () => interacted.current && baseline.current !== snapshot;

  const requestClose = () => {
    if (busy) return;
    if (isDirty()) {
      setConfirmOpen(true);
      return;
    }
    onClose();
  };

  const handleDialogClose = (_event: unknown, reason?: string) => {
    if (reason === 'backdropClick' && isDirty()) return;
    requestClose();
  };

  return {
    interactionProps: {
      onChangeCapture: markInteracted,
      onInputCapture: markInteracted,
      onKeyDownCapture: markInteracted,
      onPointerDownCapture: markInteracted,
    },
    handleDialogClose,
    requestClose,
    discardDialog: (
      <ConfirmDialog
        open={confirmOpen}
        onClose={() => setConfirmOpen(false)}
        onConfirm={() => {
          setConfirmOpen(false);
          onClose();
        }}
        title="¿Descartar los cambios?"
        description="Lo que escribiste en este formulario se perderá."
        confirmLabel="Descartar"
        cancelLabel="Seguir editando"
        severity="warning"
      />
    ),
  };
}
