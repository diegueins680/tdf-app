/**
 * Ticket QR codes encode the bare ticket code (`TDF-` + 32 hex digits for current
 * tickets; older tickets may carry other codes). The admission API looks codes up
 * exactly, so a bare value is only trimmed. A URL is accepted too, in case a QR
 * ever links to a ticket: the code comes from a known query parameter or a
 * `TDF-` path segment.
 */
const CODE_PARAMS = ['ticketCode', 'ticket_code', 'code', 'codigo', 'ticket'];
const MAX_CODE_LENGTH = 200;

export function extractTicketCode(raw: string): string | null {
  const text = raw.trim();
  if (!text) return null;
  if (!/^https?:\/\//i.test(text)) {
    return text.length <= MAX_CODE_LENGTH && !/\s/.test(text) ? text : null;
  }
  let url: URL;
  try {
    url = new URL(text);
  } catch {
    return null;
  }
  for (const name of CODE_PARAMS) {
    const value = url.searchParams.get(name)?.trim();
    if (value) return value.length <= MAX_CODE_LENGTH ? value : null;
  }
  const segments = url.pathname.split('/').filter(Boolean).reverse();
  for (const segment of segments) {
    let decoded = segment;
    try {
      decoded = decodeURIComponent(segment);
    } catch {
      continue;
    }
    if (/^TDF-[A-Za-z0-9-]+$/.test(decoded) && decoded.length <= MAX_CODE_LENGTH) return decoded;
  }
  return null;
}

/** Remembers recently submitted codes so a QR held in front of the camera is sent once. */
export function createRecentCodeGate(windowMs = 4000) {
  const seen = new Map<string, number>();
  return {
    admit(code: string, now: number): boolean {
      for (const [key, at] of seen) {
        if (now - at >= windowMs) seen.delete(key);
      }
      const known = seen.has(code);
      // Every sighting restarts the window, so a QR held in view stays suppressed
      // until it has been out of frame for the whole window.
      seen.set(code, now);
      return !known;
    },
    /** Restart a code's window without admitting it, e.g. when its check-in request finishes. */
    touch(code: string, now: number): void {
      seen.set(code, now);
    },
  };
}

export interface ScanOutcome {
  severity: 'info' | 'success' | 'warning' | 'error';
  title: string;
  detail?: string;
}

/** Shown while a newly scanned code is being checked, so an earlier result is never mistaken for it. */
export function pendingOutcome(code: string): ScanOutcome {
  return { severity: 'info', title: 'Verificando entrada…', detail: code };
}

export function acceptedOutcome(code: string, holderName?: string | null): ScanOutcome {
  const holder = holderName?.trim();
  return { severity: 'success', title: 'Entrada válida: ingreso registrado', detail: holder ? `${holder} · ${code}` : code };
}

export function rejectedOutcome(code: string, err: unknown): ScanOutcome {
  const message = err instanceof Error ? err.message : '';
  // ApiError carries the HTTP status; read it structurally so this helper stays free of the API client.
  const status = typeof (err as { status?: unknown } | null)?.status === 'number' ? (err as { status: number }).status : 0;
  if (status === 409 && /already checked in/i.test(message)) {
    return { severity: 'warning', title: 'Esta entrada ya fue usada', detail: code };
  }
  if (status === 404) {
    return { severity: 'error', title: 'Entrada no válida para este evento', detail: code };
  }
  if (status === 409) {
    const reason = /payment is not confirmed/i.test(message)
      ? 'El pago no está confirmado.'
      : /cancelled/i.test(message)
        ? 'La entrada fue anulada.'
        : /refunded/i.test(message)
          ? 'La entrada fue reembolsada.'
          : 'La entrada no permite el ingreso.';
    return { severity: 'error', title: 'Entrada no válida', detail: `${reason} ${code}` };
  }
  return {
    severity: 'error',
    title: 'No se pudo registrar el ingreso',
    detail: message ? `${message} Intenta de nuevo o escribe el código.` : 'Intenta de nuevo o escribe el código.',
  };
}

export function notATicketOutcome(): ScanOutcome {
  return { severity: 'error', title: 'Este QR no es una entrada', detail: 'Escanea el QR de la entrada o escribe el código.' };
}

/** Spanish message for a camera that cannot start, pointing staff back to the typed field. */
export function cameraErrorMessage(err: unknown): string {
  const name = err instanceof Error || err instanceof DOMException ? err.name : '';
  const fallback = 'Cierra esta ventana y escribe el código en el campo «Código ticket para check-in».';
  if (name === 'NotAllowedError' || name === 'SecurityError') {
    return `No tenemos permiso para usar la cámara. Actívalo en el navegador o ${fallback.charAt(0).toLowerCase()}${fallback.slice(1)}`;
  }
  if (name === 'NotFoundError' || name === 'OverconstrainedError' || name === 'NoCamera') {
    return `No encontramos una cámara en este dispositivo. ${fallback}`;
  }
  if (name === 'NotReadableError') {
    return `La cámara está ocupada por otra aplicación. ${fallback}`;
  }
  return `No se pudo abrir la cámara. ${fallback}`;
}
