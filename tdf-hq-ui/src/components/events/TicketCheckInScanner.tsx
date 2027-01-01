import { useEffect, useRef, useState } from 'react';
import { Alert, AlertTitle, Box, Button, Dialog, DialogActions, DialogContent, DialogTitle, Stack, Typography } from '@mui/material';
import type { SocialTicketDTO } from '../../api/socialEvents';
import {
  acceptedOutcome,
  cameraErrorMessage,
  createRecentCodeGate,
  extractTicketCode,
  notATicketOutcome,
  pendingOutcome,
  rejectedOutcome,
  type ScanOutcome,
} from './ticketCheckInScan';

/** Reads the QR text visible in the current video frame, or null when none is found. */
export interface QrFrameDecoder {
  detect: (video: HTMLVideoElement) => Promise<string | null>;
}

interface BarcodeDetectorLike {
  detect: (source: HTMLVideoElement) => Promise<{ rawValue: string }[]>;
}
interface BarcodeDetectorConstructor {
  new (options: { formats: string[] }): BarcodeDetectorLike;
  getSupportedFormats?: () => Promise<string[]>;
}

/** Native BarcodeDetector when the browser has QR support, otherwise jsQR on a canvas frame. */
export async function createDefaultQrDecoder(): Promise<QrFrameDecoder> {
  const Native = (globalThis as { BarcodeDetector?: BarcodeDetectorConstructor }).BarcodeDetector;
  if (Native) {
    try {
      const formats = (await Native.getSupportedFormats?.()) ?? ['qr_code'];
      if (formats.includes('qr_code')) {
        const detector = new Native({ formats: ['qr_code'] });
        return {
          detect: async (video) => {
            const found = await detector.detect(video);
            return found[0]?.rawValue ?? null;
          },
        };
      }
    } catch {
      // Fall through to jsQR.
    }
  }
  const { default: jsQR } = await import('jsqr');
  const canvas = document.createElement('canvas');
  const context = canvas.getContext('2d', { willReadFrequently: true });
  return {
    detect: (video) => {
      const width = video.videoWidth;
      const height = video.videoHeight;
      if (!context || !width || !height) return Promise.resolve(null);
      // Downscale large frames: QR decoding stays fast and accurate at ~640px.
      const scale = Math.min(1, 640 / Math.max(width, height));
      canvas.width = Math.round(width * scale);
      canvas.height = Math.round(height * scale);
      context.drawImage(video, 0, 0, canvas.width, canvas.height);
      const frame = context.getImageData(0, 0, canvas.width, canvas.height);
      const result = jsQR(frame.data, frame.width, frame.height, { inversionAttempts: 'dontInvert' });
      return Promise.resolve(result?.data ?? null);
    },
  };
}

const SCAN_INTERVAL_MS = 250;
const HAVE_CURRENT_DATA = 2;

interface Props {
  open: boolean;
  onClose: () => void;
  /** Admits the code through the event check-in API; rejects with the API error. */
  onCode: (code: string) => Promise<Pick<SocialTicketDTO, 'ticketHolderName'>>;
  createDecoder?: () => Promise<QrFrameDecoder>;
  /** The words for another kind of code (incentive vouchers); tickets when absent. */
  wording?: ScannerWording;
}

/** What the scanner says for the kind of code it reads. */
export interface ScannerWording {
  title: string;
  hint: string;
  counter: string;
  pending: (code: string) => ScanOutcome;
  accepted: (code: string, holderName?: string | null) => ScanOutcome;
  rejected: (code: string, err: unknown) => ScanOutcome;
  unreadable: () => ScanOutcome;
}

const ticketWording: ScannerWording = {
  title: 'Escanear entradas',
  hint: 'Apunta la cámara al QR de la entrada. Se registra solo y puedes seguir con la siguiente.',
  counter: 'Ingresos registrados en esta sesión',
  pending: pendingOutcome,
  accepted: acceptedOutcome,
  rejected: rejectedOutcome,
  unreadable: notATicketOutcome,
};

export default function TicketCheckInScanner({ open, onClose, onCode, createDecoder = createDefaultQrDecoder, wording = ticketWording }: Props) {
  const [video, setVideo] = useState<HTMLVideoElement | null>(null);
  const [cameraError, setCameraError] = useState<string | null>(null);
  const [starting, setStarting] = useState(false);
  const [outcome, setOutcome] = useState<ScanOutcome | null>(null);
  const [admitted, setAdmitted] = useState(0);
  const onCodeRef = useRef(onCode);
  onCodeRef.current = onCode;
  const wordingRef = useRef(wording);
  wordingRef.current = wording;

  useEffect(() => {
    if (!open) {
      setOutcome(null);
      setCameraError(null);
      setAdmitted(0);
    }
  }, [open]);

  useEffect(() => {
    if (!open || !video) return undefined;
    let cancelled = false;
    let stream: MediaStream | null = null;
    let timer: ReturnType<typeof setTimeout> | undefined;
    let busy = false;
    const gate = createRecentCodeGate();

    const stopStream = () => {
      stream?.getTracks().forEach((track) => track.stop());
      stream = null;
    };

    const handle = async (raw: string) => {
      const code = extractTicketCode(raw);
      if (!gate.admit(code ?? raw, Date.now())) return;
      if (!code) {
        setOutcome(wordingRef.current.unreadable());
        return;
      }
      busy = true;
      setOutcome(wordingRef.current.pending(code));
      try {
        const ticket = await onCodeRef.current(code);
        if (cancelled) return;
        setOutcome(wordingRef.current.accepted(code, ticket.ticketHolderName));
        setAdmitted((count) => count + 1);
      } catch (err) {
        if (!cancelled) setOutcome(wordingRef.current.rejected(code, err));
      } finally {
        // Frames are not decoded while busy, so restart the code's window now:
        // a slow check-in must not let the same QR straight back in.
        gate.touch(code, Date.now());
        busy = false;
      }
    };

    const start = async () => {
      setStarting(true);
      setCameraError(null);
      try {
        if (!navigator.mediaDevices?.getUserMedia) {
          throw Object.assign(new Error('No camera API'), { name: 'NoCamera' });
        }
        const media = await navigator.mediaDevices.getUserMedia({
          video: { facingMode: { ideal: 'environment' } },
          audio: false,
        });
        if (cancelled) {
          media.getTracks().forEach((track) => track.stop());
          return;
        }
        stream = media;
        video.srcObject = media;
        video.setAttribute('playsinline', 'true');
        video.muted = true;
        await Promise.resolve(video.play()).catch(() => undefined);
        const decoder = await createDecoder();
        if (cancelled) return;
        setStarting(false);
        const tick = async () => {
          if (cancelled) return;
          if (!busy && video.readyState >= HAVE_CURRENT_DATA) {
            try {
              const raw = await decoder.detect(video);
              if (raw && !cancelled) await handle(raw);
            } catch {
              // A frame that fails to decode is skipped; the next one is tried.
            }
          }
          if (!cancelled) timer = setTimeout(() => void tick(), SCAN_INTERVAL_MS);
        };
        void tick();
      } catch (err) {
        stopStream();
        if (!cancelled) {
          setStarting(false);
          setCameraError(cameraErrorMessage(err));
        }
      }
    };

    void start();
    return () => {
      cancelled = true;
      if (timer) clearTimeout(timer);
      stopStream();
      video.srcObject = null;
    };
  }, [open, video, createDecoder]);

  return (
    <Dialog open={open} onClose={onClose} fullWidth maxWidth="sm">
      <DialogTitle>{wording.title}</DialogTitle>
      <DialogContent>
        <Stack spacing={2}>
          {cameraError ? (
            <Alert severity="warning">{cameraError}</Alert>
          ) : (
            <>
              <Typography variant="body2" color="text.secondary">
                {starting ? 'Abriendo la cámara…' : wording.hint}
              </Typography>
              <Box
                sx={{ position: 'relative', width: '100%', aspectRatio: '4 / 3', bgcolor: 'common.black', borderRadius: 2, overflow: 'hidden' }}
              >
                <video
                  ref={setVideo}
                  aria-label="Vista de la cámara"
                  muted
                  playsInline
                  style={{ width: '100%', height: '100%', objectFit: 'cover' }}
                />
              </Box>
            </>
          )}
          {outcome && (
            <Alert severity={outcome.severity} role="status" aria-live="polite">
              <AlertTitle sx={{ mb: outcome.detail ? 0.5 : 0 }}>{outcome.title}</AlertTitle>
              {outcome.detail}
            </Alert>
          )}
          {admitted > 0 && (
            <Typography variant="body2" color="text.secondary">
              {wording.counter}: {admitted}
            </Typography>
          )}
        </Stack>
      </DialogContent>
      <DialogActions>
        <Button onClick={onClose}>Cerrar</Button>
      </DialogActions>
    </Dialog>
  );
}
