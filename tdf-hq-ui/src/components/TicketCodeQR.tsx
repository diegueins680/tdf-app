import { Alert, Box, Stack, Typography } from '@mui/material';
import { useEffect, useRef, useState } from 'react';
import QRCode from 'qrcode';

interface Props {
  code: string;
  english: boolean;
}

/**
 * The admission QR for one ticket code, drawn in the browser (the code is never sent anywhere).
 * Same encoding as the order page credential, so the door scanner reads either.
 */
export default function TicketCodeQR({ code, english }: Props) {
  const canvas = useRef<HTMLCanvasElement>(null);
  const [failed, setFailed] = useState(false);

  useEffect(() => {
    let active = true;
    setFailed(false);
    const target = canvas.current;
    if (!target) return undefined;
    try {
      void QRCode.toCanvas(target, code, {
        scale: 8, margin: 4, errorCorrectionLevel: 'M',
        color: { dark: '#000000', light: '#ffffff' },
      }).catch(() => { if (active) setFailed(true); });
    } catch {
      setFailed(true);
    }
    return () => { active = false; };
  }, [code]);

  return (
    <Stack spacing={0.75} alignItems="center" sx={{ minWidth: 0 }}>
      <Box
        role="img"
        aria-label={english ? `Admission QR for ticket ${code}` : `QR de ingreso de la entrada ${code}`}
        sx={{ bgcolor: '#ffffff', p: 1, borderRadius: 1, lineHeight: 0, display: failed ? 'none' : 'block' }}
      >
        <canvas
          ref={canvas}
          aria-hidden
          style={{ width: '100%', maxWidth: 240, height: 'auto' }}
        />
      </Box>
      {failed && (
        <Alert severity="warning" sx={{ width: '100%' }}>
          {english
            ? 'We could not draw the QR. Show this code at the door instead.'
            : 'No pudimos dibujar el QR. Muestra este código en la entrada.'}
        </Alert>
      )}
      <Typography variant="body2" sx={{ fontFamily: 'monospace', overflowWrap: 'anywhere' }}>{code}</Typography>
    </Stack>
  );
}
