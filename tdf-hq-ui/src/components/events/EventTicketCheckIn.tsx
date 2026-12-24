import { useState } from 'react';
import { useMutation } from '@tanstack/react-query';
import { Button, Stack, TextField } from '@mui/material';
import QrCodeScannerIcon from '@mui/icons-material/QrCodeScanner';
import PhotoCameraIcon from '@mui/icons-material/PhotoCamera';
import { SocialEventsAPI, type SocialTicketDTO } from '../../api/socialEvents';
import TicketCheckInScanner, { type QrFrameDecoder } from './TicketCheckInScanner';
import { friendlyErrorMessage } from '../../api/errorMessage';

interface Props {
  eventId: string;
  /** Runs after every admitted ticket, typed or scanned. */
  onCheckedIn: (ticket: SocialTicketDTO) => void;
  /** Reports a failed typed check-in; scanned results are shown inside the scanner. */
  onError: (message: string) => void;
  createDecoder?: () => Promise<QrFrameDecoder>;
}

/** Door check-in: the typed code and the camera scanner use the same check-in request. */
export default function EventTicketCheckIn({ eventId, onCheckedIn, onError, createDecoder }: Props) {
  const [code, setCode] = useState('');
  const [scannerOpen, setScannerOpen] = useState(false);
  const checkIn = useMutation({
    mutationFn: (ticketCode: string) => SocialEventsAPI.checkInTicket(eventId, { ticketCheckInTicketCode: ticketCode }),
    onSuccess: (ticket) => onCheckedIn(ticket),
  });

  const submitTyped = () => {
    const typed = code.trim();
    if (!typed) {
      onError('Ingresa el código del ticket para check-in.');
      return;
    }
    checkIn.mutate(typed, {
      onSuccess: () => setCode(''),
      onError: (err) => onError(friendlyErrorMessage(err, 'No se pudo registrar el ingreso.')),
    });
  };

  return (
    <>
      <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
        <TextField
          label="Código ticket para check-in"
          size="small"
          value={code}
          onChange={(e) => setCode(e.target.value)}
          sx={{ flex: 1 }}
        />
        <Button
          variant="outlined"
          size="small"
          startIcon={<QrCodeScannerIcon />}
          onClick={submitTyped}
          disabled={checkIn.isPending || !eventId}
        >
          Check-in
        </Button>
        <Button
          variant="contained"
          size="small"
          startIcon={<PhotoCameraIcon />}
          onClick={() => setScannerOpen(true)}
          disabled={!eventId}
        >
          Escanear con la cámara
        </Button>
      </Stack>
      <TicketCheckInScanner
        open={scannerOpen}
        onClose={() => setScannerOpen(false)}
        onCode={(scanned) => checkIn.mutateAsync(scanned)}
        createDecoder={createDecoder}
      />
    </>
  );
}
