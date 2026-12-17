import { useQuery } from '@tanstack/react-query';
import { Alert, Button } from '@mui/material';
import { Link as RouterLink } from 'react-router-dom';
import { SocialEventsAPI } from '../../api/socialEvents';

export const REFUND_APPROVALS_PATH = '/social/eventos?vista=reembolsos';

/**
 * Points organizers and admins to the refund dashboard while requests wait
 * for a decision. Renders nothing when none wait or the list cannot load.
 */
export default function RefundQueueBanner() {
  const queueQuery = useQuery({
    queryKey: ['refund-queue', 'pending'],
    queryFn: () => SocialEventsAPI.listRefundQueue('pending'),
    retry: false,
  });
  const pending = queueQuery.data ?? [];
  if (pending.length === 0) return null;
  const decidable = pending.filter((item) => item.rqiCanApprove).length;
  return (
    <Alert
      severity="warning"
      action={(
        <Button component={RouterLink} to={REFUND_APPROVALS_PATH} color="inherit" size="small">
          Revisar
        </Button>
      )}
    >
      {pending.length === 1 ? 'Hay 1 solicitud de reembolso pendiente' : `Hay ${pending.length} solicitudes de reembolso pendientes`}
      {decidable > 0 && decidable < pending.length ? ` (${decidable} puedes aprobarlas tú)` : ''}.
    </Alert>
  );
}
