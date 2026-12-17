import { lazy } from 'react';
import { useSearchParams } from 'react-router-dom';

const SocialEventsPage = lazy(() => import('./SocialEventsPage'));
const RefundApprovalsPage = lazy(() => import('./RefundApprovalsPage'));

/** /social/eventos, or its refund approvals view at ?vista=reembolsos. */
export default function SocialEventsRoute() {
  const [searchParams] = useSearchParams();
  return searchParams.get('vista') === 'reembolsos' ? <RefundApprovalsPage /> : <SocialEventsPage />;
}
