import { useQuery } from '@tanstack/react-query';
import { Merch } from '../api/merch';
import { useSession } from '../session/SessionContext';
import { hasMerchSellerAccess } from '../services/merchSellerMessages';

/** The answers are reused for this long before the menu asks again. */
export const MERCH_SELLER_ACCESS_STALE_MS = 30 * 60 * 1000;

/**
 * MKT-BRAND-TOUR-001: whether the signed-in account has a merch store or a
 * redeemed merchant invitation, so the menu and "Mis perfiles y anuncios" can
 * offer the way back to "/mi-tienda".
 *
 * It shares the seller panel's two cached reads (same query keys), so opening
 * the panel or redeeming an invitation updates the answer at once. For other
 * accounts the reads happen once and are kept for half an hour; the invitation
 * is only asked for when there is no store. A refusal (pilot closed, flags
 * off, no permission) simply means "no": nothing is shown and nothing retried.
 */
export function useMerchSellerAccess(): boolean {
  const { session } = useSession();
  const signedIn = Boolean(session);
  const stores = useQuery({
    queryKey: ['merch-seller-stores'],
    queryFn: Merch.sellerStores,
    enabled: signedIn,
    retry: false,
    retryOnMount: false,
    staleTime: MERCH_SELLER_ACCESS_STALE_MS,
    refetchOnWindowFocus: false,
  });
  const hasStore = (stores.data?.length ?? 0) > 0;
  const invitation = useQuery({
    queryKey: ['merch-seller-invitation'],
    queryFn: () => Merch.merchantInvitation(),
    enabled: signedIn && !hasStore && (stores.isSuccess || stores.isError),
    retry: false,
    retryOnMount: false,
    staleTime: MERCH_SELLER_ACCESS_STALE_MS,
    refetchOnWindowFocus: false,
  });
  if (!signedIn) return false;
  return hasMerchSellerAccess(stores.isError ? [] : stores.data, invitation.isError ? null : invitation.data?.status);
}
