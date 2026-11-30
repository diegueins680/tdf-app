import type { MusicEntitlement, MusicPurchase } from './musicReleases';

// A buyer can hold several purchase entitlements for one release version (a
// second format, or an earlier order since refunded and bought again). Only the
// entitlement issued by this order may be downloaded after its payment.
export const entitlementForPurchase = (
  entitlements: readonly MusicEntitlement[], purchase: Pick<MusicPurchase, 'id'>,
): MusicEntitlement | undefined => entitlements.find((item) =>
  item.sourceKind === 'purchase' && item.status === 'active' && item.purchaseOrderId === purchase.id);
