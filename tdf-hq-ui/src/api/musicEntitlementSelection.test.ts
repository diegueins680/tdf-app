import { entitlementForPurchase } from './musicEntitlementSelection';
import type { MusicEntitlement } from './musicReleases';

const VERSION = '11111111-1111-4111-8111-111111111111';
const ORDER = '22222222-2222-4222-8222-222222222222';
const OTHER_ORDER = '33333333-3333-4333-8333-333333333333';

const entitlement = (overrides: Partial<MusicEntitlement>): MusicEntitlement => ({
  id: '44444444-4444-4444-8444-444444444444', releaseVersionId: VERSION,
  assetId: '55555555-5555-4555-8555-555555555555', sourceKind: 'purchase', purchaseOrderId: ORDER,
  status: 'active', maxDownloads: null, downloadCount: 0, ...overrides,
});

describe('entitlementForPurchase', () => {
  it('selects the entitlement issued by this order, not an earlier one for the same release version', () => {
    // Newest first, as the API lists them: the other order must not win by position.
    const other = entitlement({ id: 'other', purchaseOrderId: OTHER_ORDER });
    const own = entitlement({ id: 'own' });
    expect(entitlementForPurchase([other, own], { id: ORDER })?.id).toBe('own');
  });

  it('returns nothing when only another order holds an entitlement for the release version', () => {
    expect(entitlementForPurchase([entitlement({ purchaseOrderId: OTHER_ORDER })], { id: ORDER })).toBeUndefined();
  });

  it('ignores free and staff grants, and entitlements that are no longer active', () => {
    expect(entitlementForPurchase([
      entitlement({ sourceKind: 'free_grant', purchaseOrderId: null }),
      entitlement({ sourceKind: 'staff_grant', purchaseOrderId: null }),
      entitlement({ status: 'refunded' }),
    ], { id: ORDER })).toBeUndefined();
  });
});
