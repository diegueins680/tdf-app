import { buildMerchSellerTour, nextMerchTourStep } from './sellerTourSteps';

const setup = (overrides: Partial<Record<string, number | boolean | string>> = {}) => ({
  hasActivePolicy: false, activeShippingZones: 0, products: 0, productsWithImages: 0, productsSubmitted: 0, productsPublished: 0, ...overrides,
}) as NonNullable<Parameters<typeof buildMerchSellerTour>[0]['store']>['setup'];

describe('merch seller tour', () => {
  it('starts at the brand profile for a newcomer with nothing yet', () => {
    const steps = buildMerchSellerTour({ hasSellingProfile: false, store: null, language: 'es' });
    expect(steps.map((step) => step.id)).toEqual(['profile', 'store', 'policies', 'product', 'photos', 'payout', 'review', 'discount']);
    expect(steps.every((step) => !step.done)).toBe(true);
    expect(nextMerchTourStep(steps)?.id).toBe('profile');
    // The link asks the profile form to start on the type "Marca".
    expect(steps[0]?.target).toEqual({ kind: 'link', to: '/mis-clasificados?tipo=brand' });
  });

  it('moves to opening the store once a selling profile exists', () => {
    const steps = buildMerchSellerTour({ hasSellingProfile: true, store: null, language: 'es' });
    expect(nextMerchTourStep(steps)?.id).toBe('store');
  });

  it('needs both a policy and a delivery zone before policies count as done', () => {
    const onlyPolicy = buildMerchSellerTour({ hasSellingProfile: true, store: { applicationStatus: 'approved', setup: setup({ hasActivePolicy: true }) }, language: 'es' });
    expect(nextMerchTourStep(onlyPolicy)?.id).toBe('policies');
    const both = buildMerchSellerTour({ hasSellingProfile: true, store: { applicationStatus: 'approved', setup: setup({ hasActivePolicy: true, activeShippingZones: 1 }) }, language: 'es' });
    expect(nextMerchTourStep(both)?.id).toBe('product');
  });

  it('resumes at the first step still to do, even when later ones are done', () => {
    const steps = buildMerchSellerTour({ hasSellingProfile: true, store: { applicationStatus: 'approved', setup: setup({ products: 2, productsWithImages: 1 }) }, language: 'en' });
    expect(steps.filter((step) => step.done).map((step) => step.id)).toEqual(['profile', 'store', 'product', 'photos']);
    expect(nextMerchTourStep(steps)?.id).toBe('policies');
    expect(steps[2]?.title).toBe('Set shipping and returns');
  });

  it('has nothing left once a product was submitted and everything else is set', () => {
    const steps = buildMerchSellerTour({ hasSellingProfile: true, store: { applicationStatus: 'approved', setup: setup({ payoutDetails: 'submitted', hasActivePolicy: true, activeShippingZones: 1, products: 1, productsWithImages: 1, productsSubmitted: 1 }) }, language: 'es' });
    expect(nextMerchTourStep(steps)).toBeUndefined();
  });

  it('offers a discount code without ever holding the guide back for it', () => {
    const ready = { hasActivePolicy: true, activeShippingZones: 1, products: 1, productsWithImages: 1, productsSubmitted: 1, payoutDetails: 'verified' };
    const without = buildMerchSellerTour({ hasSellingProfile: true, store: { applicationStatus: 'approved', setup: setup(ready) }, language: 'es' });
    const discount = without.find((step) => step.id === 'discount');
    expect(discount).toMatchObject({ optional: true, done: false, target: { kind: 'discounts' } });
    expect(without.filter((step) => step.optional).map((step) => step.id)).toEqual(['discount']);
    expect(nextMerchTourStep(without)).toBeUndefined();
    const withCode = buildMerchSellerTour({ hasSellingProfile: true, store: { applicationStatus: 'approved', setup: setup({ ...ready, discountCodes: 1 }) }, language: 'es' });
    expect(withCode.find((step) => step.id === 'discount')?.done).toBe(true);
  });

  it('treats a store without progress figures as not set up, never as done', () => {
    const steps = buildMerchSellerTour({ hasSellingProfile: false, store: { applicationStatus: 'approved' }, language: 'es' });
    expect(steps.filter((step) => step.done).map((step) => step.id)).toEqual(['profile', 'store']);
  });
});

describe('merch seller tour: review step', () => {
  it('names its button after what it does: it shows the products, it does not submit them', () => {
    for (const language of ['es', 'en'] as const) {
      const review = buildMerchSellerTour({ hasSellingProfile: true, store: null, language }).find((step) => step.id === 'review');
      expect(review?.target).toEqual({ kind: 'tab', tab: 'catalog' });
      expect(review?.action).toBe(language === 'en' ? 'Go to my products' : 'Ir a mis productos');
      expect(review?.action).not.toBe(review?.title);
    }
  });
});

describe('merch seller tour: payout details', () => {
  it('asks for invoicing and payout details before the first review', () => {
    const steps = buildMerchSellerTour({ hasSellingProfile: true, store: { applicationStatus: 'approved', setup: setup({ hasActivePolicy: true, activeShippingZones: 1, products: 1, productsWithImages: 1 }) }, language: 'es' });
    expect(nextMerchTourStep(steps)).toMatchObject({ id: 'payout', optional: false, target: { kind: 'payout' } });
    const sent = buildMerchSellerTour({ hasSellingProfile: true, store: { applicationStatus: 'approved', setup: setup({ hasActivePolicy: true, activeShippingZones: 1, products: 1, productsWithImages: 1, payoutDetails: 'submitted' }) }, language: 'es' });
    expect(nextMerchTourStep(sent)?.id).toBe('review');
  });
});
