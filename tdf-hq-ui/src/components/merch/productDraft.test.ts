import { describe, expect, it } from '@jest/globals';
import type { MerchProduct } from '../../api/merch';
import { COLOR_OPTION, SINGLE_VARIANT_NAME, SIZE_OPTION, draftFromProduct, initialProduct, preorderReleaseAtFromDay, preorderReleaseDay, readProductDraft, resolvedVariantName } from './productDraft';
import { movePhoto } from './MerchProductPhotos';
import { describeDiscount, normalizeDiscountCodeInput, readDiscountForm } from './MerchDiscountCodesPanel';

const saved = {
  id: 'p1', storeId: 's1', slug: 'camiseta', name: 'Camiseta', description: 'Algodón', category: 'apparel', status: 'draft',
  visibility: 'public', availabilityMode: 'made_to_order', leadTimeDays: 7,
  variants: [
    { id: 'v1', sku: 'CAMI-M', name: 'M / Negro', optionValues: { Talla: 'M', Color: 'Negro', Tela: 'Algodón' }, priceMinor: 2550, currency: 'USD', weightGrams: 200, stockMode: 'made_to_order', stockOnHand: 0, stockReserved: 0, stockSold: 0, active: true, version: 1 },
    { id: 'v2', sku: 'CAMI-L', name: 'L / Negro', optionValues: { Talla: 'L', Color: 'Negro' }, priceMinor: 2550, currency: 'USD', weightGrams: 220, stockMode: 'finite', stockOnHand: 4, stockReserved: 1, stockSold: 2, active: true, version: 3 },
  ],
} as unknown as MerchProduct;

describe('product draft', () => {
  it('turns size and colour into the options a buyer chooses between', () => {
    const draft = initialProduct();
    draft.name = 'Camiseta'; draft.slug = 'camiseta'; draft.description = 'Algodón';
    draft.variants[0] = { ...draft.variants[0]!, name: '', sku: 'CAMI-M', size: ' M ', color: 'Negro', price: '25,50' };
    const read = readProductDraft(draft, 'es');
    expect(read.request?.variants[0]).toMatchObject({
      name: 'M / Negro', optionValues: { [SIZE_OPTION]: 'M', [COLOR_OPTION]: 'Negro' }, priceMinor: 2550, stockMode: 'finite',
    });
    expect(read.request?.leadTimeDays).toBeNull();
  });

  it('starts the first variant without a name, and names an only variant "Única" just when nothing else was given', () => {
    const draft = initialProduct();
    expect(draft.variants).toHaveLength(1);
    expect(draft.variants[0]?.name).toBe('');
    draft.variants[0] = { ...draft.variants[0]!, sku: 'POSTER' };
    expect(readProductDraft(draft, 'es').request?.variants[0]?.name).toBe(SINGLE_VARIANT_NAME);
    draft.variants[0] = { ...draft.variants[0], size: 'L', color: 'Negro' };
    expect(readProductDraft(draft, 'es').request?.variants[0]?.name).toBe('L / Negro');
    draft.variants[0] = { ...draft.variants[0], name: ' Edición especial ' };
    expect(readProductDraft(draft, 'es').request?.variants[0]?.name).toBe('Edición especial');
  });

  it('does not invent a name when there are several variants to tell apart', () => {
    expect(resolvedVariantName({ name: '', size: '', color: '' }, 1)).toBe('Única');
    expect(resolvedVariantName({ name: '', size: '', color: '' }, 2)).toBe('');
    expect(resolvedVariantName({ name: '', size: 'M', color: '' }, 2)).toBe('M');
  });

  it('makes every unsold variant made to order and keeps the lead time', () => {
    const draft = { ...initialProduct(), availabilityMode: 'made_to_order' as const, leadTimeDays: '10' };
    draft.variants[0] = { ...draft.variants[0]!, sku: 'A', stockOnHand: 'no importa' };
    const read = readProductDraft(draft, 'es');
    expect(read.request).toMatchObject({ leadTimeDays: 10 });
    expect(read.request?.variants[0]).toMatchObject({ stockMode: 'made_to_order', stockOnHand: 0 });
  });

  it('reports what is wrong instead of sending a broken product', () => {
    const draft = { ...initialProduct(), availabilityMode: 'made_to_order' as const, leadTimeDays: '900' };
    draft.variants[0] = { ...draft.variants[0]!, price: 'gratis', weightGrams: '0' };
    const read = readProductDraft(draft, 'es');
    expect(read.request).toBeNull();
    expect(read.problems.map((problem) => problem.field)).toEqual(['leadTimeDays', 'price', 'weightGrams']);
  });

  it('asks for the ship day of a preorder and sends it only for a preorder', () => {
    const base = initialProduct();
    base.variants[0] = { ...base.variants[0]!, sku: 'A' };
    const missing = readProductDraft({ ...base, availabilityMode: 'preorder' }, 'es');
    expect(missing.request).toBeNull();
    expect(missing.problems.map((problem) => problem.field)).toEqual(['preorderReleaseAt']);
    const releaseAt = preorderReleaseAtFromDay('2027-02-14');
    expect(releaseAt).toBe('2027-02-14T05:00:00Z');
    expect(preorderReleaseDay(releaseAt)).toBe('2027-02-14');
    expect(preorderReleaseAtFromDay('')).toBeNull();
    expect(readProductDraft({ ...base, availabilityMode: 'preorder', preorderReleaseAt: releaseAt }, 'es').request)
      .toMatchObject({ availabilityMode: 'preorder', preorderReleaseAt: releaseAt });
    expect(readProductDraft({ ...base, preorderReleaseAt: releaseAt }, 'es').request)
      .toMatchObject({ availabilityMode: 'in_stock', preorderReleaseAt: null });
  });

  it('reads a saved product back without losing options or touching stock that has orders', () => {
    const draft = draftFromProduct(saved);
    expect(draft.leadTimeDays).toBe('7');
    expect(draft.variants[0]).toMatchObject({ size: 'M', color: 'Negro', otherOptions: { Tela: 'Algodón' }, price: '25.50', stockLocked: false });
    expect(draft.variants[1]).toMatchObject({ stockLocked: true, stockOnHand: '4' });
    const read = readProductDraft(draft, 'es');
    expect(read.request?.variants[0]?.optionValues).toEqual({ Tela: 'Algodón', Talla: 'M', Color: 'Negro' });
    // The second variant has orders: its stock mode and quantity are sent back unchanged.
    expect(read.request?.variants[1]).toMatchObject({ id: 'v2', stockMode: 'finite', stockOnHand: 4 });
  });
});

describe('photo order', () => {
  it('moves a photo one place and refuses to move past either end', () => {
    expect(movePhoto(['a', 'b', 'c'], 2, -1)).toEqual(['a', 'c', 'b']);
    expect(movePhoto(['a', 'b', 'c'], 0, 1)).toEqual(['b', 'a', 'c']);
    expect(movePhoto(['a', 'b', 'c'], 0, -1)).toBeNull();
    expect(movePhoto(['a', 'b', 'c'], 2, 1)).toBeNull();
  });
});

describe('discount code form', () => {
  const form = { code: 'AMIGOS10', kind: 'percent' as const, percent: '10', amount: '', startsOn: '', endsOn: '', maxRedemptions: '', minSubtotal: '' };

  it('keeps only the characters a code may have', () => {
    expect(normalizeDiscountCodeInput('amigos 10%_ñ-x')).toBe('AMIGOS10-X');
  });

  it('reads a percentage as basis points', () => {
    expect(readDiscountForm(form, 'es')).toEqual({ request: { code: 'AMIGOS10', kind: 'percent', percentBps: 1000 }, error: null });
  });

  it('reads a fixed amount with its cap, minimum purchase and whole-day dates', () => {
    const read = readDiscountForm({ ...form, kind: 'fixed', amount: '5', maxRedemptions: '20', minSubtotal: '30', startsOn: '2027-01-10', endsOn: '2027-01-10' }, 'es');
    expect(read.error).toBeNull();
    expect(read.request).toMatchObject({ kind: 'fixed', amountMinor: 500, maxRedemptions: 20, minSubtotalMinor: 3000 });
    expect(new Date(read.request!.endsAt!).getTime() - new Date(read.request!.startsAt!).getTime()).toBe((24 * 3600 - 1) * 1000);
  });

  it('refuses a percentage over 100, a short code and an end before the start', () => {
    expect(readDiscountForm({ ...form, percent: '150' }, 'es').request).toBeNull();
    expect(readDiscountForm({ ...form, code: 'AB' }, 'es').request).toBeNull();
    expect(readDiscountForm({ ...form, startsOn: '2027-02-02', endsOn: '2027-02-01' }, 'es').request).toBeNull();
  });

  it('describes a code the way the seller typed it', () => {
    expect(describeDiscount({ kind: 'percent', percentBps: 1500, amountMinor: null }, 'es')).toBe('15%');
    expect(describeDiscount({ kind: 'fixed', percentBps: null, amountMinor: 500 }, 'es')).toContain('5');
  });
});
