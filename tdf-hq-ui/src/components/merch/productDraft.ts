import type { MerchProduct, MerchProductRequest } from '../../api/merch';
import { readMerchIntegerInput, readMerchMoneyInput } from '../../utils/merch';

// MKT-MERCH-GALLERY-001: one editable shape for a new product and for a saved
// one, so creating and correcting a product ask the same questions.

type VariantRequest = MerchProductRequest['variants'][number];

export type VariantDraft = Omit<VariantRequest, 'priceMinor' | 'weightGrams' | 'stockOnHand' | 'optionValues'> & {
  price: string;
  weightGrams: string;
  stockOnHand: string;
  size: string;
  color: string;
  /** Options other than size and colour that the product already had; kept as they are. */
  otherOptions: Record<string, string>;
  /** True once a unit is reserved or sold: stock then changes only in stock control. */
  stockLocked: boolean;
};

export type ProductDraft = Omit<MerchProductRequest, 'variants' | 'leadTimeDays'> & {
  leadTimeDays: string;
  variants: VariantDraft[];
};

/** The option names buyers see. Stored with the variant, so they are data, not labels. */
export const SIZE_OPTION = 'Talla';
export const COLOR_OPTION = 'Color';

export const emptyVariant = (): VariantDraft => ({
  id: null, sku: '', name: '', size: '', color: '', otherOptions: {}, price: '10.00', compareAtPriceMinor: null,
  currency: 'USD', weightGrams: '200', customsDescription: null, stockMode: 'finite', stockOnHand: '0',
  reorderThreshold: 0, active: true, stockLocked: false,
});

export const initialProduct = (): ProductDraft => ({
  slug: '', name: '', description: '', category: 'apparel', visibility: 'public', availabilityMode: 'in_stock',
  preorderReleaseAt: null, publishAt: null, unpublishAt: null, buyerLimit: null, policyId: null, leadTimeDays: '',
  variants: [emptyVariant()],
});

/**
 * The name a product's only variant gets when the seller gives it no size,
 * colour or name: there is nothing to choose between. With size or colour the
 * name comes from them, so buyers never read "Única" next to "L / Negro".
 */
export const SINGLE_VARIANT_NAME = 'Única';

const minorToInput = (minor: number) => `${Math.trunc(minor / 100)}.${String(minor % 100).padStart(2, '0')}`;

export const draftFromProduct = (product: MerchProduct): ProductDraft => ({
  slug: product.slug,
  name: product.name,
  description: product.description ?? '',
  category: product.category,
  visibility: product.visibility ?? 'public',
  availabilityMode: product.availabilityMode,
  preorderReleaseAt: product.preorderReleaseAt ?? null,
  publishAt: product.publishAt ?? null,
  unpublishAt: product.unpublishAt ?? null,
  buyerLimit: product.buyerLimit ?? null,
  policyId: product.policyId ?? null,
  leadTimeDays: product.leadTimeDays ? String(product.leadTimeDays) : '',
  variants: (product.variants ?? []).map((variant) => {
    const { [SIZE_OPTION]: size = '', [COLOR_OPTION]: color = '', ...otherOptions } = variant.optionValues ?? {};
    return {
      id: variant.id, sku: variant.sku, name: variant.name, size, color, otherOptions,
      price: minorToInput(variant.priceMinor), compareAtPriceMinor: variant.compareAtPriceMinor ?? null,
      currency: variant.currency, weightGrams: String(variant.weightGrams), customsDescription: null,
      stockMode: variant.stockMode, stockOnHand: String(variant.stockOnHand ?? 0),
      reorderThreshold: variant.reorderThreshold ?? 0, active: variant.active,
      stockLocked: (variant.stockReserved ?? 0) > 0 || (variant.stockSold ?? 0) > 0,
    };
  }),
});

/** A readable variant name from its options, used when the seller leaves the name empty. */
export const variantNameFromOptions = (variant: Pick<VariantDraft, 'size' | 'color'>) =>
  [variant.size.trim(), variant.color.trim()].filter(Boolean).join(' / ');

/** The name a variant is saved with: the seller's, else size and colour, else "Única" for an only variant. */
export const resolvedVariantName = (variant: Pick<VariantDraft, 'name' | 'size' | 'color'>, variantCount: number) =>
  variant.name.trim() || variantNameFromOptions(variant) || (variantCount === 1 ? SINGLE_VARIANT_NAME : '');

export interface DraftProblem { index: number; field: 'price' | 'weightGrams' | 'stockOnHand' | 'leadTimeDays' | 'preorderReleaseAt'; message: string }

/** The day a preorder ships, as the date input shows it (Ecuador has no daylight saving: UTC-5). */
export const preorderReleaseDay = (releaseAt: string | null | undefined) => {
  if (!releaseAt) return '';
  const instant = new Date(releaseAt);
  if (Number.isNaN(instant.getTime())) return '';
  return new Date(instant.getTime() - 5 * 3600 * 1000).toISOString().slice(0, 10);
};
/** Midnight in Ecuador of the chosen day, or null when the field is empty or not a date. */
export const preorderReleaseAtFromDay = (day: string) =>
  /^\d{4}-\d{2}-\d{2}$/.test(day) && !Number.isNaN(new Date(`${day}T05:00:00Z`).getTime()) ? `${day}T05:00:00Z` : null;
export const preorderReleaseMissing = (draft: Pick<ProductDraft, 'availabilityMode' | 'preorderReleaseAt'>): boolean =>
  draft.availabilityMode === 'preorder' && !draft.preorderReleaseAt;

export function readProductDraft(draft: ProductDraft, language: 'es' | 'en'):
  { request: MerchProductRequest; problems: [] } | { request: null; problems: DraftProblem[] } {
  const problems: DraftProblem[] = [];
  const madeToOrder = draft.availabilityMode === 'made_to_order';
  let leadTimeDays: number | null = null;
  if (madeToOrder && draft.leadTimeDays.trim()) {
    const lead = readMerchIntegerInput(draft.leadTimeDays, language, 1, 180);
    if (lead.value === null) problems.push({ index: -1, field: 'leadTimeDays', message: lead.error ?? '' });
    leadTimeDays = lead.value;
  }
  if (preorderReleaseMissing(draft)) {
    problems.push({ index: -1, field: 'preorderReleaseAt', message: language === 'en' ? 'Choose the day the preorder ships.' : 'Elige el día en que se entrega la preventa.' });
  }
  const variants = draft.variants.map((variant, index) => {
    const { price, weightGrams, stockOnHand, size, color, otherOptions, stockLocked: _stockLocked, ...rest } = variant;
    const amount = readMerchMoneyInput(price, language, { required: true, positive: true });
    const weight = readMerchIntegerInput(weightGrams, language, 1, 100000);
    const stock = madeToOrder && !variant.stockLocked ? { value: 0, error: null } : readMerchIntegerInput(stockOnHand, language);
    if (amount.error || amount.minor === null) problems.push({ index, field: 'price', message: amount.error ?? '' });
    if (weight.value === null) problems.push({ index, field: 'weightGrams', message: weight.error ?? '' });
    if (stock.value === null) problems.push({ index, field: 'stockOnHand', message: stock.error ?? '' });
    const optionValues: Record<string, string> = { ...otherOptions };
    if (size.trim()) optionValues[SIZE_OPTION] = size.trim();
    if (color.trim()) optionValues[COLOR_OPTION] = color.trim();
    return {
      ...rest,
      name: resolvedVariantName(variant, draft.variants.length),
      optionValues,
      priceMinor: amount.minor ?? 0,
      weightGrams: weight.value ?? 0,
      stockOnHand: stock.value ?? 0,
      stockMode: variant.stockLocked ? rest.stockMode : (madeToOrder ? 'made_to_order' as const : 'finite' as const),
    };
  });
  if (problems.length > 0) return { request: null, problems };
  const { leadTimeDays: _lead, variants: _variants, ...product } = draft;
  // A release day only means something for a preorder; other modes must not keep a stale one.
  const preorderReleaseAt = draft.availabilityMode === 'preorder' ? draft.preorderReleaseAt : null;
  return { request: { ...product, preorderReleaseAt, leadTimeDays, variants }, problems: [] };
}
