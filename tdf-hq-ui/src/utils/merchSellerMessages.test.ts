import { describe, expect, it } from '@jest/globals';
import type { MerchPermissions } from '../api/merch';
import {
  MAX_PRODUCT_PHOTO_BYTES, hasMerchSellerAccess, merchMemberRoleLabel, merchMemberStatusLabel, merchPermissionLabel,
  merchSellerErrorMessage, productPhotoProblem, productPhotoUploadErrorMessage, productReviewGaps, productStatusErrorMessage,
} from './merchSellerMessages';

const refusal = (status: number, message: string) => Object.assign(new Error(message), { status });
const notReady = refusal(409, 'Product needs an active variant, a validated image, and an active store policy before review');
type Product = Parameters<typeof productReviewGaps>[0];
type Store = Parameters<typeof productReviewGaps>[1];
const product = (overrides: Record<string, unknown> = {}) => ({ variants: [{ active: true }], images: [{ id: 'i' }], ...overrides }) as unknown as Product;
const store = (hasActivePolicy: boolean) => ({ setup: { hasActivePolicy } }) as unknown as Store;

describe('seller panel wording', () => {
  it('puts the refusals a new seller meets into plain Spanish', () => {
    expect(merchSellerErrorMessage(refusal(400, 'Variant SKUs must be unique'), 'es')).toBe('Dos variantes tienen el mismo SKU. Pon un código distinto a cada variante.');
    const ineligible = merchSellerErrorMessage(refusal(409, 'The profile or store slug is already in use, or the profile is not eligible'), 'es');
    expect(ineligible).toContain('«Marca»');
    expect(ineligible).not.toMatch(/slug|eligible/);
    expect(merchSellerErrorMessage(refusal(409, 'The selected profile is not eligible for a merch store'), 'es')).toBe(ineligible);
    expect(merchSellerErrorMessage(refusal(400, 'Variant SKUs must be unique'), 'en')).toContain('same SKU');
  });

  it('never passes unknown server English through, but keeps wording this app wrote', () => {
    const fallback = ['No pudimos guardar el producto.', 'We could not save the product.'] as const;
    expect(merchSellerErrorMessage(refusal(400, 'slug must be lowercase'), 'es', fallback)).toBe('No pudimos guardar el producto.');
    expect(merchSellerErrorMessage(refusal(400, 'slug must be lowercase'), 'es')).toBe('Revisa los datos e inténtalo de nuevo.');
    expect(merchSellerErrorMessage(refusal(503, 'upstream'), 'es', fallback)).toBe('Tuvimos un problema. Inténtalo de nuevo en unos minutos.');
    expect(merchSellerErrorMessage(new Error('Elige el día en que se entrega la preventa.'), 'es', fallback)).toBe('Elige el día en que se entrega la preventa.');
    expect(merchSellerErrorMessage(new TypeError('Failed to fetch'), 'es', fallback)).toBe('Sin conexión. Revisa tu internet e inténtalo de nuevo.');
    expect(merchSellerErrorMessage(refusal(400, 'slug must be lowercase'), 'en', fallback)).toBe('We could not save the product.');
  });

  it('says what a product still needs before review', () => {
    expect(productReviewGaps(product({ images: [] }), store(true), 'es')).toEqual(['sube al menos una foto del producto']);
    expect(productReviewGaps(product({ variants: [{ active: false }] }), store(false), 'es')).toHaveLength(2);
    expect(productStatusErrorMessage(notReady, product({ images: [] }), store(true), 'es')).toBe('Todavía no se puede enviar a revisión. Primero: sube al menos una foto del producto.');
    // Nothing visibly missing (for example a photo still being checked): the full list.
    expect(productStatusErrorMessage(notReady, product(), store(true), 'es')).toContain('una variante activa, al menos una foto y las políticas');
    expect(productStatusErrorMessage(refusal(409, 'Product status transition is not allowed'), product(), store(true), 'es')).toContain('No pudimos cambiar el estado del producto');
  });

  it('explains a photo that is too heavy or of the wrong kind, naming the 10 MB limit', () => {
    expect(productPhotoProblem({ size: MAX_PRODUCT_PHOTO_BYTES + 1, type: 'image/jpeg' }, 'es')).toContain('más de 10 MB');
    expect(productPhotoProblem({ size: MAX_PRODUCT_PHOTO_BYTES, type: 'image/png' }, 'es')).toBeNull();
    expect(productPhotoProblem({ size: 10, type: 'image/webp' }, 'es')).toBe('Solo se aceptan fotos JPEG o PNG.');
    expect(productPhotoUploadErrorMessage(refusal(400, 'Image must be between 1 byte and 10 MB'), 'es')).toContain('10 MB');
    expect(productPhotoUploadErrorMessage(refusal(413, 'Request Entity Too Large'), 'es')).toContain('como máximo 10 MB');
    expect(productPhotoUploadErrorMessage(refusal(400, 'Image bytes are invalid or unsupported'), 'es')).toContain('JPEG o PNG');
  });

  it('names team roles, states and permissions in words', () => {
    expect(merchMemberRoleLabel('owner', 'es')).toBe('Dueña o dueño de la tienda');
    expect(merchMemberStatusLabel('accepted', 'es')).toBe('Activo');
    expect(merchMemberStatusLabel('pending', 'es')).toBe('Invitación pendiente');
    // The same keys the seller page lists as checkboxes.
    const all: MerchPermissions = { catalog: true, stock: true, orders: true, fulfillment: true, finance: true, settings: true };
    const keys = Object.keys(all) as (keyof MerchPermissions)[];
    const labels = keys.map((key) => merchPermissionLabel(key, 'es'));
    expect(labels).toEqual(['Productos y fotos', 'Existencias', 'Ver pedidos', 'Preparar y enviar pedidos', 'Ver ventas y pagos', 'Políticas, entrega y equipo']);
    for (const key of keys) expect(labels).not.toContain(key);
  });

  it('treats a store or a redeemed invitation as seller access, and nothing else', () => {
    expect(hasMerchSellerAccess([{ id: 's' }], 'none')).toBe(true);
    expect(hasMerchSellerAccess([], 'redeemed')).toBe(true);
    expect(hasMerchSellerAccess(undefined, 'store_opened')).toBe(true);
    for (const status of ['none', 'pending', 'revoked', 'expired', undefined, null]) expect(hasMerchSellerAccess([], status)).toBe(false);
  });
});
