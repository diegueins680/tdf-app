import type { MerchPermissions, MerchProduct, MerchStorefront } from '../api/merch';
import type { merchLanguage } from '../utils/merch';
import { friendlyErrorMessage, looksUserFacingSpanish, rawErrorMessage } from '../api/errorMessage';

// MKT-BRAND-TOUR-001: the seller panel speaks to a shop owner, not to staff.
// The API answers refusals in English and names roles and permissions by their
// stored codes; these helpers turn each one into plain words.

type Language = ReturnType<typeof merchLanguage>;
type Words = readonly [es: string, en: string];

const say = (words: Words, language: Language) => words[language === 'en' ? 1 : 0];

/** The biggest photo the API accepts. */
export const MAX_PRODUCT_PHOTO_BYTES = 10 * 1024 * 1024;

function knownRefusal(raw: string): Words | null {
  if (/Variant SKUs must be unique/i.test(raw)) {
    return ['Dos variantes tienen el mismo SKU. Pon un código distinto a cada variante.', 'Two variants share the same SKU. Give each variant its own code.'];
  }
  if (/profile or store slug is already in use|not eligible for a merch store/i.test(raw)) {
    return [
      'No pudimos abrir la tienda. Esa dirección web ya está en uso o el perfil elegido no puede tener tienda: prueba con otra dirección y revisa que el perfil sea de tipo «Marca» y esté publicado.',
      'We could not open the store. That web address is already taken or the chosen profile cannot have a store: try another address and check that the profile type is “Brand” and that it is published.',
    ];
  }
  if (/already has a different store application/i.test(raw)) {
    return ['Este perfil ya tiene una tienda o una solicitud en curso. Actualiza la página para verla.', 'This profile already has a store or a pending application. Reload the page to see it.'];
  }
  if (/needs an active variant, a validated image/i.test(raw)) {
    return [
      'Antes de enviarlo a revisión, el producto necesita una variante activa, al menos una foto y las políticas de envío y devoluciones de la tienda.',
      'Before review, the product needs an active variant, at least one photo and the store’s shipping and return policies.',
    ];
  }
  if (/Image must be between 1 byte and 10 MB/i.test(raw)) {
    return ['La foto pesa más de 10 MB. Elige una más liviana o redúcela antes de subirla.', 'The photo is larger than 10 MB. Choose a lighter one or shrink it before uploading.'];
  }
  if (/Image MIME type and extension|Image bytes are invalid/i.test(raw)) {
    return ['El archivo no es una foto JPEG o PNG válida. Elige otra foto.', 'The file is not a valid JPEG or PNG photo. Choose another one.'];
  }
  return null;
}

const readStatus = (error: unknown): number | null => {
  const status = (error as { status?: unknown } | null)?.status;
  return typeof status === 'number' && Number.isFinite(status) ? status : null;
};

/**
 * One sentence for a seller action that did not go through.
 * - A refusal this panel knows gets its own wording.
 * - An error raised by this app (no HTTP status) was already written for the
 *   person and is shown as written; a lost connection says so.
 * - Any other refusal gets `fallback`, or the general wording for that kind of
 *   failure. Raw server text is shown only when it already reads as Spanish
 *   written for the person.
 */
export function merchSellerErrorMessage(error: unknown, language: Language, fallback?: Words): string {
  const raw = rawErrorMessage(error).trim();
  const known = knownRefusal(raw);
  if (known) return say(known, language);
  const status = readStatus(error);
  if (language === 'en') {
    if (status === null && raw !== '' && !(error instanceof TypeError)) return raw;
    if (status !== null && status >= 500) return 'We had a problem. Try again in a few minutes.';
    return fallback ? fallback[1] : 'We could not complete the action. Try again.';
  }
  if (status === null || status >= 500 || looksUserFacingSpanish(raw) || !fallback) return friendlyErrorMessage(error, fallback?.[0]);
  return fallback[0];
}

type ReviewProduct = Pick<MerchProduct, 'variants' | 'images'>;
type ReviewStore = Pick<MerchStorefront, 'setup'>;

/** What the seller can see is missing before a product may go to review. */
export function productReviewGaps(product: ReviewProduct, store: ReviewStore | null | undefined, language: Language): string[] {
  const gaps: string[] = [];
  if ((product.images ?? []).length === 0) gaps.push(say(['sube al menos una foto del producto', 'upload at least one photo of the product'], language));
  if (!(product.variants ?? []).some((variant) => variant.active)) gaps.push(say(['agrega una variante activa', 'add an active variant'], language));
  if (store?.setup && !store.setup.hasActivePolicy) {
    gaps.push(say(['guarda las políticas de envío y devoluciones (pestaña «Políticas, entrega y descuentos»)', 'save the shipping and return policies (tab “Policies, delivery & discounts”)'], language));
  }
  return gaps;
}

/** The message under a product whose "Enviar a revisión" or "Pausar" was refused. */
export function productStatusErrorMessage(error: unknown, product: ReviewProduct, store: ReviewStore | null | undefined, language: Language): string {
  if (/needs an active variant, a validated image/i.test(rawErrorMessage(error))) {
    const gaps = productReviewGaps(product, store, language);
    if (gaps.length > 0) {
      return language === 'en'
        ? `This product cannot go to review yet. First: ${gaps.join('; ')}.`
        : `Todavía no se puede enviar a revisión. Primero: ${gaps.join('; ')}.`;
    }
  }
  return merchSellerErrorMessage(error, language, [
    'No pudimos cambiar el estado del producto. Actualiza la página e inténtalo de nuevo.',
    'We could not change the product status. Reload the page and try again.',
  ]);
}

/** Why a chosen file cannot be uploaded, before asking the API; null when it can. */
export function productPhotoProblem(file: Pick<File, 'size' | 'type'>, language: Language): string | null {
  if (file.size > MAX_PRODUCT_PHOTO_BYTES) {
    return say(['Esta foto pesa más de 10 MB. Elige una más liviana o redúcela antes de subirla.', 'This photo is larger than 10 MB. Choose a lighter one or shrink it before uploading.'], language);
  }
  if (file.type !== '' && file.type !== 'image/jpeg' && file.type !== 'image/png') {
    return say(['Solo se aceptan fotos JPEG o PNG.', 'Only JPEG or PNG photos are accepted.'], language);
  }
  return null;
}

/** The message after the API refused a photo. */
export const productPhotoUploadErrorMessage = (error: unknown, language: Language): string =>
  merchSellerErrorMessage(error, language, [
    'No pudimos subir la foto. Debe ser JPEG o PNG y pesar como máximo 10 MB.',
    'We could not upload the photo. It must be a JPEG or PNG of at most 10 MB.',
  ]);

export function merchMemberRoleLabel(role: string, language: Language): string {
  if (role === 'owner') return say(['Dueña o dueño de la tienda', 'Store owner'], language);
  if (role === 'collaborator') return say(['Colaborador', 'Collaborator'], language);
  return say(['Integrante', 'Member'], language);
}

/** A member's invitation state, in the same style as `merchStatusLabel`. */
export function merchMemberStatusLabel(status: string, language: Language): string {
  const labels: Record<string, Words> = {
    accepted: ['Activo', 'Active'],
    pending: ['Invitación pendiente', 'Invitation pending'],
    declined: ['Invitación rechazada', 'Invitation declined'],
    revoked: ['Acceso retirado', 'Access removed'],
    expired: ['Invitación vencida', 'Invitation expired'],
  };
  return say(labels[status] ?? ['Estado desconocido', 'Unknown status'], language);
}

/** What each store permission lets a collaborator do. The type keeps this complete. */
export function merchPermissionLabel(permission: keyof MerchPermissions, language: Language): string {
  const labels: Record<keyof MerchPermissions, Words> = {
    catalog: ['Productos y fotos', 'Products and photos'],
    stock: ['Existencias', 'Stock'],
    orders: ['Ver pedidos', 'See orders'],
    fulfillment: ['Preparar y enviar pedidos', 'Prepare and ship orders'],
    finance: ['Ver ventas y pagos', 'See sales and payouts'],
    settings: ['Políticas, entrega y equipo', 'Policies, delivery and team'],
  };
  return say(labels[permission], language);
}

/** Whether these answers mean the account sells, or was invited to sell, on TDF. */
export function hasMerchSellerAccess(stores: readonly unknown[] | null | undefined, invitationStatus: string | null | undefined): boolean {
  return (stores?.length ?? 0) > 0 || invitationStatus === 'redeemed' || invitationStatus === 'store_opened';
}
