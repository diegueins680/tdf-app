import type { MerchStorefront } from '../../api/merch';

// MKT-BRAND-TOUR-001: the first-arrival guide is derived from what the seller
// has actually done (server state), never from a remembered checklist, so it
// is the same on her phone and on a computer and cannot claim a step she has
// not completed.

export type MerchTourStepId = 'profile' | 'store' | 'policies' | 'product' | 'photos' | 'payout' | 'review' | 'discount';

export type MerchTourTarget =
  | { kind: 'link'; to: string }
  | { kind: 'application' }
  | { kind: 'discounts' }
  | { kind: 'payout' }
  | { kind: 'tab'; tab: 'catalog' | 'settings' };

export interface MerchTourStep {
  id: MerchTourStepId;
  done: boolean;
  /** An optional step never holds the guide back: it is offered, not required. */
  optional: boolean;
  title: string;
  body: string;
  action: string;
  target: MerchTourTarget;
}

export interface MerchTourInput {
  hasSellingProfile: boolean;
  store?: Pick<MerchStorefront, 'applicationStatus' | 'setup'> | null;
  language: 'es' | 'en';
}

type Copy = Readonly<Record<MerchTourStepId, readonly [title: string, body: string, action: string]>>;

const spanish: Copy = {
  profile: [
    'Crea el perfil de tu marca',
    'Es tu página pública en TDF: nombre, descripción, ciudad y enlaces. Elige el tipo “Marca” y publícalo.',
    'Crear perfil',
  ],
  store: [
    'Abre tu tienda',
    'Elige el perfil de tu marca, el nombre de la tienda y su dirección web. Con tu invitación queda aprobada al instante.',
    'Abrir tienda',
  ],
  policies: [
    'Define envíos y devoluciones',
    'Escribe cómo entregas y qué pasa si alguien quiere devolver. Luego agrega al menos una forma de entrega: envío nacional o retiro coordinado.',
    'Ir a políticas y entrega',
  ],
  product: [
    'Crea tu primer producto',
    'Ponle nombre, descripción y precio. Agrega una variante por cada talla o color. Si lo haces por encargo, elige “Bajo pedido”.',
    'Crear producto',
  ],
  photos: [
    'Sube las fotos',
    'Tu galería: sube varias fotos por producto. La primera es la portada. Describe cada foto para quien no puede verla.',
    'Subir fotos',
  ],
  payout: [
    'Agrega tus datos de facturación y pago',
    'Tu RUC o RIMPE y la cuenta donde TDF te transfiere lo vendido. Tú vendes y facturas tus productos; TDF cobra por ti.',
    'Agregar datos',
  ],
  review: [
    'Envía a revisión',
    'TDF revisa cada producto antes de publicarlo. Ve a tu lista de productos y toca «Enviar a revisión» en cada uno. Cuando se aprueba, aparece en tu tienda y en los clasificados.',
    'Ir a mis productos',
  ],
  discount: [
    'Crea un código de descuento (opcional)',
    'Para tus amigos, un lanzamiento o una feria: un porcentaje o un monto fijo, con fechas, límite de usos y compra mínima si quieres. El descuento lo asumes tú.',
    'Crear código',
  ],
};

const english: Copy = {
  profile: [
    'Create your brand profile',
    'Your public page on TDF: name, description, city and links. Choose the “Brand” type and publish it.',
    'Create profile',
  ],
  store: [
    'Open your store',
    'Pick your brand profile, the store name and its web address. With your invitation it is approved at once.',
    'Open store',
  ],
  policies: [
    'Set shipping and returns',
    'Say how you deliver and what happens with returns. Then add at least one delivery option: national shipping or coordinated pickup.',
    'Go to policies and delivery',
  ],
  product: [
    'Create your first product',
    'Give it a name, description and price. Add one variant per size or colour. Choose “Made to order” if you make it on request.',
    'Create product',
  ],
  photos: [
    'Upload the photos',
    'Your gallery: upload several photos per product. The first one is the cover. Describe each photo for people who cannot see it.',
    'Upload photos',
  ],
  payout: [
    'Add your invoicing and payout details',
    'Your RUC or RIMPE and the account TDF transfers your sales to. You sell and invoice your products; TDF collects for you.',
    'Add details',
  ],
  review: [
    'Submit for review',
    'TDF reviews each product before it goes public. Go to your product list and press “Submit for review” on each one. Once approved it appears in your store and in the classifieds.',
    'Go to my products',
  ],
  discount: [
    'Create a discount code (optional)',
    'For friends, a launch or a fair: a percentage or a fixed amount, with dates, a usage cap and a minimum purchase if you like. You pay for the discount.',
    'Create code',
  ],
};

const targets: Readonly<Record<MerchTourStepId, MerchTourTarget>> = {
  // ?tipo=brand opens the create form with the type "Marca" already chosen.
  profile: { kind: 'link', to: '/mis-clasificados?tipo=brand' },
  store: { kind: 'application' },
  policies: { kind: 'tab', tab: 'settings' },
  product: { kind: 'tab', tab: 'catalog' },
  photos: { kind: 'tab', tab: 'catalog' },
  payout: { kind: 'payout' },
  review: { kind: 'tab', tab: 'catalog' },
  discount: { kind: 'discounts' },
};

const optionalSteps: readonly MerchTourStepId[] = ['discount'];

export function buildMerchSellerTour({ hasSellingProfile, store, language }: MerchTourInput): MerchTourStep[] {
  const copy = language === 'en' ? english : spanish;
  const setup = store?.setup;
  const hasStore = Boolean(store);
  const done: Readonly<Record<MerchTourStepId, boolean>> = {
    profile: hasSellingProfile || hasStore,
    store: hasStore,
    policies: Boolean(setup?.hasActivePolicy) && (setup?.activeShippingZones ?? 0) > 0,
    product: (setup?.products ?? 0) > 0,
    photos: (setup?.productsWithImages ?? 0) > 0,
    payout: (setup?.payoutDetails ?? 'missing') !== 'missing',
    review: (setup?.productsSubmitted ?? 0) > 0,
    discount: (setup?.discountCodes ?? 0) > 0,
  };
  return (Object.keys(targets) as MerchTourStepId[]).map((id) => ({
    id,
    done: done[id],
    optional: optionalSteps.includes(id),
    title: copy[id][0],
    body: copy[id][1],
    action: copy[id][2],
    target: targets[id],
  }));
}

/** The step the guide opens on: the first required one still to do, in order. */
export const nextMerchTourStep = (steps: readonly MerchTourStep[]): MerchTourStep | undefined =>
  steps.find((step) => !step.done && !step.optional);
