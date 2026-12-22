import type { MerchStorefront } from '../../api/merch';

// MKT-BRAND-TOUR-001: the first-arrival guide is derived from what the seller
// has actually done (server state), never from a remembered checklist, so it
// is the same on her phone and on a computer and cannot claim a step she has
// not completed.

export type MerchTourStepId = 'profile' | 'store' | 'policies' | 'product' | 'photos' | 'review';

export type MerchTourTarget =
  | { kind: 'link'; to: string }
  | { kind: 'application' }
  | { kind: 'tab'; tab: 'catalog' | 'settings' };

export interface MerchTourStep {
  id: MerchTourStepId;
  done: boolean;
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
  review: [
    'Envía a revisión',
    'TDF revisa cada producto antes de publicarlo. Cuando se aprueba, aparece en tu tienda y en los clasificados.',
    'Enviar a revisión',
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
  review: [
    'Submit for review',
    'TDF reviews each product before it goes public. Once approved it appears in your store and in the classifieds.',
    'Submit for review',
  ],
};

const targets: Readonly<Record<MerchTourStepId, MerchTourTarget>> = {
  profile: { kind: 'link', to: '/directorio/administrar' },
  store: { kind: 'application' },
  policies: { kind: 'tab', tab: 'settings' },
  product: { kind: 'tab', tab: 'catalog' },
  photos: { kind: 'tab', tab: 'catalog' },
  review: { kind: 'tab', tab: 'catalog' },
};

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
    review: (setup?.productsSubmitted ?? 0) > 0,
  };
  return (Object.keys(targets) as MerchTourStepId[]).map((id) => ({
    id,
    done: done[id],
    title: copy[id][0],
    body: copy[id][1],
    action: copy[id][2],
    target: targets[id],
  }));
}

/** The step the guide opens on: the first one still to do, in order. */
export const nextMerchTourStep = (steps: readonly MerchTourStep[]): MerchTourStep | undefined =>
  steps.find((step) => !step.done);
