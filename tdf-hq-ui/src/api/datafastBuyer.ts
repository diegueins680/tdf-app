import type { components } from './generated/types';

/** Dataweb phase-two buyer fields; required before a fresh Datafast checkout. */
export type DatafastBuyerDetails = components['schemas']['DatafastBuyerDetails'];

/** Body of every Datafast checkout start; {} reopens a saved checkout. */
export const datafastCheckoutBody = (buyer?: DatafastBuyerDetails): { buyer?: DatafastBuyerDetails } =>
  (buyer ? { buyer } : {});
