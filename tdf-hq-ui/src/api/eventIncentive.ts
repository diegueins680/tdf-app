import { get, post, postEmpty } from './client';

/**
 * EVT-INCENTIVE-001: an event's incentive vouchers. The public type carries
 * the offer only; a voucher code is sent solely to the account that earned it.
 */
export interface IncentiveCampaign {
  incentiveText: string;
  startsAt: string;
  validFrom: string;
  validUntil: string;
  accountAction: boolean;
  followAction: boolean;
  momentAction: boolean;
  followPartyId?: number | null;
  followName?: string | null;
}

export interface IncentiveVoucher {
  code: string;
  issuedAt: string;
  redeemedAt?: string | null;
}

export interface IncentiveActionState {
  /** `account`, `follow` or `moment`. */
  action: string;
  available: boolean;
  completed: boolean;
  voucher?: IncentiveVoucher | null;
}

export interface MyIncentive {
  verified: boolean;
  hasEmail: boolean;
  open: boolean;
  actions: IncentiveActionState[];
}

export interface IncentiveRedemption {
  action: string;
  incentiveText: string;
  holderName: string;
  redeemedAt: string;
}

export interface IncentiveSummary {
  actions: { action: string; issued: number; redeemed: number }[];
}

const publicBase = (eventId: number) => `/public/events/${eventId}/incentive`;
const memberBase = (eventId: number) => `/social-events/events/${eventId}/incentive`;

export const EventIncentiveAPI = {
  getCampaign: async (eventId: number): Promise<IncentiveCampaign | null> =>
    (await get<{ campaign?: IncentiveCampaign | null }>(publicBase(eventId))).campaign ?? null,
  /** Issues every voucher the account has earned and answers its state. Safe to repeat. */
  claim: (eventId: number) => postEmpty<MyIncentive>(`${memberBase(eventId)}/claim`),
  sendEmailCode: (eventId: number) => postEmpty<void>(`${memberBase(eventId)}/email-code`),
  confirmEmailCode: (eventId: number, code: string) =>
    post<MyIncentive>(`${memberBase(eventId)}/email-code/confirm`, { code }),
  redeem: (eventId: number, code: string) =>
    post<IncentiveRedemption>(`${memberBase(eventId)}/redeem`, { code }),
  getSummary: (eventId: number) => get<IncentiveSummary>(`${memberBase(eventId)}/summary`),
};

/** The stable code at the start of a refusal body, for example `incentive_voucher_used`. */
export const incentiveErrorCode = (message: string): string | null =>
  /(incentive_[a-z_]+):/.exec(message)?.[1] ?? null;

export const incentiveCampaignQueryKey = (eventId: number) => ['event-incentive-campaign', eventId] as const;
export const incentiveMineQueryKey = (eventId: number, account: string) => ['event-incentive-mine', eventId, account] as const;
export const incentiveSummaryQueryKey = (eventId: number) => ['event-incentive-summary', eventId] as const;
