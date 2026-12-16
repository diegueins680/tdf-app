// Non-authorizing marketing labels, never authentication or reward capabilities.
// A syntax check cannot distinguish arbitrary opaque secrets from legitimate
// labels; do not put credentials in any acquisition parameter.
export function cleanReferralLabel(value: unknown): string | undefined {
  if (typeof value !== 'string') return undefined;
  const label = value.trim();
  // Reject contact values, control characters, URLs, numeric-only phone/IDs,
  // and oversized labels without truncating them into a different identifier.
  return /^[A-Za-z0-9_-]{1,80}$/.test(label) && /[A-Za-z]/.test(label) ? label : undefined;
}

export function isReferralProperty(name: string): boolean {
  const normalized = name.replace(/[^a-z\d]/gi, '').toLowerCase();
  return ['ref', 'referral', 'referralcode', 'initialref', 'initialreferral', 'initialreferralcode',
    'attributionref', 'attributionreferral', 'attributionreferralcode'].includes(normalized);
}
