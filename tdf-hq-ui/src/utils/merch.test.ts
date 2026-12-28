import { jest } from '@jest/globals';
import { buildMerchOrdersCsv, formatMerchMoney, localDateTimeInputDefault, localDateTimeInputValue, merchPaymentResumable, merchSellerProcessorFeeLine, merchStatusLabel, readMerchMoneyInput, type MerchOrderExportRow } from './merch';

const order = (overrides: Partial<MerchOrderExportRow> = {}): MerchOrderExportRow => ({
  orderNumber: 'TDF-MERCH-100',
  createdAt: '2026-09-09T14:00:00Z',
  commercialStatus: 'confirmed',
  paymentStatus: 'paid',
  fulfillmentStatus: 'preparing',
  refundStatus: 'none',
  disputeStatus: 'none',
  settlementStatus: 'ready',
  currency: 'USD',
  productSubtotalMinor: 2500,
  taxMinor: 0,
  shippingMinor: 500,
  totalMinor: 3000,
  ...overrides,
});

describe('buildMerchOrdersCsv', () => {
  it('exports operational fields without customer personal data', () => {
    const csv = buildMerchOrdersCsv([order()], 'es');

    expect(csv).toContain('"Pedido"');
    expect(csv).toContain('"TDF-MERCH-100"');
    expect(csv).not.toMatch(/nombre|correo|tel[eé]fono|direcci[oó]n/i);
    expect(csv).not.toContain('Comisión TDF');
  });

  it('includes commission and seller net only when finance data was authorized', () => {
    const csv = buildMerchOrdersCsv([order({ tdfCommissionMinor: 250, sellerNetMinor: 2750 })], 'en');

    expect(csv).toContain('"TDF commission (minor)"');
    expect(csv).toContain('"Seller net (minor)"');
    expect(csv).toContain('"250","2750"');
  });

  it('neutralizes spreadsheet formulas in user-influenced identifiers', () => {
    const csv = buildMerchOrdersCsv([order({ orderNumber: '=HYPERLINK("https://evil.test")' })], 'en');

    expect(csv).toContain('"\'=HYPERLINK(""https://evil.test"")"');
    expect(csv).not.toContain('"=HYPERLINK');
  });
  it('preserves typed negative minor amounts while protecting negative-looking string identifiers', () => {
    const csv = buildMerchOrdersCsv([order({
      orderNumber: '-1+1', totalMinor: -3000, tdfCommissionMinor: -250, sellerNetMinor: -2750,
    })], 'en');

    expect(csv).toContain('"\'-1+1"');
    expect(csv).toContain('"-3000","-250","-2750"');
    expect(csv).not.toContain('"\'-3000"');
  });
});


describe('merch currency amounts', () => {
  it('preserves the last cent and the explicitly requested locale when displaying large amounts', () => {
    expect(formatMerchMoney(Number.MAX_SAFE_INTEGER, 'USD', 'en-US')).toBe('$90,071,992,547,409.91');
    expect(formatMerchMoney(-1, 'USD', 'en-US')).toBe('-$0.01');
    expect(formatMerchMoney(0, 'USD', 'en-US')).toBe('$0.00');
    expect(formatMerchMoney(2550, 'EUR', 'de-DE')).toBe('25,50\u00a0€');
  });
  it('distinguishes optional full-balance blank, required blank, free delivery and positive prices', () => {
    expect(readMerchMoneyInput('', 'en')).toEqual({ minor: null, error: null });
    expect(readMerchMoneyInput('', 'en', { required: true }).error).toBe('Enter an amount.');
    expect(readMerchMoneyInput('0', 'es', { required: true })).toEqual({ minor: 0, error: null });
    expect(readMerchMoneyInput('0', 'en', { positive: true }).error).toMatch(/greater than zero/);
    expect(readMerchMoneyInput('25,50', 'es')).toEqual({ minor: 2550, error: null });
  });
  it.each(['25.505', '-1', '1e2', '90071992547409.92'])('rejects %s without rounding or interpreting it as blank', value => {
    expect(readMerchMoneyInput(value, 'es').error).toMatch(/dos decimales/);
    expect(readMerchMoneyInput(value, 'en').error).toMatch(/two decimals/);
  });
});


describe('merch status vocabulary', () => {
  it('keeps request approval distinct from payment and completed refunds in both languages', () => {
    for (const language of ['es', 'en'] as const) {
      const labels = ['requested', 'approved', 'paid', 'partially_refunded', 'refunded', 'processing', 'held'].map(status => merchStatusLabel(status, language));
      expect(new Set(labels).size).toBe(labels.length);
    }
  });
  it('preserves unknown status information and machine-readable export values', () => {
    expect(merchStatusLabel('future_provider_state', 'es')).toBe('future provider state');
    expect(buildMerchOrdersCsv([order({ paymentStatus: 'partially_refunded', refundStatus: 'none' })], 'es')).toContain('"partially_refunded"');
  });
});

describe('merchPaymentResumable', () => {
  const now = Date.parse('2026-12-23T15:00:00Z');
  const payment = (minutesSinceHoldEnded: number, overrides: Partial<{ checkoutStatus: string; inProgress: boolean }> = {}) => ({
    checkoutStatus: 'processing', inProgress: true,
    expiresAt: new Date(now - minutesSinceHoldEnded * 60_000).toISOString(), ...overrides,
  });

  it('lets a started payment continue after the hold ends, for the grace period only', () => {
    expect(merchPaymentResumable(payment(-5), 'pending', now)).toBe(true);
    expect(merchPaymentResumable(payment(5), 'pending', now)).toBe(true);
    expect(merchPaymentResumable(payment(29), 'pending', now)).toBe(true);
    expect(merchPaymentResumable(payment(30), 'pending', now)).toBe(false);
    expect(merchPaymentResumable(payment(45), 'pending', now)).toBe(false);
  });

  it('refuses when no payment is in progress or the order or checkout is closed', () => {
    expect(merchPaymentResumable(null, 'pending', now)).toBe(false);
    expect(merchPaymentResumable(payment(5, { inProgress: false }), 'pending', now)).toBe(false);
    expect(merchPaymentResumable(payment(5), 'failed', now)).toBe(false);
    expect(merchPaymentResumable(payment(5, { checkoutStatus: 'expired' }), 'pending', now)).toBe(false);
    expect(merchPaymentResumable({ ...payment(5), expiresAt: 'not a date' }, 'pending', now)).toBe(false);
  });
});

describe('merchSellerProcessorFeeLine', () => {
  it('says nothing when the server sent no processor cost (no finance permission)', () => {
    expect(merchSellerProcessorFeeLine({ currency: 'USD' }, 'es')).toBeNull();
  });

  it('never shows an amount for a cost nobody recorded', () => {
    const line = merchSellerProcessorFeeLine({ currency: 'USD', processorFeeStatus: 'unknown', sellerNetMinor: 2295 }, 'es');
    expect(line).toContain('aún sin registrar');
    expect(line).not.toMatch(/\d/);
  });

  it('shows a recorded cost with the net it leaves', () => {
    const line = merchSellerProcessorFeeLine({ currency: 'USD', processorFeeStatus: 'provider_reported', processorFeeMinor: 107, sellerNetMinor: 2188 }, 'en');
    expect(line).toContain('Processor cost');
    expect(line).toContain('1,07');
    expect(line).toContain('21,88');
  });

  it('says a bank transfer has no processor cost', () => {
    expect(merchSellerProcessorFeeLine({ currency: 'USD', processorFeeStatus: 'no_fee', processorFeeMinor: 0, sellerNetMinor: 2295 }, 'es'))
      .toContain('ninguno (transferencia bancaria)');
  });
});

describe('date and time fields of payment evidence', () => {
  it('shows an instant in the browser\'s own time zone, the one the field is read back in', () => {
    const instant = new Date('2026-12-24T14:05:30.000Z');
    // Ecuador is five hours behind UTC all year.
    const offset = jest.spyOn(Date.prototype, 'getTimezoneOffset').mockReturnValue(300);
    try {
      expect(localDateTimeInputValue(instant)).toBe('2026-12-24T09:05');
    } finally {
      offset.mockRestore();
    }
    // Whatever zone the tests run in, the value reads back as the same minute.
    expect(new Date(localDateTimeInputValue(instant)).toISOString()).toBe('2026-12-24T14:05:00.000Z');
  });

  it('starts at this minute when nothing later is required', () => {
    const now = new Date('2026-12-24T15:20:35.000Z');
    const read = (value: string) => new Date(value).toISOString();
    expect(read(localDateTimeInputDefault(now))).toBe('2026-12-24T15:20:00.000Z');
    expect(read(localDateTimeInputDefault(now, null))).toBe('2026-12-24T15:20:00.000Z');
    expect(read(localDateTimeInputDefault(now, 'not a date'))).toBe('2026-12-24T15:20:00.000Z');
    expect(read(localDateTimeInputDefault(now, '2026-12-24T15:19:59.000Z'))).toBe('2026-12-24T15:20:00.000Z');
    expect(read(localDateTimeInputDefault(now, '2026-12-24T15:20:00.000Z'))).toBe('2026-12-24T15:20:00.000Z');
  });

  it('never starts before the moment it must not precede', () => {
    const read = (value: string) => new Date(value).toISOString();
    // Requested at 15:20:10, form opened at 15:20:35: 15:20 would be refused.
    expect(read(localDateTimeInputDefault(new Date('2026-12-24T15:20:35.000Z'), '2026-12-24T15:20:10.000Z')))
      .toBe('2026-12-24T15:21:00.000Z');
    // A browser clock that runs behind the server's still starts after the request.
    expect(read(localDateTimeInputDefault(new Date('2026-12-24T15:10:00.000Z'), '2026-12-24T15:20:10.250Z')))
      .toBe('2026-12-24T15:21:00.000Z');
  });
});
