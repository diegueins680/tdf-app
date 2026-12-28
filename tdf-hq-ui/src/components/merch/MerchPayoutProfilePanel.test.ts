import { emptyPayoutForm, readPayoutForm } from './MerchPayoutProfilePanel';

const filled = () => ({
  ...emptyPayoutForm(),
  taxId: '1790000000001', legalName: 'Marca Sintética', bankName: 'Banco Sintético',
  accountNumber: '22 0012 3456', accountHolderName: 'Marca Sintética', accountHolderId: '1790000000001', accepted: true,
});

describe('payout details form', () => {
  it('reads a complete form and keeps only the digits of the account', () => {
    const { request, error } = readPayoutForm(filled(), 'es');
    expect(error).toBeNull();
    expect(request).toMatchObject({ taxRegime: 'rimpe_emprendedor', taxId: '1790000000001', accountNumber: '2200123456', accountType: 'savings', sellerOfRecordAccepted: true });
  });

  it('asks for a valid RUC, an account and a holder before anything is sent', () => {
    expect(readPayoutForm({ ...filled(), taxId: '123' }, 'es').error).toMatch(/RUC/);
    expect(readPayoutForm({ ...filled(), accountNumber: '123' }, 'es').error).toMatch(/cuenta/);
    expect(readPayoutForm({ ...filled(), accountHolderId: '12345' }, 'en').error).toMatch(/cédula or RUC/);
    expect(readPayoutForm({ ...filled(), taxId: '123' }, 'es').request).toBeNull();
  });

  it('does not send the details until the seller confirms she sells and invoices', () => {
    const { request, error } = readPayoutForm({ ...filled(), accepted: false }, 'es');
    expect(request).toBeNull();
    expect(error).toMatch(/vendes y facturas/);
  });
});
