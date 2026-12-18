import { act, fireEvent, render, screen, waitFor } from '@testing-library/react';
import {
  datafastBuyerErrors,
  emptyDatafastBuyerForm,
  prepareDatafastBuyer,
  toDatafastBuyerDetails,
  useDatafastBuyerPrompt,
  type DatafastBuyerDetails,
} from './DatafastBuyerFields';

// Valid check digits for synthetic Ecuadorian identifiers.
const CEDULA = '1710034065';
const RUC = '1793215092001';

describe('Datafast buyer details', () => {
  it('requires a valid document and address and never fills placeholders', () => {
    const errors = datafastBuyerErrors(emptyDatafastBuyerForm());
    expect(errors.document).toBe('La cédula no es válida.');
    expect(errors.street).toBe('Ingresa tu dirección (hasta 100 caracteres).');
    expect(prepareDatafastBuyer(emptyDatafastBuyerForm()).buyer).toBeNull();
  });

  it('accepts a cédula or RUC and omits empty optional fields', () => {
    const cedula = prepareDatafastBuyer({ ...emptyDatafastBuyerForm(), document: CEDULA, street: ' Av. Amazonas N34 ' });
    expect(cedula.buyer).toEqual({ documentType: 'cedula', document: CEDULA, street: 'Av. Amazonas N34', country: 'EC' });
    const ruc = prepareDatafastBuyer({
      ...emptyDatafastBuyerForm(), documentType: 'ruc', document: RUC, street: 'Quito', middleName: 'Andrés', postcode: '170102',
    });
    expect(ruc.buyer).toEqual({
      documentType: 'ruc', document: RUC, street: 'Quito', middleName: 'Andrés', postcode: '170102', country: 'EC',
    });
  });

  it('restores the leading zero a buyer dropped from a cédula', () => {
    const base = { ...emptyDatafastBuyerForm(), street: 'Quito' };
    expect(prepareDatafastBuyer({ ...base, document: '912345675' }).buyer?.document).toBe('0912345675');
    expect(datafastBuyerErrors({ ...base, document: '912345674' }).document).toBeDefined();
    expect(datafastBuyerErrors({ ...base, document: '12345675' }).document).toBeDefined();
    expect(datafastBuyerErrors({ ...base, documentType: 'ruc', document: '912345675' }).document).toBeDefined();
  });

  it('bounds the optional middle name and postcode', () => {
    const base = { ...emptyDatafastBuyerForm(), document: CEDULA, street: 'Quito' };
    expect(datafastBuyerErrors({ ...base, middleName: 'A' }).middleName).toBeDefined();
    expect(datafastBuyerErrors({ ...base, postcode: '17 01 02' }).postcode).toBeDefined();
    expect(toDatafastBuyerDetails({ ...base, document: '17-1003 4065' }).document).toBe(CEDULA);
  });
});

function PromptHarness({ onResult }: { onResult: (buyer: DatafastBuyerDetails | null) => void }) {
  const prompt = useDatafastBuyerPrompt();
  return (
    <>
      <button type="button" onClick={() => { void prompt.requestBuyer().then(onResult); }}>pagar</button>
      {prompt.dialog}
    </>
  );
}

describe('useDatafastBuyerPrompt', () => {
  it('blocks the checkout until the buyer details are valid', async () => {
    const results: (DatafastBuyerDetails | null)[] = [];
    render(<PromptHarness onResult={(buyer) => results.push(buyer)} />);
    fireEvent.click(screen.getByText('pagar'));
    fireEvent.click(await screen.findByRole('button', { name: 'Continuar' }));
    expect(await screen.findByText('La cédula no es válida.')).toBeTruthy();
    expect(results).toEqual([]);

    fireEvent.change(screen.getByLabelText(/Número de documento/), { target: { value: CEDULA } });
    fireEvent.change(screen.getByLabelText(/Dirección/), { target: { value: 'Av. Amazonas N34' } });
    await act(async () => { fireEvent.click(screen.getByRole('button', { name: 'Continuar' })); });
    await waitFor(() => expect(results).toEqual([
      { documentType: 'cedula', document: CEDULA, street: 'Av. Amazonas N34', country: 'EC' },
    ]));
  });

  it('resolves null when the buyer cancels', async () => {
    const results: (DatafastBuyerDetails | null)[] = [];
    render(<PromptHarness onResult={(buyer) => results.push(buyer)} />);
    fireEvent.click(screen.getByText('pagar'));
    await act(async () => { fireEvent.click(await screen.findByRole('button', { name: 'Cancelar' })); });
    await waitFor(() => expect(results).toEqual([null]));
  });
});
