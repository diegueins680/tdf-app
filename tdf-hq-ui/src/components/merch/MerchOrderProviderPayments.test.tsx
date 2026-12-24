import { jest } from '@jest/globals';
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import type { MerchDatafastCheckout, MerchOrder, MerchPaypalOrder } from '../../api/merch';
import type { DatafastBuyerDetails } from '../../api/datafastBuyer';

const createPaypalOrder = jest.fn<(orderId: string, token: string) => Promise<MerchPaypalOrder>>();
const capturePaypalOrder = jest.fn<(orderId: string, token: string, paypalOrderId: string) => Promise<MerchOrder>>();
const createDatafastCheckout = jest.fn<(orderId: string, token: string, buyer?: DatafastBuyerDetails) => Promise<MerchDatafastCheckout>>();
const confirmDatafastStatus = jest.fn<(orderId: string, token: string, resourcePath: string) => Promise<MerchOrder>>();
const requestBuyer = jest.fn<() => Promise<DatafastBuyerDetails | null>>();
jest.unstable_mockModule('../../api/merch', () => ({ Merch: { createPaypalOrder, capturePaypalOrder, createDatafastCheckout, confirmDatafastStatus } }));
jest.unstable_mockModule('../../utils/env', () => ({ env: { read: () => 'synthetic-paypal-client' } }));
jest.unstable_mockModule('../payments/DatafastBuyerFields', () => ({ useDatafastBuyerPrompt: () => ({ requestBuyer, dialog: null }) }));
const { default: MerchOrderProviderPayments, merchProviderRails, readDatafastReturn } = await import('./MerchOrderProviderPayments');

type Payment = NonNullable<MerchOrder['payment']>;
const order = (payment: Partial<Payment> = {}, paymentStatus = 'pending') => ({
  id: 'order-a', orderNumber: 'TDF-MERCH-SYNTHETIC', currency: 'USD', totalMinor: 2500, paymentStatus,
  payment: { checkoutId: 'checkout-a', checkoutStatus: 'awaiting_payment', expiresAt: '2026-12-23T18:00:00Z', inProgress: false, payable: true, rail: null, datafastEligible: true, ...payment },
}) as unknown as MerchOrder;
const buyer: DatafastBuyerDetails = { documentType: 'cedula', document: '1710034065', street: 'Calle Sintética 123' };
const resourcePath = '/v1/checkouts/SYNTHETIC.CHECKOUT/payment';
const changed = jest.fn<() => Promise<unknown>>();
const locked = jest.fn<(value: boolean) => void>();
const handled = jest.fn<() => void>();
interface PaypalOptions { createOrder: () => string; onApprove: (data: { orderID?: string }) => Promise<void>; onCancel: () => void }
let paypalOptions: PaypalOptions | null;
const mount = (value: MerchOrder, datafastReturn: string | null = null, offered = true) => render(
  <MerchOrderProviderPayments orderId="order-a" token="synthetic-token" order={value} paypalOffered={offered} datafastOffered={offered}
    disabled={false} english={false} datafastReturn={datafastReturn} onDatafastReturnHandled={handled} onSafetyLockChange={locked} onChanged={changed} />,
);
beforeEach(() => {
  paypalOptions = null;
  (window as unknown as { paypal: unknown }).paypal = { Buttons: (options: PaypalOptions) => { paypalOptions = options; return { render: async () => undefined, close: () => undefined }; } };
  createPaypalOrder.mockReset().mockResolvedValue({ pcOrderId: 'order-a', pcPaypalOrderId: 'SYNTHETIC-PAYPAL', pcApprovalUrl: null, pcLookupToken: null });
  capturePaypalOrder.mockReset().mockResolvedValue(order({}, 'paid'));
  createDatafastCheckout.mockReset().mockResolvedValue({ dcOrderId: 'order-a', dcCheckoutId: 'SYNTHETIC.CHECKOUT', dcWidgetUrl: 'https://widget.invalid/v1/paymentWidgets.js?checkoutId=SYNTHETIC.CHECKOUT', dcAmount: '25.00', dcCurrency: 'USD', dcLookupToken: null });
  confirmDatafastStatus.mockReset().mockResolvedValue(order({}, 'paid'));
  requestBuyer.mockReset().mockResolvedValue(buyer);
  changed.mockReset().mockResolvedValue(undefined); locked.mockReset(); handled.mockReset();
});
afterEach(() => { cleanup(); document.querySelectorAll('script').forEach((node) => node.remove()); });

describe('which of PayPal and Datafast a store order can use', () => {
  it('offers what the server reports ready for an order that can start a payment', () => {
    expect(merchProviderRails({ payable: true, rail: null, datafastEligible: true }, true, true)).toEqual(['datafast', 'paypal']);
    expect(merchProviderRails({ payable: true, rail: null, datafastEligible: true }, false, false)).toEqual([]);
    expect(merchProviderRails(null, true, true)).toEqual([]);
  });
  it('leaves out a rail that is not ready and Datafast for an order it cannot describe', () => {
    expect(merchProviderRails({ payable: true, rail: null, datafastEligible: true }, false, true)).toEqual(['datafast']);
    expect(merchProviderRails({ payable: true, rail: null, datafastEligible: false }, true, true)).toEqual(['paypal']);
    expect(merchProviderRails({ payable: true, rail: null }, true, true)).toEqual(['paypal']);
  });
  it('keeps an order on the rail it started and offers nothing once it cannot be paid', () => {
    expect(merchProviderRails({ payable: true, rail: 'paypal', datafastEligible: true }, true, true)).toEqual(['paypal']);
    expect(merchProviderRails({ payable: true, rail: 'datafast', datafastEligible: true }, true, true)).toEqual(['datafast']);
    expect(merchProviderRails({ payable: true, rail: 'hosted', datafastEligible: true }, true, true)).toEqual([]);
    expect(merchProviderRails({ payable: false, rail: 'paypal', datafastEligible: true }, true, true)).toEqual([]);
  });
  it('reads a Datafast return only when it is a payment resource path', () => {
    expect(readDatafastReturn(`?id=SYNTHETIC.CHECKOUT&resourcePath=${encodeURIComponent(resourcePath)}`)).toBe(resourcePath);
    expect(readDatafastReturn('')).toBeNull();
    expect(readDatafastReturn('?id=SYNTHETIC.CHECKOUT')).toBeNull();
    expect(readDatafastReturn('?resourcePath=https%3A%2F%2Fexample.test%2Fv1%2Fcheckouts%2Fx%2Fpayment')).toBeNull();
    expect(readDatafastReturn('?resourcePath=%2Fv1%2Fcheckouts%2Fx%2Fpayment%3Fa%3D1')).toBeNull();
  });
});

describe('paying a store order with PayPal or Datafast', () => {
  it('shows nothing when neither is offered', () => {
    const view = mount(order(), null, false);
    expect(view.container.textContent).toBe('');
  });

  it('captures on the server only the PayPal order the server created', async () => {
    mount(order());
    fireEvent.click(screen.getByRole('button', { name: 'Pagar con PayPal' }));
    await waitFor(() => expect(paypalOptions).not.toBeNull());
    expect(createPaypalOrder).toHaveBeenCalledWith('order-a', 'synthetic-token');
    expect(paypalOptions!.createOrder()).toBe('SYNTHETIC-PAYPAL');
    await act(async () => { await paypalOptions!.onApprove({ orderID: 'ANOTHER-ORDER' }); });
    expect(capturePaypalOrder).not.toHaveBeenCalled();
    expect(screen.getByText(/PayPal devolvió otra referencia/)).toBeTruthy();
    await act(async () => { await paypalOptions!.onApprove({ orderID: 'SYNTHETIC-PAYPAL' }); });
    expect(capturePaypalOrder).toHaveBeenCalledWith('order-a', 'synthetic-token', 'SYNTHETIC-PAYPAL');
    expect(locked).toHaveBeenLastCalledWith(false);
    expect(changed).toHaveBeenCalledTimes(2);
  });

  it('locks other payments when the server cannot confirm a PayPal payment', async () => {
    capturePaypalOrder.mockRejectedValue(new Error('synthetic'));
    mount(order());
    fireEvent.click(screen.getByRole('button', { name: 'Pagar con PayPal' }));
    await waitFor(() => expect(paypalOptions).not.toBeNull());
    await act(async () => { await paypalOptions!.onApprove({ orderID: 'SYNTHETIC-PAYPAL' }); });
    expect(locked).toHaveBeenLastCalledWith(true);
    expect(screen.getByText(/No pagues de nuevo/)).toBeTruthy();
  });

  it('says that nothing was charged when PayPal cannot be started', async () => {
    createPaypalOrder.mockRejectedValue(new Error('synthetic'));
    mount(order());
    fireEvent.click(screen.getByRole('button', { name: 'Pagar con PayPal' }));
    expect(await screen.findByText(/No pudimos iniciar PayPal\. No se cobró nada\./)).toBeTruthy();
    expect(paypalOptions).toBeNull(); expect(locked).not.toHaveBeenCalled();
  });

  it('asks for the buyer details of a new card form and posts it back to this order', async () => {
    mount(order());
    fireEvent.click(screen.getByRole('button', { name: 'Tarjeta · Datafast' }));
    await waitFor(() => expect(createDatafastCheckout).toHaveBeenCalledWith('order-a', 'synthetic-token', buyer));
    const form = await waitFor(() => { const found = document.querySelector<HTMLFormElement>('form.paymentWidgets'); expect(found).not.toBeNull(); return found!; });
    expect(form.getAttribute('action')).toBe(`${window.location.origin}/tienda/orden/order-a`);
    expect(document.querySelector('script[src*="checkoutId=SYNTHETIC.CHECKOUT"]')).not.toBeNull();
  });

  it('starts nothing when the buyer closes the details form', async () => {
    requestBuyer.mockResolvedValue(null);
    mount(order());
    fireEvent.click(screen.getByRole('button', { name: 'Tarjeta · Datafast' }));
    await waitFor(() => expect(requestBuyer).toHaveBeenCalledTimes(1));
    expect(createDatafastCheckout).not.toHaveBeenCalled();
  });

  it('reopens a card form already bound to the order without asking again', async () => {
    mount(order({ rail: 'datafast', inProgress: true }));
    expect(screen.queryByRole('button', { name: 'Pagar con PayPal' })).toBeNull();
    expect(screen.getByText(/solo se puede pagar así/)).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: 'Tarjeta · Datafast' }));
    await waitFor(() => expect(createDatafastCheckout).toHaveBeenCalledWith('order-a', 'synthetic-token', undefined));
    expect(requestBuyer).not.toHaveBeenCalled();
  });

  it('asks the server once about a return from the card form', async () => {
    confirmDatafastStatus.mockResolvedValue(order({ rail: 'datafast', inProgress: true }));
    const view = mount(order({ rail: 'datafast', inProgress: true }), resourcePath);
    await waitFor(() => expect(handled).toHaveBeenCalledTimes(1));
    view.rerender(<MerchOrderProviderPayments orderId="order-a" token="synthetic-token" order={order({ rail: 'datafast', inProgress: true })} paypalOffered datafastOffered
      disabled={false} english={false} datafastReturn={resourcePath} onDatafastReturnHandled={handled} onSafetyLockChange={locked} onChanged={changed} />);
    expect(confirmDatafastStatus).toHaveBeenCalledTimes(1);
    expect(confirmDatafastStatus).toHaveBeenCalledWith('order-a', 'synthetic-token', resourcePath);
    expect(screen.getByText(/Datafast no confirmó ningún pago/)).toBeTruthy();
    expect(locked).toHaveBeenLastCalledWith(false); expect(changed).toHaveBeenCalledTimes(1);
  });

  it('locks other payments when a card return cannot be confirmed', async () => {
    confirmDatafastStatus.mockRejectedValue(new Error('synthetic'));
    mount(order(), resourcePath);
    await waitFor(() => expect(handled).toHaveBeenCalledTimes(1));
    expect(locked).toHaveBeenLastCalledWith(true);
    expect(screen.getByText(/No pagues de nuevo/)).toBeTruthy();
  });
});
