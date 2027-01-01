import { jest } from '@jest/globals';
import '@testing-library/jest-dom';
import { render, screen, waitFor, fireEvent } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import type { ReactNode } from 'react';
import type {
  PromoCodeDTO,
  SocialTicketTierDTO,
  StripePaymentIntentDTO,
  TicketPurchaseWithPromoDTO,
} from '../../api/socialEvents';
import type { Stripe, PaymentIntentResult } from '@stripe/stripe-js';
import appI18n from '../../i18n/index';

const validatePromoCode =
  jest.fn<(eventId: string, codeId: string, code?: string, tierId?: string) => Promise<PromoCodeDTO>>();
let checkoutSession = { partyId: 42 };
jest.unstable_mockModule('../../session/SessionContext', () => ({ useSession: () => ({ session: checkoutSession }) }));
const loadCheckoutStripe = jest.fn<() => Promise<Stripe | null>>();
jest.unstable_mockModule('../../utils/checkoutStripe', () => ({ loadCheckoutStripe }));
const createPaymentIntent = jest.fn<(data: TicketPurchaseWithPromoDTO) => Promise<StripePaymentIntentDTO>>();

const GENERAL_ADMISSION_PRICE_CENTS = 5 * 1000;
const GENERAL_ADMISSION_TOTAL_QUANTITY = 100;
const GENERAL_ADMISSION_SOLD_QUANTITY = 5 * 10;
const SAVE_TWENTY_PERCENT_DISCOUNT_BASIS_POINTS = 2 * 10 * 100;
const NO_PROMO_REDEMPTIONS_USED = 0;
const MOCK_PAYMENT_INTENT_AMOUNT_CENTS = GENERAL_ADMISSION_PRICE_CENTS;
const SAVE_TWENTY_PERCENT_OFF_COPY = new RegExp(`${2}${0}% off`, 'i');
const MOCK_ORDER_ID = `order-${[1, 2, 3].join('')}`;

jest.unstable_mockModule('../../api/socialEvents', () => ({
  SocialEventsAPI: { validatePromoCode, createPaymentIntent },
}));

const getStorefront = jest.fn<(eventId: number) => Promise<{ policy: Record<string, unknown> | null } & Record<string, unknown>>>();
jest.unstable_mockModule('../../api/eventTickets', () => ({ EventTickets: { getStorefront } }));

// Stripe.js cannot load in jsdom; stub the SDK so the payment step renders
// without reaching out to the network or hanging on the loader.
jest.unstable_mockModule('@stripe/stripe-js/pure', () => ({
  loadStripe: () => Promise.resolve(null),
}));

const confirmPayment = jest.fn<() => Promise<PaymentIntentResult>>();
const submitElements = jest.fn<() => Promise<{ error?: { message: string } }>>();
let paymentSdkAvailable = false;

jest.unstable_mockModule('@stripe/react-stripe-js', () => ({
  Elements: ({ children }: { children: ReactNode }) => <>{children}</>,
  PaymentElement: () => <div data-testid="stripe-payment-element" />,
  useStripe: () => paymentSdkAvailable ? { confirmPayment } : null,
  useElements: () => paymentSdkAvailable ? { submit: submitElements } : null,
}));

const { StripeCheckoutModal } = await import('../StripeCheckoutModal');

const createWrapper = () => {
  const queryClient = new QueryClient({
    defaultOptions: {
      queries: { retry: false },
      mutations: { retry: false },
    },
  });

  const TestWrapper = ({ children }: { children: ReactNode }) => (
    <QueryClientProvider client={queryClient}>{children}</QueryClientProvider>
  );
  TestWrapper.displayName = 'TestWrapper';
  return TestWrapper;
};

describe('StripeCheckoutModal', () => {
  beforeAll(async () => appI18n.changeLanguage('en'));
  afterAll(async () => appI18n.changeLanguage('es'));
  /**
   * Fixture contract:
   * @precondition tier prices and payment-intent amounts are represented in cents.
   * @invariant promo discounts use the same basis-point contract as PromoCodeField.
   * @postcondition API mocks resolve DTO-compatible checkout payloads.
   */
  const mockTier = {
    ticketTierId: 'tier-1',
    ticketTierEventId: 'event-1',
    ticketTierCode: 'GA',
    ticketTierName: 'General Admission',
    ticketTierPriceCents: GENERAL_ADMISSION_PRICE_CENTS,
    ticketTierCurrency: 'USD',
    ticketTierQuantityTotal: GENERAL_ADMISSION_TOTAL_QUANTITY,
    ticketTierQuantitySold: GENERAL_ADMISSION_SOLD_QUANTITY,
    ticketTierActive: true,
  } satisfies SocialTicketTierDTO;

  const mockOnClose = jest.fn();
  const mockOnSuccess = jest.fn();

  const renderModal = () =>
    render(
      <StripeCheckoutModal
        open={true}
        onClose={mockOnClose}
        eventId="event-1"
        eventTitle="Launch Party"
        tier={mockTier}
        onSuccess={mockOnSuccess}
      />,
      { wrapper: createWrapper() }
    );

  beforeEach(() => {
    jest.clearAllMocks();
    paymentSdkAvailable = false;
    submitElements.mockResolvedValue({});
    loadCheckoutStripe.mockResolvedValue({} as Stripe);
  });

  it('does not reserve under a different session after pending SDK readiness', async () => {
    let resolve!: (client: Stripe) => void;
    loadCheckoutStripe.mockReturnValue(new Promise<Stripe>((done) => { resolve = done; }));
    const view = renderModal();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);
    checkoutSession = { partyId: 43 };
    view.rerender(<StripeCheckoutModal open onClose={mockOnClose} eventId="event-1" eventTitle="Launch Party" tier={mockTier} onSuccess={mockOnSuccess} />);
    resolve({} as Stripe);
    await waitFor(() => expect(screen.getByLabelText(/Your Name/i)).toHaveValue(''));
    expect(createPaymentIntent).not.toHaveBeenCalled();
    expect(mockOnSuccess).not.toHaveBeenCalled();
  });

  it('requires accepting the approved ticket policy before reserving, and binds its version', async () => {
    getStorefront.mockResolvedValue({
      policy: {
        termsVersion: 'event-ticket-terms-v2',
        termsSummary: 'Entradas personales.',
        refundPolicy: 'Reembolso total hasta 48 horas antes.',
      },
    });
    createPaymentIntent.mockResolvedValueOnce({ spiClientSecret: 'secret', spiOrderId: 'order-terms', spiPaymentIntentId: 'intent-terms', spiAmountCents: 5000, spiCurrency: 'USD' });
    render(
      <StripeCheckoutModal open onClose={mockOnClose} eventId="141" eventTitle="Launch Party" tier={mockTier} onSuccess={mockOnSuccess} />,
      { wrapper: createWrapper() },
    );

    const termsButton = await screen.findByRole('button', { name: /Ticket terms/ });
    expect(getStorefront).toHaveBeenCalledWith(141);
    expect(termsButton).toHaveAttribute('aria-expanded', 'false');
    expect(screen.getByRole('button', { name: /Refund policy/ })).toHaveAttribute('aria-expanded', 'false');
    const consent = screen.getByRole('checkbox', { name: /event-ticket-terms-v2/ });
    expect(consent).toHaveAttribute('aria-describedby', 'social-ticket-terms-button social-ticket-refund-policy-button');
    const continueButton = screen.getByRole('button', { name: /Continue to payment/i });
    expect(continueButton).toBeDisabled();

    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);
    await screen.findByText(/Accept the ticket terms and refund policy to continue/);
    expect(createPaymentIntent).not.toHaveBeenCalled();

    fireEvent.click(consent);
    expect(continueButton).toBeEnabled();
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);
    await waitFor(() => expect(createPaymentIntent).toHaveBeenCalledWith(expect.objectContaining({
      ticketPurchaseAcceptedTermsVersion: 'event-ticket-terms-v2',
    })));
  });

  it('asks again when the server reports that the ticket terms changed', async () => {
    getStorefront.mockResolvedValue({
      policy: { termsVersion: 'event-ticket-terms-v2', termsSummary: 'A.', refundPolicy: 'B.' },
    });
    createPaymentIntent.mockRejectedValueOnce(new Error('Ticket terms changed; review the current terms and accept them again'));
    render(
      <StripeCheckoutModal open onClose={mockOnClose} eventId="141" eventTitle="Launch Party" tier={mockTier} onSuccess={mockOnSuccess} />,
      { wrapper: createWrapper() },
    );
    const consent = await screen.findByRole('checkbox', { name: /event-ticket-terms-v2/ });
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.click(consent);
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);

    await screen.findByText(/The ticket terms were updated/);
    expect(screen.getByRole('checkbox', { name: /event-ticket-terms-v2/ })).not.toBeChecked();
    await waitFor(() => expect(getStorefront).toHaveBeenCalledTimes(2));
  });

  it('keeps ticket consent cleared and locked until the changed terms arrive', async () => {
    getStorefront.mockResolvedValueOnce({
      policy: { termsVersion: 'event-ticket-terms-v2', termsSummary: 'A.', refundPolicy: 'B.' },
    });
    let deliverRefreshed!: (value: { policy: Record<string, unknown> }) => void;
    getStorefront.mockReturnValueOnce(new Promise((resolve) => { deliverRefreshed = resolve; }));
    createPaymentIntent.mockRejectedValueOnce(new Error('Ticket terms changed; review the current terms and accept them again'));
    createPaymentIntent.mockResolvedValueOnce({ spiClientSecret: 'secret', spiOrderId: 'order-terms', spiPaymentIntentId: 'intent-terms', spiAmountCents: 5000, spiCurrency: 'USD' });
    render(
      <StripeCheckoutModal open onClose={mockOnClose} eventId="141" eventTitle="Launch Party" tier={mockTier} onSuccess={mockOnSuccess} />,
      { wrapper: createWrapper() },
    );
    fireEvent.click(await screen.findByRole('checkbox', { name: /event-ticket-terms-v2/ }));
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);

    await screen.findByText(/The ticket terms were updated/);
    // The old version is still on screen while the new one loads: it must not be acceptable.
    const staleConsent = screen.getByRole('checkbox', { name: /event-ticket-terms-v2/ });
    expect(staleConsent).not.toBeChecked();
    expect(staleConsent).toBeDisabled();
    expect(screen.getByRole('button', { name: /Continue to payment/i })).toBeDisabled();
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);
    expect(createPaymentIntent).toHaveBeenCalledTimes(1);

    deliverRefreshed({ policy: { termsVersion: 'event-ticket-terms-v3', termsSummary: 'C.', refundPolicy: 'D.' } });
    const freshConsent = await screen.findByRole('checkbox', { name: /event-ticket-terms-v3/ });
    await waitFor(() => expect(freshConsent).toBeEnabled());
    expect(freshConsent).not.toBeChecked();
    fireEvent.click(freshConsent);
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);
    await waitFor(() => expect(createPaymentIntent).toHaveBeenLastCalledWith(expect.objectContaining({
      ticketPurchaseAcceptedTermsVersion: 'event-ticket-terms-v3',
    })));
  });

  it('loads the terms when the server starts requiring them after the dialog opened', async () => {
    getStorefront.mockResolvedValueOnce({ policy: null });
    getStorefront.mockResolvedValueOnce({
      policy: { termsVersion: 'event-ticket-terms-v1', termsSummary: 'A.', refundPolicy: 'B.' },
    });
    createPaymentIntent.mockRejectedValueOnce(new Error('Ticket terms must be accepted before seats can be held'));
    render(
      <StripeCheckoutModal open onClose={mockOnClose} eventId="141" eventTitle="Launch Party" tier={mockTier} onSuccess={mockOnSuccess} />,
      { wrapper: createWrapper() },
    );
    await waitFor(() => expect(screen.getByRole('button', { name: /Continue to payment/i })).toBeEnabled());
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);

    const consent = await screen.findByRole('checkbox', { name: /event-ticket-terms-v1/ });
    expect(consent).not.toBeChecked();
    await waitFor(() => expect(screen.getByRole('button', { name: /Continue to payment/i })).toBeDisabled());
    expect(getStorefront).toHaveBeenCalledTimes(2);
  });

  it('blocks checkout and offers a retry when the ticket policy cannot be loaded', async () => {
    getStorefront.mockRejectedValueOnce(new Error('network down'));
    getStorefront.mockResolvedValueOnce({
      policy: { termsVersion: 'event-ticket-terms-v2', termsSummary: 'A.', refundPolicy: 'B.' },
    });
    render(
      <StripeCheckoutModal open onClose={mockOnClose} eventId="141" eventTitle="Launch Party" tier={mockTier} onSuccess={mockOnSuccess} />,
      { wrapper: createWrapper() },
    );
    await screen.findByText(/We could not load the ticket terms/);
    expect(screen.getByRole('button', { name: /Continue to payment/i })).toBeDisabled();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);
    expect(createPaymentIntent).not.toHaveBeenCalled();

    fireEvent.click(screen.getByRole('button', { name: 'Retry' }));
    await screen.findByRole('checkbox', { name: /event-ticket-terms-v2/ });
    expect(screen.queryByText(/We could not load the ticket terms/)).not.toBeInTheDocument();
  });

  it('requires a separate unticked recording consent for a tier that needs it, and binds its version', async () => {
    getStorefront.mockResolvedValue({
      policy: { termsVersion: 'event-ticket-terms-v2', termsSummary: 'A.', refundPolicy: 'B.' },
      tiers: [{ tierId: 10, recordingConsentRequired: true }],
      recordingConsent: {
        consentVersion: 'recording-consent-v1-2026-12-01',
        consentText: 'Acepto que TDF Records grabe en audio y video mi participación en la jam.',
      },
    });
    createPaymentIntent.mockResolvedValueOnce({ spiClientSecret: 'secret', spiOrderId: 'order-consent', spiPaymentIntentId: 'intent-consent', spiAmountCents: 500, spiCurrency: 'USD' });
    render(
      <StripeCheckoutModal open onClose={mockOnClose} eventId="141" eventTitle="Jam" tier={{ ...mockTier, ticketTierId: '10' }} onSuccess={mockOnSuccess} />,
      { wrapper: createWrapper() },
    );
    const recording = await screen.findByRole('checkbox', { name: /Recording authorization/ });
    expect(recording).not.toBeChecked();
    expect(screen.getByText(/grabe en audio y video/)).toBeInTheDocument();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.click(screen.getByRole('checkbox', { name: /event-ticket-terms-v2/ }));
    const continueButton = screen.getByRole('button', { name: /Continue to payment/i });
    expect(continueButton).toBeDisabled();
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);
    await screen.findByText(/Accept the recording authorization to buy this ticket/);
    expect(createPaymentIntent).not.toHaveBeenCalled();

    fireEvent.click(recording);
    expect(continueButton).toBeEnabled();
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);
    await waitFor(() => expect(createPaymentIntent).toHaveBeenCalledWith(expect.objectContaining({
      ticketPurchaseAcceptedTermsVersion: 'event-ticket-terms-v2',
      ticketPurchaseRecordingConsentVersion: 'recording-consent-v1-2026-12-01',
    })));
  });

  it('asks for recording consent on a free tier the public storefront does not list', async () => {
    getStorefront.mockResolvedValue({
      policy: null,
      tiers: [],
      recordingConsent: { consentVersion: 'recording-consent-v1-2026-12-01', consentText: 'Acepto que TDF Records grabe.' },
    });
    createPaymentIntent.mockResolvedValueOnce({ spiClientSecret: '', spiOrderId: 'order-free', spiPaymentIntentId: '', spiAmountCents: 0, spiCurrency: 'USD' });
    render(
      <StripeCheckoutModal open onClose={mockOnClose} eventId="141" eventTitle="Jam"
        tier={{ ...mockTier, ticketTierId: '11', ticketTierPriceCents: 0, ticketTierRequiresRecordingConsent: true }}
        onSuccess={mockOnSuccess} />,
      { wrapper: createWrapper() },
    );
    const recording = await screen.findByRole('checkbox', { name: /Recording authorization/ });
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    expect(screen.getByRole('button', { name: /Confirm free ticket/i })).toBeDisabled();
    fireEvent.click(recording);
    expect(screen.getByRole('button', { name: /Confirm free ticket/i })).toBeEnabled();
    fireEvent.submit(document.getElementById('stripe-checkout-buyer-details-form')!);
    await waitFor(() => expect(createPaymentIntent).toHaveBeenCalledWith(expect.objectContaining({
      ticketPurchaseTierId: '11',
      ticketPurchaseRecordingConsentVersion: 'recording-consent-v1-2026-12-01',
    })));
    // The server already issued the tickets: confirm them without the card provider or an empty payment step.
    expect(await screen.findByText('Free ticket confirmed!')).toBeInTheDocument();
    expect(loadCheckoutStripe).not.toHaveBeenCalled();
    fireEvent.click(screen.getByRole('button', { name: 'Close' }));
    expect(mockOnSuccess).toHaveBeenCalledTimes(1);
    expect(mockOnSuccess).toHaveBeenCalledWith('order-free');
  });

  it('does not ask for consent when the event has no approved ticket policy', async () => {
    getStorefront.mockResolvedValue({ policy: null });
    render(
      <StripeCheckoutModal open onClose={mockOnClose} eventId="141" eventTitle="Launch Party" tier={mockTier} onSuccess={mockOnSuccess} />,
      { wrapper: createWrapper() },
    );
    await waitFor(() => expect(getStorefront).toHaveBeenCalledWith(141));
    await waitFor(() => expect(screen.getByRole('button', { name: /Continue to payment/i })).toBeEnabled());
    expect(screen.queryByRole('checkbox')).not.toBeInTheDocument();
  });

  it('renders buyer details form on step 1', () => {
    renderModal();

    expect(screen.getByText(/Purchase Tickets/i)).toBeInTheDocument();
    expect(screen.getByLabelText(/Your Name/i)).toBeInTheDocument();
    expect(screen.getByLabelText(/Email/i)).toBeInTheDocument();
    expect(screen.getByLabelText(/Quantity/i)).toBeInTheDocument();
  });

  it('validates buyer details before proceeding', async () => {
    renderModal();

    // Submit the form directly: the submit button's native `required` checks
    // would otherwise block submission in jsdom before the JS fallback runs.
    const buyerForm = document.getElementById('stripe-checkout-buyer-details-form');
    expect(buyerForm).not.toBeNull();
    fireEvent.submit(buyerForm as HTMLFormElement);

    await waitFor(() => {
      expect(screen.getByText(/fill in all required fields/i)).toBeInTheDocument();
    });
  });

  it('applies promo code discount', async () => {
    const mockPromoCode = {
      promoCodeId: 'promo-1',
      promoCodeCode: 'SAVE20',
      promoCodeDiscountType: 'percentage',
      promoCodeDiscountValue: SAVE_TWENTY_PERCENT_DISCOUNT_BASIS_POINTS,
      promoCodeCurrency: 'USD',
      promoCodeValidFrom: null,
      promoCodeValidUntil: null,
      promoCodeMaxRedemptions: null,
      promoCodeCurrentRedemptions: NO_PROMO_REDEMPTIONS_USED,
      promoCodeIsActive: true,
    } satisfies PromoCodeDTO;

    validatePromoCode.mockResolvedValue(mockPromoCode);

    renderModal();

    // Fill buyer details
    fireEvent.change(screen.getByLabelText(/Your Name/i), {
      target: { value: 'John Doe' },
    });
    fireEvent.change(screen.getByLabelText(/Email/i), {
      target: { value: 'john@example.com' },
    });

    // Apply promo code
    const promoInput = screen.getByPlaceholderText(/ENTER-CODE-HERE/i);
    fireEvent.change(promoInput, { target: { value: 'SAVE20' } });

    await waitFor(() => {
      expect(screen.getByText(SAVE_TWENTY_PERCENT_OFF_COPY)).toBeInTheDocument();
    });

    // The modal defers the discount, surfacing that it applies at checkout.
    expect(screen.getByText(/applied at checkout/i)).toBeInTheDocument();
  });

  it('advances to the payment step after creating a payment intent', async () => {
    const mockPaymentIntent = {
      spiClientSecret: 'pi_mock_secret',
      spiPaymentIntentId: 'pi_mock',
      spiOrderId: MOCK_ORDER_ID,
      spiAmountCents: MOCK_PAYMENT_INTENT_AMOUNT_CENTS,
      spiCurrency: 'USD',
    } satisfies StripePaymentIntentDTO;

    createPaymentIntent.mockResolvedValue(mockPaymentIntent);

    renderModal();

    // Fill buyer details
    fireEvent.change(screen.getByLabelText(/Your Name/i), {
      target: { value: 'John Doe' },
    });
    fireEvent.change(screen.getByLabelText(/Email/i), {
      target: { value: 'john@example.com' },
    });

    // Proceed to payment
    const paymentStepContinueButton = screen.getByRole('button', { name: /Continue to Payment/i });
    fireEvent.click(paymentStepContinueButton);

    await waitFor(() => {
      expect(createPaymentIntent).toHaveBeenCalledWith(
        expect.objectContaining({
          ticketPurchaseTierId: 'tier-1',
          ticketPurchaseQuantity: 1,
          ticketPurchaseBuyerName: 'John Doe',
          ticketPurchaseBuyerEmail: 'john@example.com',
        })
      );
    });

    // The payment step shows the buyer summary.
    expect(await screen.findByText(/john@example.com/i)).toBeInTheDocument();
  });

  it('handles payment errors', async () => {
    createPaymentIntent.mockRejectedValue(new Error('Payment failed'));

    renderModal();

    // Fill and submit
    fireEvent.change(screen.getByLabelText(/Your Name/i), {
      target: { value: 'John Doe' },
    });
    fireEvent.change(screen.getByLabelText(/Email/i), {
      target: { value: 'john@example.com' },
    });

    const failingPaymentContinueButton = screen.getByRole('button', { name: /Continue to Payment/i });
    fireEvent.click(failingPaymentContinueButton);

    await waitFor(() => {
      expect(screen.getByText(/Payment failed/i)).toBeInTheDocument();
    });
  });

  it.each([
    new Error('Stripe error: Stripe API error: Object (fromList [("request_log_url", "https://dashboard.stripe.com/acct_private/workbench/logs?object=req_private")])'),
    Object.assign(new Error('Stripe API error: No valid payment method types; req_private'), { status: 500 }),
    Object.assign(new Error('Ticket card payments are temporarily unavailable. Please try again later.'), { status: 503 }),
    Object.assign(new Error('Internal provider diagnostic req_private'), { status: 502 }),
  ])('hides provider diagnostics and preserves buyer details after checkout failure: %s', async (error) => {
    createPaymentIntent.mockRejectedValueOnce(error);
    renderModal();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.click(screen.getByRole('button', { name: /Continue to Payment/i }));

    const alert = await screen.findByRole('alert');
    expect(alert).toHaveTextContent('Card payments are temporarily unavailable. Please try again later.');
    expect(alert).not.toHaveTextContent(/fromList|dashboard\.stripe|req_private|Internal provider/);
    expect(screen.getByLabelText(/Your Name/i)).toHaveValue('Buyer');
    expect(screen.getByLabelText(/Email/i)).toHaveValue('buyer@example.test');
    expect(screen.getByRole('button', { name: /Continue to Payment/i })).toBeEnabled();
    expect(screen.queryByTestId('stripe-payment-element')).not.toBeInTheDocument();
    expect(mockOnSuccess).not.toHaveBeenCalled();
    expect(createPaymentIntent).toHaveBeenCalledTimes(1);
  });

  it('keeps actionable inventory refusals visible', async () => {
    createPaymentIntent.mockRejectedValueOnce(Object.assign(new Error('Tickets or promo code are no longer available'), { status: 409 }));
    renderModal();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.click(screen.getByRole('button', { name: /Continue to Payment/i }));
    expect(await screen.findByRole('alert')).toHaveTextContent('Tickets or promo code are no longer available');
  });

  it('does not reserve inventory when the payment client is unavailable and preserves input for retry', async () => {
    loadCheckoutStripe.mockResolvedValueOnce(null);
    renderModal();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.click(screen.getByRole('button', { name: /Continue to Payment/i }));
    expect(await screen.findByRole('alert')).toHaveTextContent('No tickets were reserved');
    expect(createPaymentIntent).not.toHaveBeenCalled();
    expect(screen.getByLabelText(/Your Name/i)).toHaveValue('Buyer');
    expect(screen.getByLabelText(/Email/i)).toHaveValue('buyer@example.test');
    createPaymentIntent.mockResolvedValueOnce({ spiClientSecret: 'secret', spiOrderId: 'order-retry', spiPaymentIntentId: 'intent-retry', spiAmountCents: 5000, spiCurrency: 'USD' });
    fireEvent.click(screen.getByRole('button', { name: /Continue to Payment/i }));
    await waitFor(() => expect(createPaymentIntent).toHaveBeenCalledTimes(1));
  });

  it('ignores late payment-client readiness after checkout is interrupted', async () => {
    let ready!: (client: Stripe | null) => void;
    loadCheckoutStripe.mockImplementationOnce(() => new Promise(resolve => { ready = resolve; }));
    const view = renderModal();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.click(screen.getByRole('button', { name: /Continue to Payment/i }));
    view.unmount();
    ready({} as Stripe);
    await waitFor(() => expect(loadCheckoutStripe).toHaveBeenCalledTimes(1));
    await Promise.resolve();
    expect(createPaymentIntent).not.toHaveBeenCalled();
  });

  it('keeps only one readiness request while the buyer submits repeatedly', async () => {
    let ready!: (client: Stripe | null) => void;
    loadCheckoutStripe.mockImplementationOnce(() => new Promise(resolve => { ready = resolve; }));
    createPaymentIntent.mockResolvedValueOnce({ spiClientSecret: 'secret', spiOrderId: 'order-once', spiPaymentIntentId: 'intent-once', spiAmountCents: 5000, spiCurrency: 'USD' });
    renderModal();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    const form = screen.getByLabelText(/Your Name/i).closest('form')!;
    fireEvent.submit(form);
    fireEvent.submit(form);
    expect(loadCheckoutStripe).toHaveBeenCalledTimes(1);
    ready({} as Stripe);
    await waitFor(() => expect(createPaymentIntent).toHaveBeenCalledTimes(1));
  });

  it('lets the buyer cancel a pending readiness check without reserving tickets', async () => {
    let ready!: (client: Stripe | null) => void;
    loadCheckoutStripe.mockImplementationOnce(() => new Promise(resolve => { ready = resolve; }));
    renderModal();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.click(screen.getByRole('button', { name: /Continue to Payment/i }));
    fireEvent.click(screen.getByRole('button', { name: /Cancel/i }));
    expect(mockOnClose).toHaveBeenCalledTimes(1);
    ready({} as Stripe);
    await Promise.resolve();
    expect(createPaymentIntent).not.toHaveBeenCalled();
  });

  it('keeps a slow reservation attached to the dialog until the payment form is ready', async () => {
    let finish!: (response: StripePaymentIntentDTO) => void;
    createPaymentIntent.mockImplementationOnce(() => new Promise(resolve => { finish = resolve; }));
    renderModal();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.click(screen.getByRole('button', { name: /Continue to Payment/i }));
    await waitFor(() => expect(createPaymentIntent).toHaveBeenCalledTimes(1));
    const cancel = screen.getByRole('button', { name: /Cancel/i });
    expect(cancel).toBeDisabled();
    fireEvent.click(cancel);
    fireEvent.keyDown(screen.getByRole('dialog'), { key: 'Escape' });
    const backdrop = document.querySelector('.MuiBackdrop-root')!;
    fireEvent.mouseDown(backdrop);
    fireEvent.click(backdrop);
    fireEvent.submit(screen.getByLabelText(/Your Name/i).closest('form')!);
    expect(mockOnClose).not.toHaveBeenCalled();
    expect(createPaymentIntent).toHaveBeenCalledTimes(1);
    finish({ spiClientSecret: 'secret', spiOrderId: 'order-slow', spiPaymentIntentId: 'intent-slow', spiAmountCents: 5000, spiCurrency: 'USD' });
    expect(await screen.findByText(/buyer@example.test/i)).toBeInTheDocument();
    expect(mockOnClose).not.toHaveBeenCalled();
  });

  it('restores cancellation and buyer input after the reservation request fails', async () => {
    let fail!: (error: Error) => void;
    createPaymentIntent.mockImplementationOnce(() => new Promise((_resolve, reject) => { fail = reject; }));
    renderModal();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.click(screen.getByRole('button', { name: /Continue to Payment/i }));
    await waitFor(() => expect(createPaymentIntent).toHaveBeenCalledTimes(1));
    fail(new Error('Reservation unavailable'));
    expect(await screen.findByRole('alert')).toHaveTextContent('Reservation unavailable');
    expect(screen.getByLabelText(/Your Name/i)).toHaveValue('Buyer');
    expect(screen.getByRole('button', { name: /Cancel/i })).toBeEnabled();
    fireEvent.click(screen.getByRole('button', { name: /Cancel/i }));
    expect(mockOnClose).toHaveBeenCalledTimes(1);
  });

  it('retains a pending payment confirmation and delivers successful completion once', async () => {
    paymentSdkAvailable = true;
    let finish!: (result: PaymentIntentResult) => void;
    confirmPayment.mockImplementationOnce(() => new Promise(resolve => { finish = resolve; }));
    createPaymentIntent.mockResolvedValueOnce({ spiClientSecret: 'secret', spiOrderId: 'order-paid', spiPaymentIntentId: 'intent-paid', spiAmountCents: 5000, spiCurrency: 'USD' });
    renderModal();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.click(screen.getByRole('button', { name: /Continue to Payment/i }));
    const pay = await screen.findByRole('button', { name: /^Pay /i });
    const form = pay.closest('form')!;
    fireEvent.submit(form);
    fireEvent.submit(form);
    await waitFor(() => expect(confirmPayment).toHaveBeenCalledTimes(1));
    fireEvent.keyDown(screen.getByRole('dialog'), { key: 'Escape' });
    const backdrop = document.querySelector('.MuiBackdrop-root')!;
    fireEvent.mouseDown(backdrop);
    fireEvent.click(backdrop);
    expect(mockOnClose).not.toHaveBeenCalled();
    finish({ paymentIntent: { id: 'intent-paid', status: 'succeeded' } } as PaymentIntentResult);
    fireEvent.click(await screen.findByRole('button', { name: /Close/i }));
    expect(mockOnSuccess).toHaveBeenCalledTimes(1);
    expect(mockOnSuccess).toHaveBeenCalledWith('order-paid');
    expect(mockOnClose).toHaveBeenCalledTimes(1);
  });

  it('restores dismissal after a provider rejects payment without reporting success', async () => {
    paymentSdkAvailable = true;
    confirmPayment.mockResolvedValueOnce({ error: { type: 'card_error', message: 'Card declined' } });
    createPaymentIntent.mockResolvedValueOnce({ spiClientSecret: 'secret', spiOrderId: 'order-rejected', spiPaymentIntentId: 'intent-rejected', spiAmountCents: 5000, spiCurrency: 'USD' });
    renderModal();
    fireEvent.change(screen.getByLabelText(/Your Name/i), { target: { value: 'Buyer' } });
    fireEvent.change(screen.getByLabelText(/Email/i), { target: { value: 'buyer@example.test' } });
    fireEvent.click(screen.getByRole('button', { name: /Continue to Payment/i }));
    fireEvent.click(await screen.findByRole('button', { name: /^Pay /i }));
    expect(await screen.findByRole('alert')).toHaveTextContent('Card declined');
    fireEvent.keyDown(screen.getByRole('dialog'), { key: 'Escape' });
    expect(mockOnClose).toHaveBeenCalledTimes(1);
    expect(mockOnSuccess).not.toHaveBeenCalled();
  });

  it('closes modal on cancel', () => {
    renderModal();

    const cancelButton = screen.getByRole('button', { name: /Cancel/i });
    fireEvent.click(cancelButton);

    expect(mockOnClose).toHaveBeenCalledTimes(1);
  });
});
