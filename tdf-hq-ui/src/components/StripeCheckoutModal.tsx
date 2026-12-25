import PaymentAlternativesNotice from './payments/PaymentAlternativesNotice';
import StripePaymentAlternativesNotice from './payments/StripePaymentAlternativesNotice';
import MarkdownText from './MarkdownText';
import { useEffect, useLayoutEffect, useReducer, useRef, useState } from 'react';
import { useTranslation } from 'react-i18next';
import { useQuery } from '@tanstack/react-query';
import {
  Dialog,
  DialogTitle,
  DialogContent,
  DialogActions,
  Button,
  TextField,
  Typography,
  Box,
  CircularProgress,
  Alert,
  Stepper,
  Step,
  StepLabel,
  Divider,
  Checkbox,
  FormControlLabel,
  Stack,
} from '@mui/material';
import { Elements, PaymentElement, useStripe, useElements } from '@stripe/react-stripe-js';
import type { Stripe, StripeElementsOptions } from '@stripe/stripe-js';
import { useSession } from '../session/SessionContext';
import { loadCheckoutStripe } from '../utils/checkoutStripe';
import { SocialEventsAPI, type TicketPurchaseWithPromoDTO, type SocialTicketTierDTO } from '../api/socialEvents';
import { PromoCodeField } from './PromoCodeField';
import { LegalDisclosure } from './legal/LegalDisclosure';
import { EventTickets } from '../api/eventTickets';
import {
  type BuyerDetailsState,
  CHECKOUT_MAX_QUANTITY,
  CHECKOUT_MIN_QUANTITY,
  CHECKOUT_STEP_BUYER_DETAILS,
  CHECKOUT_STEP_CONFIRMATION,
  CHECKOUT_STEP_PAYMENT,
  checkoutFormReducer,
  checkoutModalReducer,
  formatTicketTierPrice,
  initialCheckoutFormState,
  initialCheckoutModalState,
  normalizeCheckoutQuantity,
} from './StripeCheckoutModal.logic';


interface StripeCheckoutModalProps {
  open: boolean;
  onClose: () => void;
  eventId: string;
  eventTitle: string;
  tier: SocialTicketTierDTO;
  onSuccess: (orderId: string) => void;
}

interface CheckoutFormProps {
  clientSecret: string;
  tier: SocialTicketTierDTO;
  buyerDetails: BuyerDetailsState;
  promoCode: string | null;
  orderId: string | null;
  onSuccess: (orderId: string) => void;
  onBack: () => void;
  onProcessingChange: (processing: boolean) => void;
}

interface DivRef {
  current: HTMLDivElement | null;
}

interface InputRef {
  current: HTMLInputElement | null;
}

interface HTMLElementRef {
  current: HTMLElement | null;
}

interface TimerRef {
  current: number | null;
}

interface StringRef {
  current: string | null;
}

const BUYER_FORM_ID = 'stripe-checkout-buyer-details-form';
const CHECKOUT_ACTION_SPINNER_SIZE_PX = 2 * 10 + 4;
const CHECKOUT_SUCCESS_AUTO_CLOSE_DELAY_MS = 2 * 1000;


function CheckoutForm({ clientSecret, tier, buyerDetails, promoCode, orderId, onSuccess, onBack, onProcessingChange }: CheckoutFormProps) {
  const { t, i18n } = useTranslation();
  const stripe = useStripe();
  const elements = useElements();
  const paymentInFlight = useRef(false);
  const [selectedMethod, setSelectedMethod] = useState<string | null>(null);
  const [state, dispatch] = useReducer(checkoutFormReducer, initialCheckoutFormState);
  const paymentSummaryRef = useRef(null) as DivRef;
  const paymentErrorRef = useRef(null) as DivRef;

  useEffect(() => {
    paymentSummaryRef.current?.focus();
  }, []);

  useEffect(() => {
    if (state.error) {
      paymentErrorRef.current?.focus();
    }
  }, [state.error]);

  const submitPayment = async () => {
    if (paymentInFlight.current) return;
    if (!stripe || !elements) {
      dispatch({ type: 'submitFailed', error: t('checkout.errors.stripeMissing') });
      window.requestAnimationFrame(() => paymentErrorRef.current?.focus());
      return;
    }

    paymentInFlight.current = true;
    onProcessingChange(true);
    dispatch({ type: 'submitStarted' });

    try {
      const { error: submitError } = await elements.submit();
      if (submitError) {
        dispatch({ type: 'submitFailed', error: submitError.message ?? t('checkout.errors.paymentSubmit') });
        return;
      }

      const { error: confirmError, paymentIntent } = await stripe.confirmPayment({
        elements,
        redirect: 'if_required',
      });

      if (confirmError) {
        dispatch({ type: 'submitFailed', error: confirmError.message ?? t('checkout.errors.paymentFailed') });
        return;
      }

      if (paymentIntent?.status === 'succeeded') {
        const trimmedOrderId = orderId?.trim();
        let completedOrderId = paymentIntent.id;
        if (trimmedOrderId) {
          completedOrderId = trimmedOrderId;
        }
        onSuccess(completedOrderId);
        return;
      }

      dispatch({ type: 'submitFailed', error: t('checkout.errors.paymentUnclear') });
    } catch (err) {
      dispatch({ type: 'submitFailed', error: err instanceof Error ? err.message : t('checkout.errors.unexpected') });
    } finally {
      paymentInFlight.current = false;
      onProcessingChange(false);
    }
  };

  const handlePaymentFormSubmit = (e: React.FormEvent) => {
    e.preventDefault();
    void submitPayment();
  };

  const formContent = (
    <form onSubmit={handlePaymentFormSubmit} data-focus-management="payment-errors">
      <Box ref={paymentSummaryRef} tabIndex={-1} sx={{ mb: 3, outline: 'none' }}>
        <Typography variant="body2" color="text.secondary" gutterBottom>
          {t('checkout.status.buyer')}: {buyerDetails.name} ({buyerDetails.email})
        </Typography>
        <Typography variant="body2" color="text.secondary" gutterBottom>
          {t('checkout.status.quantity')}: {buyerDetails.quantity} x {tier.ticketTierName}
        </Typography>
        {promoCode && (
          <Typography variant="body2" color="success.main" gutterBottom>
            {t('checkout.status.promoApplied')}: {promoCode}
          </Typography>
        )}
      </Box>

      <PaymentElement onChange={(event) => setSelectedMethod(event.value.type)} />

      {state.error && (
        <Stack spacing={1.5} sx={{ mt: 2 }}>
          <Alert ref={paymentErrorRef} tabIndex={-1} severity="error">{state.error}</Alert>
          <StripePaymentAlternativesNotice clientSecret={clientSecret} failedMethod={selectedMethod} english={i18n.language.startsWith('en')} />
        </Stack>
      )}

      <Box sx={{ display: 'flex', gap: 2, mt: 3 }}>
        <Button
          disabled={state.processing}
          onClick={onBack}
          onKeyDown={(event) => {
            if (event.key === 'ArrowLeft') {
              event.preventDefault();
              onBack();
            }
          }}
          data-focus-management="buyer-details"
          fullWidth
        >
          {t('checkout.actions.back')}
        </Button>
        <Button
          type="submit"
          variant="contained"
          disabled={!stripe || state.processing}
          fullWidth
        >
          {state.processing ? (
            <CircularProgress size={CHECKOUT_ACTION_SPINNER_SIZE_PX} />
          ) : (
            t('checkout.actions.pay', { amount: formatTicketTierPrice(tier, buyerDetails.quantity) })
          )}
        </Button>
      </Box>
    </form>
  );

  return formContent;
}

/**
 * Contract:
 * @precondition eventId identifies the event being purchased and tier describes the selected ticket tier.
 * @precondition onSuccess accepts the completed order id exactly once per successful payment.
 * @invariant activeStep stays within buyer, payment, and confirmation states; quantity is normalized before submit.
 * @postcondition closing the dialog clears transient checkout state and restores focus to the opener when possible.
 */
export function StripeCheckoutModal({ open, onClose, eventId, eventTitle, tier, onSuccess }: StripeCheckoutModalProps) {
  /*
   * precondition: eventId and tier identify one checkout target.
   * invariant: activeStep follows the checkout step constants.
   * postcondition: close resets state.
   */
  const { t, i18n } = useTranslation();
  const { session } = useSession();
  const [state, dispatch] = useReducer(checkoutModalReducer, initialCheckoutModalState);
  const [termsAccepted, setTermsAccepted] = useState(false);
  const [recordingConsentAccepted, setRecordingConsentAccepted] = useState(false);
  const isFreeTier = tier.ticketTierPriceCents === 0;
  const numericEventId = /^[1-9]\d*$/.test(eventId) ? Number(eventId) : null;
  // Events with an approved ticket policy require accepting its terms; the server enforces the same rule.
  const policyQuery = useQuery({
    queryKey: ['public-event-ticket-storefront', numericEventId],
    queryFn: () => EventTickets.getStorefront(numericEventId!),
    enabled: open && numericEventId !== null,
    retry: false,
  });
  const ticketPolicy = policyQuery.data?.policy ?? null;
  // Tiers such as a jam's musician ticket also need an explicit, unticked recording consent.
  const recordingConsentRequired = tier.ticketTierRequiresRecordingConsent === true
    || (policyQuery.data?.tiers ?? []).some((publicTier) =>
      String(publicTier.tierId) === tier.ticketTierId && publicTier.recordingConsentRequired === true);
  const recordingConsent = recordingConsentRequired ? (policyQuery.data?.recordingConsent ?? null) : null;
  const recordingConsentMissing = recordingConsentRequired && !recordingConsent;
  // A refetch keeps the previous policy on screen, so it counts as loading too.
  const policyLoading = numericEventId !== null && policyQuery.isFetching;
  // An unknown policy is not "no policy": the server may still require acceptance.
  const policyUnavailable = numericEventId !== null && policyQuery.isError && !policyQuery.isFetching;
  // Acceptance belongs to the version that was on screen: a different version starts unaccepted.
  const ticketPolicyVersion = ticketPolicy?.termsVersion ?? null;
  useEffect(() => {
    setTermsAccepted(false);
  }, [ticketPolicyVersion]);
  const recordingConsentVersion = recordingConsent?.consentVersion ?? null;
  useEffect(() => {
    setRecordingConsentAccepted(false);
  }, [recordingConsentVersion]);
  const [stripeClient, setStripeClient] = useState<Stripe | null>(null);
  const buyerAttempt = useRef(0);
  const buyerPending = useRef(false);
  const reservationPending = useRef(false);
  const paymentPending = useRef(false);
  const [reserving, setReserving] = useState(false);
  const returnFocusRef = useRef(null) as HTMLElementRef;
  const nameInputRef = useRef(null) as InputRef;
  const emailInputRef = useRef(null) as InputRef;
  const quantityInputRef = useRef(null) as InputRef;
  const buyerErrorRef = useRef(null) as DivRef;
  const successSummaryRef = useRef(null) as DivRef;
  const successTimerRef = useRef(null) as TimerRef;
  const pendingSuccessOrderIdRef = useRef(null) as StringRef;

  useLayoutEffect(() => {
    buyerAttempt.current += 1;
    dispatch({ type: 'reset' });
    setStripeClient(null);
    buyerPending.current = false;
    reservationPending.current = false;
    paymentPending.current = false;
    setReserving(false);
    setTermsAccepted(false);
    setRecordingConsentAccepted(false);
    if (successTimerRef.current !== null) window.clearTimeout(successTimerRef.current);
    successTimerRef.current = null;
    pendingSuccessOrderIdRef.current = null;
    return () => { buyerAttempt.current += 1; buyerPending.current = false; };
  }, [open, eventId, tier.ticketTierId, session]);

  useEffect(() => {
    if (open) {
      returnFocusRef.current = document.activeElement instanceof HTMLElement ? document.activeElement : null;
    }
  }, [open]);

  useEffect(() => {
    if (state.error) {
      buyerErrorRef.current?.focus();
    }
  }, [state.error]);

  useEffect(() => {
    if (state.activeStep === CHECKOUT_STEP_CONFIRMATION) {
      successSummaryRef.current?.focus();
    }
  }, [state.activeStep]);

  useEffect(
    () => {
      const clearSuccessTimerOnUnmount = () => {
        if (successTimerRef.current !== null) {
          window.clearTimeout(successTimerRef.current);
        }
      };

      return clearSuccessTimerOnUnmount;
    },
    [],
  );

  const submitBuyerDetails = async () => {
    if (buyerPending.current) return;
    const name = state.buyerDetails.name.trim();
    const email = state.buyerDetails.email.trim();
    const quantity = state.buyerDetails.quantity;
    const invalidField = !name
      ? nameInputRef
      : !email
        ? emailInputRef
        : quantity < 1
          ? quantityInputRef
          : null;

    if (invalidField) {
      dispatch({ type: 'buyerSubmitFailed', error: t('checkout.errors.requiredFields') });
      window.requestAnimationFrame(() => invalidField.current?.focus());
      return;
    }
    if (policyLoading || policyUnavailable) return;
    if (ticketPolicy && !termsAccepted) {
      dispatch({ type: 'buyerSubmitFailed', error: t('checkout.errors.termsRequired') });
      return;
    }
    if (recordingConsentRequired && (!recordingConsent || !recordingConsentAccepted)) {
      dispatch({
        type: 'buyerSubmitFailed',
        error: t(recordingConsent ? 'checkout.errors.recordingConsentRequired' : 'checkout.errors.recordingConsentUnavailable'),
      });
      return;
    }

    buyerPending.current = true;
    const attempt = buyerAttempt.current;
    dispatch({ type: 'buyerSubmitStarted' });

    try {
      // A free tier issues its tickets without a payment, so it must not depend on the card provider.
      const client = isFreeTier ? null : await loadCheckoutStripe();
      if (attempt !== buyerAttempt.current) return;
      if (!client && !isFreeTier) throw new Error(t('checkout.errors.unavailable'));
      setStripeClient(client);
      const payload: TicketPurchaseWithPromoDTO = {
        ticketPurchaseTierId: tier.ticketTierId ?? '',
        ticketPurchaseQuantity: quantity,
        ticketPurchaseBuyerName: name,
        ticketPurchaseBuyerEmail: email,
        ticketPurchasePromoCode: state.promoCode ?? undefined,
        ...(ticketPolicy ? { ticketPurchaseAcceptedTermsVersion: ticketPolicy.termsVersion } : {}),
        ...(recordingConsent ? { ticketPurchaseRecordingConsentVersion: recordingConsent.consentVersion } : {}),
      };

      // Once sent, this request may reserve inventory even if the dialog closes.
      reservationPending.current = true;
      setReserving(true);
      const response = await SocialEventsAPI.createPaymentIntent(payload);
      if (attempt !== buyerAttempt.current) return;
      if (response.spiAmountCents === 0 && !response.spiClientSecret) {
        // Nothing to pay: the server has already issued the tickets.
        handlePaymentSuccess(response.spiOrderId);
        return;
      }
      dispatch({
        type: 'paymentIntentReady',
        clientSecret: response.spiClientSecret,
        orderId: response.spiOrderId,
      });
    } catch (err) {
      if (attempt !== buyerAttempt.current) return;
      if (err instanceof Error && /terms changed|terms must be accepted/i.test(err.message)) {
        // The approved policy changed, or became required, while the dialog was open:
        // show the current terms and ask again.
        setTermsAccepted(false);
        void policyQuery.refetch();
        dispatch({ type: 'buyerSubmitFailed', error: t('checkout.errors.termsChanged') });
        return;
      }
      if (err instanceof Error && /recording consent/i.test(err.message)) {
        // The tier started requiring consent, or its wording changed: show it again unticked.
        setRecordingConsentAccepted(false);
        void policyQuery.refetch();
        dispatch({ type: 'buyerSubmitFailed', error: t('checkout.errors.recordingConsentRequired') });
        return;
      }
      dispatch({
        type: 'buyerSubmitFailed',
        error: (err instanceof Error && 'status' in err && typeof err.status === 'number' && err.status >= 500)
          || (err instanceof Error && /stripe (?:api )?error:/i.test(err.message))
          ? t('checkout.errors.cardUnavailable')
          : err instanceof Error ? err.message : t('checkout.errors.paymentIntent'),
      });
    } finally {
      if (attempt === buyerAttempt.current) {
        buyerPending.current = false;
        reservationPending.current = false;
        setReserving(false);
      }
    }
  };

  const handleBuyerDetailsSubmit = (e?: React.FormEvent) => {
    e?.preventDefault();
    void submitBuyerDetails();
  };

  const restoreFocusAfterClose = () => {
    window.requestAnimationFrame(() => returnFocusRef.current?.focus());
  };

  const completePendingSuccess = () => {
    const pendingOrderId = pendingSuccessOrderIdRef.current;
    pendingSuccessOrderIdRef.current = null;
    if (pendingOrderId) {
      onSuccess(pendingOrderId);
    }
  };

  const handleClose = () => {
    if (reservationPending.current || paymentPending.current) return;
    buyerAttempt.current += 1;
    buyerPending.current = false;
    if (successTimerRef.current !== null) {
      window.clearTimeout(successTimerRef.current);
      successTimerRef.current = null;
    }
    completePendingSuccess();
    dispatch({ type: 'reset' });
    onClose();
    restoreFocusAfterClose();
  };

  const renderAttempt = buyerAttempt.current;
  const handlePaymentSuccess = (orderId: string) => {
    if (renderAttempt !== buyerAttempt.current) return;
    pendingSuccessOrderIdRef.current = orderId;
    dispatch({ type: 'paymentSucceeded' });
    successTimerRef.current = window.setTimeout(() => {
      successTimerRef.current = null;
      handleClose();
    }, CHECKOUT_SUCCESS_AUTO_CLOSE_DELAY_MS);
  };

  const handleBackToBuyerDetails = () => {
    dispatch({ type: 'backToBuyerDetails' });
    window.requestAnimationFrame(() => nameInputRef.current?.focus());
  };

  const stripeOptions: StripeElementsOptions = state.clientSecret
    ? {
        clientSecret: state.clientSecret,
        appearance: {
          theme: 'stripe',
        },
      }
    : {};

  const modalContent = (
    <Dialog open={open} onClose={handleClose} maxWidth="sm" fullWidth aria-labelledby="stripe-checkout-title">
      <DialogTitle id="stripe-checkout-title">
        {t('checkout.title')} - {eventTitle}
        <Typography variant="body2" color="text.secondary">
          {tier.ticketTierName}
        </Typography>
      </DialogTitle>

      <DialogContent>
        <Stepper activeStep={state.activeStep} sx={{ mb: 3 }}>
          <Step>
            <StepLabel>{t('checkout.steps.buyer')}</StepLabel>
          </Step>
          <Step>
            <StepLabel>{t('checkout.steps.payment')}</StepLabel>
          </Step>
          <Step>
            <StepLabel>{t('checkout.steps.confirmation')}</StepLabel>
          </Step>
        </Stepper>

        {state.activeStep === CHECKOUT_STEP_BUYER_DETAILS && (
          <Box
            id={BUYER_FORM_ID}
            component="form"
            onSubmit={handleBuyerDetailsSubmit}
            data-focus-management="buyer-details-errors"
          >
            <TextField
              label={t('checkout.labels.name')}
              fullWidth
              required
              inputRef={nameInputRef}
              value={state.buyerDetails.name}
              onChange={(e) => dispatch({ type: 'buyerFieldChanged', field: 'name', value: e.target.value })}
              margin="normal"
            />
            <TextField
              label={t('checkout.labels.email')}
              type="email"
              fullWidth
              required
              inputRef={emailInputRef}
              value={state.buyerDetails.email}
              onChange={(e) => dispatch({ type: 'buyerFieldChanged', field: 'email', value: e.target.value })}
              margin="normal"
              helperText={t('checkout.helpers.email')}
            />
            <TextField
              label={t('checkout.labels.quantity')}
              type="number"
              fullWidth
              required
              inputRef={quantityInputRef}
              value={state.buyerDetails.quantity}
              onChange={(e) =>
                dispatch({ type: 'buyerFieldChanged', field: 'quantity', value: normalizeCheckoutQuantity(e.target.value) })
              }
              margin="normal"
              InputProps={{ inputProps: { min: CHECKOUT_MIN_QUANTITY, max: CHECKOUT_MAX_QUANTITY } }}
            />

            <Divider sx={{ my: 2 }} />

            <PromoCodeField
              eventId={eventId}
              tierId={tier.ticketTierId ?? ''}
              onPromoApplied={(promoCode) => dispatch({ type: 'promoChanged', promoCode })}
            />

            <Box sx={{ mt: 3 }}>
              <Typography variant="h6">
                {t('checkout.status.total')}: {formatTicketTierPrice(tier, state.buyerDetails.quantity)}
              </Typography>
              {state.promoCode && (
                <Typography variant="body2" color="success.main">
                  {t('checkout.helpers.promoPending')}
                </Typography>
              )}
            </Box>

            {ticketPolicy && (
              <Stack spacing={1} sx={{ mt: 2 }}>
                <LegalDisclosure
                  id="social-ticket-terms"
                  language={i18n.language?.startsWith('en') ? 'en' : 'es'}
                  title={t('checkout.terms.title')}
                  summary={t('checkout.terms.version', { version: ticketPolicy.termsVersion })}
                >
                  <MarkdownText variant="body2">{ticketPolicy.termsSummary}</MarkdownText>
                </LegalDisclosure>
                <LegalDisclosure
                  id="social-ticket-refund-policy"
                  language={i18n.language?.startsWith('en') ? 'en' : 'es'}
                  title={t('checkout.terms.refundTitle')}
                >
                  <MarkdownText variant="body2">{ticketPolicy.refundPolicy}</MarkdownText>
                </LegalDisclosure>
                <FormControlLabel
                  control={(
                    <Checkbox
                      checked={termsAccepted}
                      onChange={(event) => setTermsAccepted(event.target.checked)}
                      disabled={policyLoading}
                      inputProps={{ 'aria-describedby': 'social-ticket-terms-button social-ticket-refund-policy-button' }}
                    />
                  )}
                  label={t('checkout.terms.accept', { version: ticketPolicy.termsVersion })}
                  sx={{ alignItems: 'flex-start', '& .MuiFormControlLabel-label': { pt: 1 } }}
                />
              </Stack>
            )}

            {recordingConsent && (
              <FormControlLabel
                control={(
                  <Checkbox
                    required
                    checked={recordingConsentAccepted}
                    onChange={(event) => setRecordingConsentAccepted(event.target.checked)}
                    disabled={policyLoading}
                    inputProps={{ 'aria-label': t('checkout.terms.recordingConsentAria') }}
                  />
                )}
                label={recordingConsent.consentText}
                sx={{ mt: 1, alignItems: 'flex-start', '& .MuiFormControlLabel-label': { pt: 1 } }}
              />
            )}
            {recordingConsentMissing && !policyLoading && !policyUnavailable && (
              <Alert severity="warning" sx={{ mt: 2 }}>{t('checkout.errors.recordingConsentUnavailable')}</Alert>
            )}

            {policyUnavailable && (
              <Alert
                severity="warning"
                sx={{ mt: 2 }}
                action={(
                  <Button color="inherit" size="small" onClick={() => { void policyQuery.refetch(); }}>
                    {t('checkout.actions.retryTerms')}
                  </Button>
                )}
              >
                {t('checkout.errors.termsUnavailable')}
              </Alert>
            )}

            {state.error && (
              <Stack spacing={1.5} sx={{ mt: 2 }}>
                <Alert ref={buyerErrorRef} tabIndex={-1} severity="error">{state.error}</Alert>
                <PaymentAlternativesNotice methods={[]} failedMethod="stripe" blocked availabilityUnknown english={i18n.language.startsWith('en')} />
              </Stack>
            )}
          </Box>
        )}

        {state.activeStep === CHECKOUT_STEP_PAYMENT && state.clientSecret && (
          <Elements stripe={stripeClient} options={stripeOptions}>
            <CheckoutForm
              clientSecret={state.clientSecret}
              tier={tier}
              buyerDetails={state.buyerDetails}
              promoCode={state.promoCode}
              orderId={state.orderId}
              onSuccess={handlePaymentSuccess}
              onBack={handleBackToBuyerDetails}
              onProcessingChange={(processing) => {
                if (renderAttempt === buyerAttempt.current) paymentPending.current = processing;
              }}
            />
          </Elements>
        )}

        {state.activeStep === CHECKOUT_STEP_CONFIRMATION && (
          <Box ref={successSummaryRef} tabIndex={-1} sx={{ textAlign: 'center', py: 4, outline: 'none' }}>
            <Typography variant="h5" gutterBottom color="success.main">
              {t(isFreeTier ? 'checkout.status.freeSuccess' : 'checkout.status.success')}
            </Typography>
            <Typography variant="body1" color="text.secondary">
              {t('checkout.status.sent')} {state.buyerDetails.email}
            </Typography>
            <CircularProgress sx={{ mt: 2 }} />
          </Box>
        )}
      </DialogContent>

      <DialogActions>
        {state.activeStep === CHECKOUT_STEP_BUYER_DETAILS && (
          <>
            <Button
              onClick={handleClose}
              disabled={reserving}
              onKeyDown={(event) => {
                if (event.key === 'Escape') {
                  event.preventDefault();
                  event.stopPropagation();
                  handleClose();
                }
              }}
              data-focus-management="dialog-restore"
            >
              {t('checkout.actions.cancel')}
            </Button>
            <Button
              type="submit"
              form={BUYER_FORM_ID}
              variant="contained"
              disabled={state.loading || policyLoading || policyUnavailable || (Boolean(ticketPolicy) && !termsAccepted)
                || (recordingConsentRequired && (!recordingConsent || !recordingConsentAccepted))}
            >
              {state.loading ? <CircularProgress size={CHECKOUT_ACTION_SPINNER_SIZE_PX} /> : t(isFreeTier ? 'checkout.actions.confirmFree' : 'checkout.actions.continue')}
            </Button>
          </>
        )}
        {state.activeStep === CHECKOUT_STEP_CONFIRMATION && (
          <Button
            disabled={state.loading}
            onClick={handleClose}
            onKeyDown={(event) => {
              if (event.key === 'Escape') {
                event.preventDefault();
                event.stopPropagation();
                handleClose();
              }
            }}
            data-focus-management="dialog-restore"
            variant="contained"
          >
            {t('checkout.actions.close')}
          </Button>
        )}
      </DialogActions>
    </Dialog>
  );

  return modalContent;
}
