import { formatPriceCentsInput } from '../utils/priceInput';
import { rentalPriceField } from '../utils/rentalPriceInput';
import StripePaymentAlternativesNotice from '../components/payments/StripePaymentAlternativesNotice';
import PaymentAlternativesNotice from '../components/payments/PaymentAlternativesNotice';
import MarkdownText from '../components/MarkdownText';
import { resolveApiBase } from '../config/apiBase';
import { readOptionalBrowserStorage, writeOptionalBrowserPreference, removeOptionalBrowserPreference } from '../utils/optionalBrowserStorage';
import { useTranslation } from 'react-i18next';
import { logger } from '../utils/logger';
import { useCallback, useEffect, useMemo, useRef, useState, type KeyboardEvent as ReactKeyboardEvent } from 'react';
import { useMetaTags } from '../hooks/useMetaTags';
import {
  Alert,
  Box,
  Button,
  Card,
  CardContent,
  CardHeader,
  Chip,
  CircularProgress,
  Checkbox,
  FormControl,
  FormControlLabel,
  Grid,
  IconButton,
  Dialog,
  DialogTitle,
  DialogContent,
  DialogActions,
  InputLabel,
  MenuItem,
  Paper,
  Select,
  type SelectChangeEvent,
  Tooltip,
  Snackbar,
  Stack,
  TextField,
  Typography,
  Link,
  Drawer,
  useMediaQuery,
  useTheme,
} from '@mui/material';
import ShoppingCartIcon from '@mui/icons-material/ShoppingCart';
import DeleteIcon from '@mui/icons-material/Delete';
import AddIcon from '@mui/icons-material/Add';
import RemoveIcon from '@mui/icons-material/Remove';
import CheckCircleIcon from '@mui/icons-material/CheckCircle';
import WarningAmberIcon from '@mui/icons-material/WarningAmber';
import InventoryIcon from '@mui/icons-material/Inventory';
import ContentCopyIcon from '@mui/icons-material/ContentCopy';
import ShareIcon from '@mui/icons-material/Share';
import AddPhotoAlternateIcon from '@mui/icons-material/AddPhotoAlternate';
import CloseIcon from '@mui/icons-material/Close';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Link as RouterLink, useLocation } from 'react-router-dom';
import {
  CART_HASH,
  CART_OPEN_EVENT,
  CART_META_KEY,
  CART_STORAGE_KEY,
  clearStoredCart,
  readCartMeta,
  writeCartMeta,
  type MarketplaceCartMeta,
} from '../services/cartSummary';
import { BOTTOM_DOCK_OFFSET } from '../utils/bottomDock';
import { Elements, PaymentElement, useElements, useStripe } from '@stripe/react-stripe-js';
// The pure entry defers injecting js.stripe.com until checkout actually calls loadStripe.
import { loadStripe } from '@stripe/stripe-js/pure';
import type { StripeElementsOptions } from '@stripe/stripe-js';
import LazyPaginatedList from '../components/LazyPaginatedList';
import { LegalDisclosure } from '../components/legal/LegalDisclosure';
import type {
  MarketplaceCartDTO,
  MarketplaceCartItemDTO,
  MarketplaceItemDTO,
  MarketplaceOrderDTO,
  DatafastCheckoutDTO,
  StripePaymentIntentDTO,
} from '../api/types';
import {
  Marketplace,
  getMarketplaceCheckoutIdempotencyKey,
  loadMarketplaceLookupToken,
  storeMarketplaceLookupToken,
  type CheckoutRequest,
} from '../api/marketplace';
import { formatLastSavedTimestamp, getOrderStatusMeta, isPaidOrderStatus } from '../utils/marketplace';
import { useDatafastBuyerPrompt } from '../components/payments/DatafastBuyerFields';
import type { DatafastBuyerDetails } from '../api/datafastBuyer';
import CreditCardIcon from '@mui/icons-material/CreditCard';
import { Inventory } from '../api/inventory';
import GoogleDriveUploadWidget from '../components/GoogleDriveUploadWidget';
import { useSession } from '../session/SessionContext';
import { sessionContactDefaults } from '../session/sessionContactDefaults';
import { buildPublicContentUrl, type DriveFileInfo } from '../services/googleDrive';
import { buildAccessibleModuleSet } from '../utils/accessControl';
import { assertNever } from '../utils/assertNever';
import { formatCurrencyForUser, resolveRuntimeCurrency } from '../utils/formatters';
import ExperienceReviews from '../components/reviews/ExperienceReviews';
import { loadAvailableCheckoutMethods } from '../api/paymentCapabilities';
import {
  clearSessionPersonalData,
  readSessionPersonalData,
  writeSessionPersonalData,
} from '../utils/sessionPersonalData';
import { friendlyErrorMessage } from '../api/errorMessage';
import { datafastWidgetOptions } from '../components/payments/datafastWidgetOptions';

const API_BASE = resolveApiBase();
const normalizeGoogleDriveUrl = (url: string): string | null => {
  const trimmed = url.trim();
  if (trimmed === '') return null;
  try {
    const parsed = new URL(trimmed);
    const host = parsed.hostname.toLowerCase();
    const isDriveHost = host === 'drive.google.com' || host === 'www.drive.google.com';
    if (!isDriveHost) return null;
    const fileMatch = /^\/file\/d\/([^/]+)/.exec(parsed.pathname);
    const fileId =
      fileMatch?.[1] ??
      (parsed.pathname === '/open' || parsed.pathname === '/uc' || parsed.pathname === '/thumbnail'
        ? parsed.searchParams.get('id')
        : null);
    if (!fileId) return null;
    const resourceKey = parsed.searchParams.get('resourcekey');
    const exportMode = parsed.searchParams.get('export');
    const mode = exportMode === 'view' ? 'view' : 'download';
    return buildPublicContentUrl(fileId, resourceKey, mode);
  } catch {
    return null;
  }
};
const normalizePhotoUrl = (url?: string | null) => {
  if (!url) return undefined;
  const trimmed = url.trim();
  if (!trimmed) return undefined;
  const driveUrl = normalizeGoogleDriveUrl(trimmed);
  if (driveUrl) return driveUrl;
  if (/^https?:\/\//i.test(trimmed)) return trimmed;
  const base = API_BASE.replace(/\/$/, '');
  const path = trimmed.replace(/^\/+/, '');
  if (!base) return `/${path}`;
  return `${base}/${path}`;
};

interface PaypalButtonOptions {
  createOrder?: () => string;
  onApprove?: (data: PaypalApproveData) => void | Promise<void>;
  onCancel?: () => void;
  onError?: () => void;
  [key: string]: unknown;
}
// eslint-disable-next-line @typescript-eslint/consistent-type-definitions
type PaypalButtons = (options: PaypalButtonOptions) => {
  render: (selector: string | HTMLElement) => Promise<void>;
  close?: () => void;
};
interface PaypalApproveData {
  orderID?: string;
}

declare global {
interface Window {
  paypal?: {
    Buttons: PaypalButtons;
  };
  wpwlOptions?: Record<string, unknown>;
  __ENV__?: Record<string, string | undefined>;
  VITE_PAYPAL_CLIENT_ID?: string;
}
}
const BUYER_INFO_KEY = 'tdf-marketplace-buyer';
const PAYMENT_PREF_KEY = 'tdf-marketplace-payment-pref';
const FILTERS_KEY = 'tdf-marketplace-filters';

const buildMarketplaceCheckoutRequest = (
  buyerName: string,
  buyerEmail: string,
  buyerPhone: string,
  rental?: {
    termsAccepted: boolean;
    identityType: 'cedula' | 'passport' | 'ruc';
    identityNumber: string;
  },
): CheckoutRequest => {
  const normalizedPhone = normalizePhone(buyerPhone);
  return {
    mcrBuyerName: buyerName,
    mcrBuyerEmail: buyerEmail,
    mcrFulfillmentMethod: 'pickup',
    ...(normalizedPhone ? { mcrBuyerPhone: normalizedPhone } : {}),
    ...(rental
      ? {
          mcrRentalTermsAccepted: rental.termsAccepted,
          mcrIdentityDocumentType: rental.identityType,
          mcrIdentityDocumentNumber: rental.identityNumber.trim(),
        }
      : {}),
  };
};

type MarketplacePaymentMethod = 'stripe' | 'contact' | 'card' | 'paypal';

const paymentMethodLabel = (method: MarketplacePaymentMethod) => {
  switch (method) {
    case 'stripe':
      return 'Tarjeta (Stripe)';
    case 'card':
      return 'Tarjeta local (Datafast)';
    case 'paypal':
      return 'PayPal';
    case 'contact':
      return 'Coordinar por correo/WhatsApp';
    default:
      return assertNever(method, 'marketplace payment method');
  }
};

const continuePaymentLabel = (method: MarketplacePaymentMethod) => {
  switch (method) {
    case 'stripe':
      return 'Continuar con Stripe';
    case 'card':
      return 'Continuar con tarjeta local';
    case 'paypal':
      return 'Continuar con PayPal';
    case 'contact':
      return 'Confirmar pedido';
    default:
      return assertNever(method, 'marketplace payment method');
  }
};

const parseCartQuantity = (value: string, fallback = 0): number => {
  const parsed = Number(value);
  if (!Number.isSafeInteger(parsed)) return fallback;
  return Math.min(1, Math.max(0, parsed));
};

interface SavedFilters {
  search?: string;
  category?: string;
  sort?: 'relevance' | 'price-asc' | 'price-desc' | 'title-asc';
  purpose?: 'all' | 'rent' | 'sale';
  condition?: string;
}

interface SavedBuyer {
  name?: string;
  email?: string;
  phone?: string;
  pref?: 'email' | 'phone';
}

interface MarketplaceInitialViewState {
  search: string;
  category: string;
  sort: 'relevance' | 'price-asc' | 'price-desc' | 'title-asc';
  purpose: 'all' | 'rent' | 'sale';
  condition: string;
  listingId: string | null;
}

const DEFAULT_MARKETPLACE_VIEW_STATE: MarketplaceInitialViewState = {
  search: '',
  category: 'all',
  sort: 'relevance',
  purpose: 'all',
  condition: 'all',
  listingId: null,
};

const parseSavedFilters = (raw: string | null): SavedFilters | null => {
  if (!raw) return null;
  try {
    return JSON.parse(raw) as SavedFilters;
  } catch {
    return null;
  }
};

const parseSavedBuyer = (raw: string | null): SavedBuyer | null => {
  if (!raw) return null;
  try {
    return JSON.parse(raw) as SavedBuyer;
  } catch {
    return null;
  }
};

const resolveMarketplaceInitialViewState = (
  searchString: string,
  savedFilters: SavedFilters | null,
): MarketplaceInitialViewState => {
  const params = new URLSearchParams(searchString);
  const next: MarketplaceInitialViewState = {
    ...DEFAULT_MARKETPLACE_VIEW_STATE,
    search: savedFilters?.search ? String(savedFilters.search) : '',
    category: savedFilters?.category ? String(savedFilters.category) : 'all',
    sort:
      savedFilters?.sort === 'relevance' ||
      savedFilters?.sort === 'price-asc' ||
      savedFilters?.sort === 'price-desc' ||
      savedFilters?.sort === 'title-asc'
        ? savedFilters.sort
        : 'relevance',
    purpose:
      savedFilters?.purpose === 'all' || savedFilters?.purpose === 'rent' || savedFilters?.purpose === 'sale'
        ? savedFilters.purpose
        : 'all',
    condition: savedFilters?.condition ? String(savedFilters.condition) : 'all',
    listingId: params.get('listing'),
  };

  if (params.has('q')) {
    next.search = params.get('q') ?? '';
  }
  if (params.has('cat')) {
    const categoryParam = params.get('cat');
    next.category = categoryParam == null || categoryParam === '' ? 'all' : categoryParam;
  }
  if (params.has('sort')) {
    const sortParam = params.get('sort');
    if (sortParam === 'relevance' || sortParam === 'price-asc' || sortParam === 'price-desc' || sortParam === 'title-asc') {
      next.sort = sortParam;
    }
  }
  if (params.has('purpose')) {
    const purposeParam = params.get('purpose');
    if (purposeParam === 'all' || purposeParam === 'rent' || purposeParam === 'sale') {
      next.purpose = purposeParam;
    }
  }
  if (params.has('cond')) {
    const conditionParam = params.get('cond');
    next.condition = conditionParam == null || conditionParam === '' ? 'all' : conditionParam;
  }

  return next;
};

const normalizeSavedBuyer = (parsed: SavedBuyer | null): SavedBuyer => ({
  name: typeof parsed?.name === 'string' ? parsed.name : '',
  email: typeof parsed?.email === 'string' ? parsed.email : '',
  phone: typeof parsed?.phone === 'string' ? parsed.phone : '',
  pref: parsed?.pref === 'phone' ? 'phone' : 'email',
});

const hasBuyerInfo = (buyer: SavedBuyer) => {
  const name = buyer.name?.trim() ?? '';
  const email = buyer.email?.trim() ?? '';
  const phone = buyer.phone?.trim() ?? '';
  return name !== '' || email !== '' || phone !== '';
};

const parseEnvNumber = (raw: string | undefined): number | null => {
  const trimmed = raw?.trim();
  if (trimmed == null || trimmed === '') return null;
  const val = Number(trimmed);
  return Number.isFinite(val) ? val : null;
};

type GlobalWithEnv = Window & { __ENV__?: Record<string, string | undefined> };

const readRuntimeEnv = (key: string): string => {
  if (typeof window === 'undefined') return '';
  const win = window as GlobalWithEnv;
  const fromEnv = win.__ENV__?.[key];
  if (typeof fromEnv === 'string' && fromEnv.trim()) return fromEnv.trim();
  return '';
};

interface MarketplaceStripePaymentFormProps {
  clientSecret: string;
  error: string | null;
  orderId: string;
  totalDisplay: string;
  onSuccess: (orderId: string) => Promise<void> | void;
  onError: (message: string) => void;
}

function MarketplaceStripePaymentForm({ clientSecret, error, orderId, totalDisplay, onSuccess, onError }: MarketplaceStripePaymentFormProps) {
  const stripe = useStripe();
  const elements = useElements();
  const [isSubmitting, setSubmitting] = useState(false);
  const [selectedMethod, setSelectedMethod] = useState<string | null>(null);

  const handleSubmit = async () => {
    if (!stripe || !elements || isSubmitting) return;
    setSubmitting(true);
    try {
      const { error: submitError } = await elements.submit();
      if (submitError) {
        onError(submitError.message ?? 'No pudimos validar los datos de pago.');
        return;
      }
      const { error: confirmError, paymentIntent } = await stripe.confirmPayment({
        elements,
        redirect: 'if_required',
      });
      if (confirmError) {
        onError(confirmError.message ?? 'Stripe no pudo confirmar el pago.');
        return;
      }
      if (paymentIntent?.status === 'succeeded') {
        await onSuccess(orderId);
        return;
      }
      onError(`Stripe dejó el pago en estado ${paymentIntent?.status ?? 'desconocido'}.`);
    } finally {
      setSubmitting(false);
    }
  };

  return (
    <Stack spacing={2}>
      <Typography variant="body2" color="text.secondary">
        Total: {totalDisplay}
      </Typography>
      <PaymentElement onChange={(event) => setSelectedMethod(event.value.type)} />
      {error && <StripePaymentAlternativesNotice clientSecret={clientSecret} failedMethod={selectedMethod} />}
      <Button
        variant="contained"
        onClick={() => {
          void handleSubmit();
        }}
        disabled={!stripe || !elements || isSubmitting}
      >
        {isSubmitting ? 'Confirmando pago...' : 'Confirmar pago'}
      </Button>
    </Stack>
  );
}

const normalizeText = (value: string) =>
  value
    .toLowerCase()
    .normalize('NFD')
    .replace(/[\u0300-\u036f]/g, '')
    .replace(/[^a-z0-9\s]/g, ' ')
    .replace(/\s+/g, ' ')
    .trim();
const normalizePhone = (value: string) => {
  const trimmed = value.trim();
  return trimmed.length > 0 ? trimmed : undefined;
};

const countCartItems = (items: MarketplaceCartItemDTO[]) =>
  items.reduce((acc, it) => acc + it.mciQuantity, 0);

const buildCartMeta = (cart: MarketplaceCartDTO): MarketplaceCartMeta | null => {
  const count = countCartItems(cart.mcItems);
  if (count <= 0) return null;
  return {
    cartId: cart.mcCartId,
    count,
    preview: cart.mcItems.slice(0, 3).map((it) => ({
      title: it.mciTitle,
      subtotal: it.mciSubtotalDisplay,
    })),
    updatedAt: Date.now(),
  };
};

export default function MarketplacePage() {
  const { t } = useTranslation();
  useMetaTags({
    title: 'Marketplace',
    description: 'Descubre equipos, instrumentos y servicios disponibles en TDF Records.',
  });

  const qc = useQueryClient();
  const { session } = useSession();
  const modules = useMemo(
    () => buildAccessibleModuleSet(session?.roles, session?.modules),
    [session?.modules, session?.roles],
  );
  const canManagePhotos = modules.has('ops') || modules.has('admin');
  const paypalClientId = useMemo<string>(() => {
    const paypalBakedClientId = String(import.meta.env?.VITE_PAYPAL_CLIENT_ID ?? '').trim();
    const runtimeVal: string = readRuntimeEnv('VITE_PAYPAL_CLIENT_ID');
    const cleanedRuntime = runtimeVal.trim();
    return paypalBakedClientId !== '' ? paypalBakedClientId : cleanedRuntime;
  }, []);
  const stripePublishableKey = useMemo<string>(() => {
    const stripeBakedPublishableKey = String(import.meta.env?.VITE_STRIPE_PUBLISHABLE_KEY ?? '').trim();
    const runtimeVal = readRuntimeEnv('VITE_STRIPE_PUBLISHABLE_KEY');
    return stripeBakedPublishableKey !== '' ? stripeBakedPublishableKey : runtimeVal.trim();
  }, []);
  const stripePromise = useMemo(
    () => (stripePublishableKey ? loadStripe(stripePublishableKey) : null),
    [stripePublishableKey],
  );
  const [initialViewState] = useState<MarketplaceInitialViewState>(() => {
    if (typeof window === 'undefined') return DEFAULT_MARKETPLACE_VIEW_STATE;
    return resolveMarketplaceInitialViewState(
      window.location.search,
      parseSavedFilters(readOptionalBrowserStorage('local', FILTERS_KEY)),
    );
  });
  const [initialBuyerSnapshot] = useState<SavedBuyer>(() => {
    if (typeof window === 'undefined') return normalizeSavedBuyer(null);
    return normalizeSavedBuyer(parseSavedBuyer(readSessionPersonalData(BUYER_INFO_KEY)));
  });
  const [initialListingId] = useState<string | null>(initialViewState.listingId);
  const [search, setSearch] = useState(initialViewState.search);
  const [toastState, setToastState] = useState<{ message: string; cartAction: boolean } | null>(null);
  const toast = toastState?.message ?? null;
  const showToast = useCallback((message: string | null, options?: { cartAction?: boolean }) => {
    setToastState(message ? { message, cartAction: Boolean(options?.cartAction) } : null);
  }, []);
  const setToast = useCallback((message: string | null) => showToast(message), [showToast]);
  const [cartDrawerOpen, setCartDrawerOpen] = useState(false);
  const theme = useTheme();
  const isCompactViewport = useMediaQuery(theme.breakpoints.down('md'));
  const location = useLocation();
  const [copyToast, setCopyToast] = useState<string | null>(null);
  const [photoDialogListing, setPhotoDialogListing] = useState<MarketplaceItemDTO | null>(null);
  const [photoError, setPhotoError] = useState<string | null>(null);
  const [pendingPhotoUrl, setPendingPhotoUrl] = useState<string | null>(null);
  const [cartId, setCartId] = useState<string | null>(() => {
    if (typeof window === 'undefined') return null;
    return readOptionalBrowserStorage('local', CART_STORAGE_KEY);
  });
  const [category, setCategory] = useState<string>(initialViewState.category);
  const [purpose, setPurpose] = useState<'all' | 'rent' | 'sale'>(initialViewState.purpose);
  const [condition, setCondition] = useState<string>(initialViewState.condition);
  const [sort, setSort] = useState<'relevance' | 'price-asc' | 'price-desc' | 'title-asc'>(initialViewState.sort);
  // Contact saved on this device wins; otherwise a signed-in buyer starts from
  // what the account already knows.
  const [buyerName, setBuyerName] = useState(() => (hasBuyerInfo(initialBuyerSnapshot) ? initialBuyerSnapshot.name ?? '' : sessionContactDefaults(session).name));
  const [buyerEmail, setBuyerEmail] = useState(() => (hasBuyerInfo(initialBuyerSnapshot) ? initialBuyerSnapshot.email ?? '' : sessionContactDefaults(session).email));
  const [buyerPhone, setBuyerPhone] = useState(initialBuyerSnapshot.phone ?? '');
  const [contactPref, setContactPref] = useState<'email' | 'phone'>(initialBuyerSnapshot.pref ?? 'email');
  const [savedBuyerSnapshot, setSavedBuyerSnapshot] = useState<SavedBuyer | null>(
    hasBuyerInfo(initialBuyerSnapshot) ? initialBuyerSnapshot : null,
  );
  const [lastOrder, setLastOrder] = useState<MarketplaceOrderDTO | null>(null);
  const [stripeDialogOpen, setStripeDialogOpen] = useState(false);
  const [stripeIntent, setStripeIntent] = useState<StripePaymentIntentDTO | null>(null);
  const [stripeError, setStripeError] = useState<string | null>(null);
  const [paypalReady, setPaypalReady] = useState(false);
  const [paypalDialogOpen, setPaypalDialogOpen] = useState(false);
  const [paypalOrder, setPaypalOrder] = useState<{ orderId: string; paypalOrderId: string; lookupToken: string } | null>(null);
  const [paypalError, setPaypalError] = useState<string | null>(null);
  const showStripeOption = false;
  const paypalConfiguredInBrowser = Boolean(paypalClientId);
  const columnScrollHeight = { xs: 'auto', md: 'calc(100vh - 240px)' };
  const datafastFormRef = useRef<HTMLDivElement>(null);
  const [datafastDialogOpen, setDatafastDialogOpen] = useState(false);
  const [datafastCheckout, setDatafastCheckout] = useState<DatafastCheckoutDTO | null>(null);
  const [datafastError, setDatafastError] = useState<string | null>(null);
  const [datafastWidgetKey, setDatafastWidgetKey] = useState(0);
  const [datafastUnavailable, setDatafastUnavailable] = useState(false);
  const [paymentMethod, setPaymentMethod] = useState<MarketplacePaymentMethod>(() => {
    if (typeof window === 'undefined') return 'contact';
    const saved = readOptionalBrowserStorage('local', PAYMENT_PREF_KEY);
    return saved === 'card' || saved === 'paypal' || saved === 'contact' ? saved : 'contact';
  });
  const [reviewOpen, setReviewOpen] = useState(false);
  const [detailOpen, setDetailOpen] = useState(false);
  const [selectedListing, setSelectedListing] = useState<MarketplaceItemDTO | null>(null);
  const [rentalDialogListing, setRentalDialogListing] = useState<MarketplaceItemDTO | null>(null);
  const [rentalStartDate, setRentalStartDate] = useState('');
  const [rentalEndDate, setRentalEndDate] = useState('');
  const [rentalTermsAccepted, setRentalTermsAccepted] = useState(false);
  const [rentalIdentityType, setRentalIdentityType] = useState<'cedula' | 'passport' | 'ruc'>('cedula');
  const [rentalIdentityNumber, setRentalIdentityNumber] = useState('');
  const [rentalTermsDialogListing, setRentalTermsDialogListing] = useState<MarketplaceItemDTO | null>(null);
  const [rentalTermsForm, setRentalTermsForm] = useState({
    dailyRate: '', weeklyRate: '', deposit: '', lateFee: '', minDays: '1', maxDays: '30',
    cancellationHours: '24', version: '', summary: '', active: true,
  });
  const [imagePreview, setImagePreview] = useState<{ src: string; alt: string } | null>(null);
  const [brokenPhotoUrls, setBrokenPhotoUrls] = useState<Set<string>>(() => new Set());
  const [showRestoreBanner, setShowRestoreBanner] = useState(false);
  const adaUsdRate = useMemo(() => parseEnvNumber(import.meta.env?.VITE_ADA_USD_RATE), []);
  const sedUsdRate = useMemo(() => parseEnvNumber(import.meta.env?.VITE_SED_USD_RATE), []);
  const showTokenRates = Boolean(adaUsdRate ?? sedUsdRate);
  const normalizedSearchTerm = useMemo(() => normalizeText(search.trim()), [search]);
  const searchTokens = useMemo(() => normalizedSearchTerm.split(' ').filter(Boolean), [normalizedSearchTerm]);
  const cartQuery = useQuery<MarketplaceCartDTO>({
    queryKey: ['marketplace-cart', cartId ?? ''],
    enabled: Boolean(cartId),
    queryFn: async () => {
      if (!cartId) throw new Error('no-cart');
      return Marketplace.getCart(cartId);
    },
  });
  const cart = cartQuery.data;
  const cartReadPending = Boolean(cartId) && cartQuery.isPending;
  const cartReadPaused = Boolean(cartId) && cartQuery.fetchStatus === 'paused';
  const cartNeedsConfirmation = Boolean(cartId)
    && (cartQuery.isPending || cartQuery.isError || cartQuery.fetchStatus !== 'idle');
  const cartItems = useMemo<MarketplaceCartItemDTO[]>(() => cart?.mcItems ?? [], [cart]);
  const rentalCartItem = cartItems.find((item) => item.mciPurpose === 'rent') ?? null;
  const isRentalCart = Boolean(rentalCartItem);
  const paypalCurrency = cart?.mcCurrency?.trim().toUpperCase() ?? null;
  const marketplacePaymentMethodsQuery = useQuery({
    queryKey: [
      'marketplacePaymentMethods',
      cart?.mcCurrency ?? '',
      cart?.mcSubtotalCents ?? 0,
      isRentalCart,
    ],
    enabled: Boolean(cart && cart.mcSubtotalCents > 0),
    retry: false,
    queryFn: () => loadAvailableCheckoutMethods({
      currency: cart?.mcCurrency ?? 'USD',
      amountMinor: cart?.mcSubtotalCents ?? 0,
      productFlow: 'marketplace',
      marketplace: true,
    }),
  });
  const showPaypalOption = paypalConfiguredInBrowser && marketplacePaymentMethodsQuery.isSuccess
    && Boolean(marketplacePaymentMethodsQuery.data?.paypal);
  const showDatafastOption = !datafastUnavailable && marketplacePaymentMethodsQuery.isSuccess
    && Boolean(marketplacePaymentMethodsQuery.data?.datafast);
  const [savedCartMeta, setSavedCartMeta] = useState<{ cartId: string; count: number; updatedAt: number | null } | null>(() => {
    const meta = readCartMeta();
    return meta ? { cartId: meta.cartId, count: meta.count, updatedAt: meta.updatedAt } : null;
  });
  // Another tab can create, replace or change the cart. The header badge
  // follows storage events; mirror them into this page's cart state so the
  // drawer and checkout act on the same cart the badge counts.
  useEffect(() => {
    if (typeof window === 'undefined') return undefined;
    const handleStorage = (event: StorageEvent) => {
      if (event.key !== null && event.key !== CART_STORAGE_KEY && event.key !== CART_META_KEY) return;
      const nextCartId = readOptionalBrowserStorage('local', CART_STORAGE_KEY);
      const meta = readCartMeta();
      setCartId(nextCartId);
      setSavedCartMeta(meta ? { cartId: meta.cartId, count: meta.count, updatedAt: meta.updatedAt } : null);
      void qc.invalidateQueries({ queryKey: ['marketplace-cart'] });
    };
    window.addEventListener('storage', handleStorage);
    return () => window.removeEventListener('storage', handleStorage);
  }, [qc]);
  const datafastReturnUrl = useMemo(() => {
    if (!datafastCheckout || typeof window === 'undefined') return '';
    const url = new URL('/marketplace/pago-datafast', window.location.origin);
    url.searchParams.set('orderId', datafastCheckout.dcOrderId);
    return url.toString();
  }, [datafastCheckout]);
  const stripeElementsOptions = useMemo<StripeElementsOptions | null>(() => {
    if (!stripeIntent) return null;
    return {
      clientSecret: stripeIntent.spiClientSecret,
      appearance: {
        theme: 'stripe',
      },
    };
  }, [stripeIntent]);
  const isValidEmail = useMemo(() => /\S+@\S+\.\S+/.test(buyerEmail.trim()), [buyerEmail]);
  const isValidName = useMemo(() => buyerName.trim().length > 1, [buyerName]);
  const isValidPhone = useMemo(() => {
    if (contactPref !== 'phone') return true;
    const cleaned = normalizePhone(buyerPhone) ?? '';
    return cleaned.length >= 7;
  }, [buyerPhone, contactPref]);
  const isValidRentalPhone = useMemo(
    () => (buyerPhone.match(/[0-9]/g)?.length ?? 0) >= 8,
    [buyerPhone],
  );
  const isValidRentalIdentity = useMemo(() => {
    const normalized = rentalIdentityNumber.trim();
    const canonical = normalized.replace(/[^A-Za-z0-9]/g, '');
    return canonical.length >= 5
      && canonical.length <= 32
      && /^[A-Za-z0-9 .-]+$/.test(normalized);
  }, [rentalIdentityNumber]);
  const todayIso = useMemo(() => new Date().toISOString().slice(0, 10), []);
  const rentalDateError = useMemo(() => {
    if (!rentalStartDate || !rentalEndDate) return 'Selecciona fecha de inicio y devolución.';
    if (rentalStartDate < todayIso) return 'La fecha de inicio no puede estar en el pasado.';
    if (rentalEndDate < rentalStartDate) return 'La devolución no puede ser anterior al inicio.';
    return '';
  }, [rentalEndDate, rentalStartDate, todayIso]);

  const listingsQuery = useQuery({
    queryKey: ['marketplace-listings'],
    queryFn: () => Marketplace.list(),
    staleTime: 5 * 60 * 1000,
  });

  useEffect(() => {
    if (typeof window === 'undefined') return;
    if (cartId) {
      writeOptionalBrowserPreference(CART_STORAGE_KEY, cartId);
      return;
    }
    removeOptionalBrowserPreference(CART_STORAGE_KEY);
  }, [cartId]);

  useEffect(() => {
    if (typeof window === 'undefined') return;
    writeOptionalBrowserPreference(PAYMENT_PREF_KEY, paymentMethod);
  }, [paymentMethod]);

  useEffect(() => {
    if (!showPaypalOption || !paypalClientId || !paypalCurrency || typeof window === 'undefined') return;
    if (window.paypal) {
      setPaypalReady(true);
      return;
    }
    const script = document.createElement('script');
    script.src = `https://www.paypal.com/sdk/js?client-id=${encodeURIComponent(paypalClientId)}&currency=${encodeURIComponent(paypalCurrency)}`;
    script.async = true;
    script.onload = () => setPaypalReady(true);
    script.onerror = () => setPaypalError('No se pudo cargar PayPal. Intenta de nuevo.');
    document.body.appendChild(script);
    return () => {
      document.body.removeChild(script);
    };
  }, [paypalClientId, paypalCurrency, showPaypalOption]);

  useEffect(() => {
    if (!datafastDialogOpen || !datafastCheckout || typeof window === 'undefined') return;
    if (datafastFormRef.current) {
      datafastFormRef.current.innerHTML = '';
    }
    window.wpwlOptions = datafastWidgetOptions('es');
    const script = document.createElement('script');
    script.src = datafastCheckout.dcWidgetUrl;
    script.async = true;
    script.onerror = () => setDatafastError('No se pudo cargar el formulario de pago.');
    document.body.appendChild(script);
    return () => {
      document.body.removeChild(script);
    };
  }, [datafastCheckout, datafastDialogOpen, datafastWidgetKey]);

  const persistCartMeta = useCallback((data: MarketplaceCartDTO) => {
    // The server cart is authoritative: every refetch/mutation result rewrites
    // the shared meta so the header badge reflects removed/unavailable items.
    const meta = buildCartMeta(data);
    writeCartMeta(meta);
    setSavedCartMeta(meta ? { cartId: meta.cartId, count: meta.count, updatedAt: meta.updatedAt } : null);
  }, []);

  useEffect(() => {
    if (!cartQuery.data) return;
    persistCartMeta(cartQuery.data);
  }, [cartQuery.data, persistCartMeta]);

  const createCartMutation = useMutation<MarketplaceCartDTO, Error, void>({
    mutationFn: Marketplace.createCart,
    onSuccess: (data) => {
      setCartId(data.mcCartId);
    },
  });

  const ensuringCartRef = useRef<Promise<string> | null>(null);

  const ensureCart = useCallback(async (): Promise<string> => {
    if (cartId) return cartId;
    if (ensuringCartRef.current) {
      return ensuringCartRef.current;
    }
    const promise = createCartMutation.mutateAsync().then((data) => {
      setCartId((prev) => prev ?? data.mcCartId);
      return data.mcCartId;
    }).finally(() => {
      ensuringCartRef.current = null;
    });
    ensuringCartRef.current = promise;
    return promise;
  }, [cartId, createCartMutation]);

  const upsertItemMutation = useMutation<
    MarketplaceCartDTO,
    Error,
    { listingId: string; quantity: number; rentalStartDate?: string; rentalEndDate?: string }
  >({
    mutationFn: async ({ listingId, quantity, rentalStartDate: startDate, rentalEndDate: endDate }) => {
      const ensuredCart = await ensureCart();
      return Marketplace.upsertItem(ensuredCart, {
        mciuListingId: listingId,
        mciuQuantity: quantity,
        ...(startDate && endDate
          ? { mciuRentalStartDate: startDate, mciuRentalEndDate: endDate }
          : {}),
      });
    },
    onSuccess: (data, variables) => {
      qc.setQueryData(['marketplace-cart', data.mcCartId], data);
      persistCartMeta(data);
      if (variables.quantity > 0) {
        // Keep the visitor on the product; offer a one-tap way to the cart.
        showToast('Agregado al carrito', { cartAction: true });
      } else {
        setToast('Carrito actualizado');
      }
    },
  });

  const clearCheckoutCart = useCallback(() => {
    qc.removeQueries({ queryKey: ['marketplace-cart'] });
    setCartId(null);
    setSavedCartMeta(null);
    setShowRestoreBanner(false);
    clearStoredCart();
  }, [qc]);

  const checkoutRequest = useCallback(
    () => buildMarketplaceCheckoutRequest(
      buyerName,
      buyerEmail,
      buyerPhone,
      isRentalCart
        ? {
            termsAccepted: rentalTermsAccepted,
            identityType: rentalIdentityType,
            identityNumber: rentalIdentityNumber,
          }
        : undefined,
    ),
    [
      buyerEmail,
      buyerName,
      buyerPhone,
      isRentalCart,
      rentalIdentityNumber,
      rentalIdentityType,
      rentalTermsAccepted,
    ],
  );

  const checkoutMutation = useMutation({
    mutationFn: async () => {
      const ensuredCart = await ensureCart();
      const order = await Marketplace.checkout(
        ensuredCart,
        checkoutRequest(),
        getMarketplaceCheckoutIdempotencyKey(ensuredCart, 'bank_transfer'),
      );
      return order;
    },
    onSuccess: (order) => {
      storeMarketplaceLookupToken(order.moOrderId, order.moLookupToken);
      setLastOrder(order);
      qc.removeQueries({ queryKey: ['marketplace-cart'] });
      setCartId(null);
      setSavedCartMeta(null);
      setShowRestoreBanner(false);
      clearStoredCart();
      setToast(
        `Pedido creado y pendiente de pago. Te contactaremos por ${
          contactPref === 'email' ? 'correo' : 'teléfono/WhatsApp'
        } en menos de 24 h.`,
      );
    },
  });

  const stripePaymentIntentMutation = useMutation<StripePaymentIntentDTO, Error, void>({
    mutationFn: async () => {
      const ensuredCart = await ensureCart();
      return Marketplace.stripePaymentIntent(
        ensuredCart,
        checkoutRequest(),
        getMarketplaceCheckoutIdempotencyKey(ensuredCart, 'stripe'),
      );
    },
    onSuccess: (dto) => {
      setStripeIntent(dto);
      setStripeDialogOpen(true);
      setStripeError(null);
    },
    onError: () => {
      setStripeError('No pudimos iniciar el pago con Stripe. Revisa tus datos.');
    },
  });

  const datafastBuyerPrompt = useDatafastBuyerPrompt();
  const datafastCheckoutMutation = useMutation<DatafastCheckoutDTO, Error, DatafastBuyerDetails>({
    mutationFn: async (buyer) => {
      const ensuredCart = await ensureCart();
      return Marketplace.datafastCheckout(
        ensuredCart,
        { ...checkoutRequest(), mcrDatafastBuyer: buyer },
        getMarketplaceCheckoutIdempotencyKey(ensuredCart, 'datafast'),
      );
    },
    onSuccess: (dto) => {
      storeMarketplaceLookupToken(dto.dcOrderId, dto.dcLookupToken);
      setDatafastCheckout(dto);
      setDatafastDialogOpen(true);
      setDatafastError(null);
      setDatafastUnavailable(false);
      setDatafastWidgetKey((k) => k + 1);
    },
    onError: () => {
      setDatafastError('No pudimos iniciar el pago con tarjeta. Revisa tus datos.');
      setDatafastUnavailable(true);
      setPaymentMethod('contact');
    },
  });

  const createPaypalOrderMutation = useMutation({
    mutationFn: async () => {
      const ensuredCart = await ensureCart();
      return Marketplace.createPaypalOrder(
        ensuredCart,
        checkoutRequest(),
        getMarketplaceCheckoutIdempotencyKey(ensuredCart, 'paypal'),
      );
    },
    onSuccess: (data) => {
      if (!data.pcLookupToken) {
        setPaypalError('La orden PayPal no incluyó un acceso seguro de seguimiento. Intenta nuevamente.');
        return;
      }
      storeMarketplaceLookupToken(data.pcOrderId, data.pcLookupToken);
      setPaypalOrder({
        orderId: data.pcOrderId,
        paypalOrderId: data.pcPaypalOrderId,
        lookupToken: data.pcLookupToken,
      });
      setPaypalDialogOpen(true);
      setPaypalError(null);
    },
    onError: () => setPaypalError('No pudimos crear la orden PayPal. Revisa tus datos.'),
  });

  const capturePaypalMutation = useMutation<
    MarketplaceOrderDTO,
    Error,
    { orderId: string; paypalOrderId: string }
  >({
    mutationFn: ({ orderId, paypalOrderId }) => {
      const lookupToken = paypalOrder?.lookupToken ?? loadMarketplaceLookupToken(orderId);
      if (!lookupToken) throw new Error('No secure marketplace order lookup token');
      return Marketplace.capturePaypalOrder(
        { pcCaptureOrderId: orderId, pcCapturePaypalId: paypalOrderId },
        lookupToken,
      );
    },
    onSuccess: (order) => {
      setLastOrder(order);
      setPaypalDialogOpen(false);
      setPaypalOrder(null);
      const paid = isPaidOrderStatus(order.moCheckoutStatus ?? order.moStatus);
      if (!paid) {
        setToast('PayPal está procesando el pago. Conservamos tu carrito hasta recibir confirmación verificable.');
        return;
      }
      qc.removeQueries({ queryKey: ['marketplace-cart'] });
      setCartId(null);
      setSavedCartMeta(null);
      setShowRestoreBanner(false);
      clearStoredCart();
      setToast('Pago verificado con PayPal. Gracias por tu compra.');
    },
    onError: () => setPaypalError('No pudimos confirmar el pago. Intenta de nuevo.'),
  });

  const updatePhotoMutation = useMutation({
    mutationFn: ({ assetId, photoUrl }: { assetId: string; photoUrl: string | null }) =>
      Inventory.update(assetId, { uPhotoUrl: photoUrl }),
    onSuccess: (_asset, { assetId, photoUrl }) => {
      const normalized = photoUrl ?? null;
      qc.setQueryData<MarketplaceItemDTO[]>(['marketplace-listings'], (prev) =>
        prev?.map((item) => (item.miAssetId === assetId ? { ...item, miPhotoUrl: normalized } : item)),
      );
      setSelectedListing((prev) =>
        prev?.miAssetId === assetId ? { ...prev, miPhotoUrl: normalized } : prev,
      );
      setPhotoDialogListing((prev) =>
        prev?.miAssetId === assetId ? { ...prev, miPhotoUrl: normalized } : prev,
      );
      setPendingPhotoUrl(null);
      setPhotoError(null);
      setToast(photoUrl ? 'Foto guardada para este equipo' : 'Foto eliminada');
      void qc.invalidateQueries({ queryKey: ['marketplace-listings'] });
    },
    onError: (err) => {
      setPhotoError(friendlyErrorMessage(err, 'No se pudo actualizar la foto.'));
      setPendingPhotoUrl(null);
    },
  });

  const updateRentalTermsMutation = useMutation({
    mutationFn: () => {
      if (!rentalTermsDialogListing) throw new Error('No rental listing selected');
      if (rentalTermsFormInvalid) throw new Error('Revisa los importes y límites de renta.');
      const readInteger = (value: string) => Number(value.trim());
      return Marketplace.updateRentalTerms(rentalTermsDialogListing.miListingId, {
        mrtuDailyRateUsdCents: rentalAmounts.dailyRate.cents!,
        mrtuWeeklyRateUsdCents: rentalAmounts.weeklyRate.cents,
        mrtuSecurityDepositUsdCents: rentalAmounts.deposit.cents!,
        mrtuLateFeeUsdCents: rentalAmounts.lateFee.cents!,
        mrtuMinDays: readInteger(rentalTermsForm.minDays),
        mrtuMaxDays: readInteger(rentalTermsForm.maxDays),
        mrtuCancellationWindowHours: readInteger(rentalTermsForm.cancellationHours),
        mrtuTimezone: 'America/Guayaquil',
        mrtuTermsVersion: rentalTermsForm.version.trim(),
        mrtuTermsSummary: rentalTermsForm.summary.trim(),
        mrtuActive: rentalTermsForm.active,
      });
    },
    onSuccess: (updated) => {
      qc.setQueryData<MarketplaceItemDTO[]>(['marketplace-listings'], (current) =>
        current?.map((listing) => listing.miListingId === updated.miListingId ? updated : listing),
      );
      setRentalTermsDialogListing(null);
      setToast(updated.miRentalTermsVersion ? 'Tarifa y términos de renta activados' : 'Renta desactivada');
    },
  });

  const listings = useMemo(() => listingsQuery.data ?? [], [listingsQuery.data]);
  const initialListingHandledRef = useRef(false);
  const categories = useMemo(
    () => Array.from(new Set(listings.map((item) => item.miCategory).filter(Boolean))),
    [listings],
  );
  const conditions: string[] = useMemo(
    () => Array.from(new Set(listings.map((item) => item.miCondition).filter((v): v is string => Boolean(v)))),
    [listings],
  );
  const resolvedCategory = useMemo(
    () => (category !== 'all' && categories.includes(category) ? category : 'all'),
    [categories, category],
  );
  const resolvedCondition = useMemo(
    () => (condition !== 'all' && conditions.includes(condition) ? condition : 'all'),
    [condition, conditions],
  );
  const filteredListings = useMemo(() => {
    return listings.filter((item) => {
      const matchesCategory = resolvedCategory === 'all' ? true : item.miCategory === resolvedCategory;
      const matchesPurpose = purpose === 'all' ? true : item.miPurpose === purpose;
      const matchesCondition = resolvedCondition === 'all' ? true : item.miCondition === resolvedCondition;
      if (searchTokens.length === 0) return matchesCategory && matchesPurpose && matchesCondition;
      const haystack = [
        item.miTitle,
        item.miBrand,
        item.miModel,
        item.miCategory,
        item.miListingId,
        item.miAssetId,
      ]
        .filter(Boolean)
        .join(' ');
      const haystackNormalized = normalizeText(haystack);
      const matchesText = searchTokens.every((token) => haystackNormalized.includes(token));
      return matchesCategory && matchesPurpose && matchesCondition && matchesText;
    });
  }, [listings, purpose, resolvedCategory, resolvedCondition, searchTokens]);
  const computeRelevanceScore = useCallback((item: MarketplaceItemDTO) => {
    const status = (item.miStatus ?? '').toLowerCase();
    const isInStock = status.includes('stock') || status.includes('disponible');
    let score = 0;
    if (isInStock) score += 3;
    if (item.miPurpose === 'sale') score += 1;
    if (normalizedSearchTerm) {
      const title = normalizeText(item.miTitle ?? '');
      const brand = normalizeText(item.miBrand ?? '');
      if (title.startsWith(normalizedSearchTerm)) score += 3;
      else if (title.includes(normalizedSearchTerm)) score += 2;
      if (!title.startsWith(normalizedSearchTerm) && brand.startsWith(normalizedSearchTerm)) score += 1;
    }
    return score;
  }, [normalizedSearchTerm]);
  const sortedListings = useMemo(() => {
    const list = [...filteredListings];
    switch (sort) {
      case 'relevance':
        return list.sort(
          (a, b) => computeRelevanceScore(b) - computeRelevanceScore(a) || a.miPriceUsdCents - b.miPriceUsdCents,
        );
      case 'price-asc':
        return list.sort((a, b) => a.miPriceUsdCents - b.miPriceUsdCents);
      case 'price-desc':
        return list.sort((a, b) => b.miPriceUsdCents - a.miPriceUsdCents);
      case 'title-asc':
        return list.sort((a, b) => a.miTitle.localeCompare(b.miTitle));
    }

    return assertNever(sort, 'marketplace sort');
  }, [computeRelevanceScore, filteredListings, sort]);
  const cartItemCount = countCartItems(cartItems);
  const cartListingIds = useMemo(
    () => new Set(cartItems.filter((it) => it.mciQuantity > 0).map((it) => it.mciListingId)),
    [cartItems],
  );
  const pendingAddListingId = upsertItemMutation.isPending && (upsertItemMutation.variables?.quantity ?? 0) > 0
    ? upsertItemMutation.variables?.listingId ?? null
    : null;
  const addButtonLabel = (listing: MarketplaceItemDTO) => {
    if (listing.miPurpose === 'rent') {
      return listing.miRentalTermsVersion ? 'Elegir fechas' : 'Renta en revisión';
    }
    if (pendingAddListingId === listing.miListingId) return 'Agregando…';
    if (cartListingIds.has(listing.miListingId)) return 'En tu carrito';
    return 'Agregar';
  };
  const hasCartItems = cartItems.length > 0;
  const cartSubtotal = cart?.mcSubtotalDisplay ?? formatCurrencyForUser(0, paypalCurrency ?? resolveRuntimeCurrency());
  const checkoutDisabledReason = useMemo(() => {
    if (cartNeedsConfirmation) return 'Confirma tu carrito antes de continuar. Reintenta cargarlo.';
    if (!hasCartItems || cartItemCount === 0) return 'Agrega al menos un producto para continuar.';
    if (!isValidName) return 'Ingresa tu nombre para coordinar el pedido.';
    if (!isValidEmail) return 'Ingresa un correo válido.';
    if (isRentalCart && !isValidRentalPhone) return 'La renta requiere un teléfono de contacto válido.';
    if (isRentalCart && !isValidRentalIdentity) return 'Completa un documento válido para la entrega del equipo.';
    if (isRentalCart && !rentalTermsAccepted) return 'Acepta los términos versionados de la renta.';
    if (!isValidPhone && contactPref === 'phone') return 'Agrega un teléfono para coordinar por WhatsApp.';
    return '';
  }, [
    cartNeedsConfirmation,
    cartItemCount,
    contactPref,
    hasCartItems,
    isRentalCart,
    isValidEmail,
    isValidName,
    isValidPhone,
    isValidRentalIdentity,
    isValidRentalPhone,
    rentalTermsAccepted,
  ]);
  useEffect(() => {
    if (!paypalConfiguredInBrowser && (modules.has('ops') || modules.has('admin'))) {
      logger.warn('PayPal deshabilitado: falta VITE_PAYPAL_CLIENT_ID en build o runtime.');
    }
  }, [paypalConfiguredInBrowser, modules]);

  useEffect(() => {
    if (!listingsQuery.isSuccess) return;
    if (category !== 'all' && resolvedCategory === 'all') {
      setCategory('all');
    }
  }, [category, listingsQuery.isSuccess, resolvedCategory]);

  useEffect(() => {
    if (!listingsQuery.isSuccess) return;
    if (condition !== 'all' && resolvedCondition === 'all') {
      setCondition('all');
    }
  }, [condition, listingsQuery.isSuccess, resolvedCondition]);

  useEffect(() => {
    if (paymentMethod === 'stripe' && !showStripeOption) {
      setPaymentMethod('contact');
    }
    if (paymentMethod === 'paypal' && !showPaypalOption) {
      setPaymentMethod('contact');
    }
    if (paymentMethod === 'card' && !showDatafastOption) {
      setPaymentMethod('contact');
    }
  }, [paymentMethod, showDatafastOption, showPaypalOption, showStripeOption]);
  const resetFilters = () => {
    setSearch('');
    setCategory('all');
    setSort('relevance');
    setPurpose('all');
    setCondition('all');
  };
  const filtersActiveCount =
    (search.trim() ? 1 : 0) +
    (resolvedCategory !== 'all' ? 1 : 0) +
    (purpose !== 'all' ? 1 : 0) +
    (resolvedCondition !== 'all' ? 1 : 0) +
    (sort !== 'relevance' ? 1 : 0);

  useEffect(() => {
    if (!savedCartMeta?.cartId || savedCartMeta.count <= 0 || hasCartItems) {
      setShowRestoreBanner(false);
      return;
    }
    setShowRestoreBanner(true);
  }, [hasCartItems, savedCartMeta]);
  const restorableCartMeta = savedCartMeta?.cartId && savedCartMeta.count > 0 && !hasCartItems ? savedCartMeta : null;
  const scrollToListings = () => {
    if (typeof window === 'undefined') return;
    const el = document.getElementById('marketplace-listings');
    if (el?.scrollIntoView) {
      el.scrollIntoView({ behavior: 'smooth', block: 'start' });
      return;
    }
    window.scrollTo({ top: 0, behavior: 'smooth' });
  };

  useEffect(() => {
    if (typeof window === 'undefined') return;
    try {
      const payload = { name: buyerName, email: buyerEmail, phone: buyerPhone, pref: contactPref };
      if (hasBuyerInfo(payload)) {
        writeSessionPersonalData(BUYER_INFO_KEY, JSON.stringify(payload));
        return;
      }
      clearSessionPersonalData(BUYER_INFO_KEY);
    } catch {
      // ignore storage errors
    }
  }, [buyerName, buyerEmail, buyerPhone, contactPref]);

  useEffect(() => {
    if (initialListingHandledRef.current) return;
    if (!initialListingId) {
      initialListingHandledRef.current = true;
      return;
    }
    if (listingsQuery.isLoading) return;

    initialListingHandledRef.current = true;
    const listing = listings.find((item) => item.miListingId === initialListingId);
    if (listing) {
      setSelectedListing(listing);
      setDetailOpen(true);
    }
  }, [initialListingId, listings, listingsQuery.isLoading]);

  useEffect(() => {
    if (typeof window === 'undefined') return;
    try {
      const payload = { search, category, sort, purpose, condition };
      writeOptionalBrowserPreference(FILTERS_KEY, JSON.stringify(payload));
      const params = new URLSearchParams(window.location.search);
      if (search) params.set('q', search); else params.delete('q');
      if (category !== 'all') params.set('cat', category); else params.delete('cat');
      if (sort !== 'relevance') params.set('sort', sort); else params.delete('sort');
      if (purpose !== 'all') params.set('purpose', purpose); else params.delete('purpose');
      if (condition !== 'all') params.set('cond', condition); else params.delete('cond');
      const next = params.toString();
      const nextUrl = `${window.location.pathname}${next ? `?${next}` : ''}${window.location.hash}`;
      window.history.replaceState({}, '', nextUrl);
    } catch {
      // ignore storage errors
    }
  }, [search, category, sort, purpose, condition]);

  useEffect(() => {
    if (!paypalDialogOpen || !paypalOrder || !paypalReady || typeof window === 'undefined' || !window.paypal) return;
    const container = document.getElementById('paypal-button-container');
    if (!container) return;
    container.innerHTML = '';
    const buttons = window.paypal.Buttons({
      style: { layout: 'vertical' },
      createOrder: () => paypalOrder.paypalOrderId,
      onApprove: async (data: PaypalApproveData) => {
        const orderId = data?.orderID ?? paypalOrder.paypalOrderId;
        await capturePaypalMutation.mutateAsync({ orderId: paypalOrder.orderId, paypalOrderId: orderId });
      },
      onCancel: () => {
        setToast('Pago cancelado.');
        setPaypalDialogOpen(false);
      },
      onError: () => {
        setPaypalError('Error con PayPal. Intenta nuevamente.');
        setPaypalDialogOpen(false);
      },
    });
    buttons
      .render(container)
      .catch(() => {
        setPaypalError('No pudimos cargar PayPal. Revisa bloqueadores o intenta de nuevo.');
        setPaypalDialogOpen(false);
      });
    return () => {
      if (buttons.close) buttons.close();
      container.innerHTML = '';
    };
  }, [capturePaypalMutation, paypalDialogOpen, paypalOrder, paypalReady, setToast]);

  const handleAdd = (listing: MarketplaceItemDTO) => {
    if (listing.miPurpose === 'rent') {
      if (!listing.miRentalTermsVersion) {
        setToast('Esta renta sigue bloqueada hasta que Operaciones apruebe su tarifa, depósito y términos.');
        return;
      }
      if (cartItems.some((item) => item.mciPurpose !== 'rent')) {
        setToast('Las ventas y rentas usan carritos separados. Vacía el carrito de venta para continuar.');
        return;
      }
      setRentalDialogListing(listing);
      setRentalStartDate('');
      setRentalEndDate('');
      return;
    }
    if (cartItems.some((item) => item.mciPurpose === 'rent')) {
      setToast('Las ventas y rentas usan carritos separados. Vacía la renta para continuar con la compra.');
      return;
    }
    if (!isListingAvailable(listing.miStatus)) {
      setToast('Este artículo no está disponible en este momento.');
      return;
    }
    const currentQty =
      cart?.mcItems.find((item) => item.mciListingId === listing.miListingId)?.mciQuantity ?? 0;
    if (currentQty >= 1) {
      showToast('Este activo físico ya está en tu carrito.', { cartAction: true });
      return;
    }
    // Quantity is *set* (not incremented) server-side, so a repeated tap that
    // slips through is idempotent; the button is also disabled while pending.
    if (upsertItemMutation.isPending) return;
    upsertItemMutation.mutate({ listingId: listing.miListingId, quantity: 1 });
  };

  const openCartDrawer = useCallback(() => {
    setToastState(null);
    setCartDrawerOpen(true);
  }, []);

  const closeCartDrawer = useCallback(() => {
    setCartDrawerOpen(false);
  }, []);

  useEffect(() => {
    if (typeof window === 'undefined') return undefined;
    window.addEventListener(CART_OPEN_EVENT, openCartDrawer);
    return () => window.removeEventListener(CART_OPEN_EVENT, openCartDrawer);
  }, [openCartDrawer]);

  useEffect(() => {
    if (typeof window === 'undefined') return;
    if (location.hash !== `#${CART_HASH}`) return;
    openCartDrawer();
    // Drop the hash so the filter URL sync does not keep re-opening the cart
    // and a later reload lands on the catalog. History state is preserved.
    try {
      if (window.location.hash === `#${CART_HASH}`) {
        window.history.replaceState(
          window.history.state,
          '',
          `${window.location.pathname}${window.location.search}`,
        );
      }
    } catch {
      // Non-critical: the drawer is already open.
    }
  }, [location.hash, location.key, openCartDrawer]);

  const goToCheckoutFromDrawer = () => {
    setCartDrawerOpen(false);
    if (typeof window === 'undefined') return;
    // Wait for the drawer to release focus before moving it to the form.
    window.setTimeout(() => {
      const el = document.getElementById('marketplace-checkout');
      if (!el) return;
      el.scrollIntoView?.({ behavior: 'smooth', block: 'start' });
      el.focus({ preventScroll: true });
    }, 250);
  };

  const browseFromDrawer = () => {
    setCartDrawerOpen(false);
    if (typeof window === 'undefined') return;
    window.setTimeout(() => {
      const el = document.getElementById('marketplace-listings');
      el?.scrollIntoView?.({ behavior: 'smooth', block: 'start' });
    }, 250);
  };

  const confirmRentalDates = () => {
    if (!rentalDialogListing || rentalDateError) return;
    upsertItemMutation.mutate(
      {
        listingId: rentalDialogListing.miListingId,
        quantity: 1,
        rentalStartDate,
        rentalEndDate,
      },
      {
        onSuccess: () => {
          setRentalDialogListing(null);
          setRentalStartDate('');
          setRentalEndDate('');
        },
      },
    );
  };

  const handleUpdateQty = (item: MarketplaceCartItemDTO, quantity: number) => {
    upsertItemMutation.mutate({ listingId: item.mciListingId, quantity });
  };

  const clearCart = async () => {
    if (!hasCartItems) return;
    await ensureCart();
    await Promise.all(
      cartItems.map((item) =>
        upsertItemMutation.mutateAsync({ listingId: item.mciListingId, quantity: 0 }),
      ),
    );
    setToast('Carrito vacío');
  };

  const handleCheckout = () => {
    if (checkoutDisabledReason) {
      setToast(checkoutDisabledReason);
      return;
    }
    checkoutMutation.mutate();
  };

  const handleDatafastCheckout = async () => {
    setDatafastError(null);
    if (checkoutDisabledReason) {
      setDatafastError(checkoutDisabledReason);
      return;
    }
    const buyer = await datafastBuyerPrompt.requestBuyer();
    if (!buyer) return;
    datafastCheckoutMutation.mutate(buyer);
  };

  const handleStripeCheckout = () => {
    setStripeError(null);
    if (!showStripeOption) {
      setStripeError('Stripe no está configurado en este entorno.');
      return;
    }
    if (checkoutDisabledReason) {
      setStripeError(checkoutDisabledReason);
      return;
    }
    stripePaymentIntentMutation.mutate();
  };

  const handleStripePaymentSuccess = async (orderId: string) => {
    try {
      const lookupToken = stripeIntent?.spiLookupToken ?? loadMarketplaceLookupToken(orderId);
      if (!lookupToken) throw new Error('No secure marketplace order lookup token');
      const order = await Marketplace.getOrder(orderId, lookupToken);
      setLastOrder(order);
      if (isPaidOrderStatus(order.moCheckoutStatus ?? order.moStatus)) {
        clearCheckoutCart();
        setToast('Pago confirmado con Stripe. Gracias por tu compra.');
      } else {
        setToast('Stripe devolvió el navegador, pero el servidor aún no verificó el pago. Conservamos tu carrito.');
      }
    } catch {
      setLastOrder(null);
      setToast('No pudimos verificar el pago en el servidor. Conservamos tu carrito; no intentes pagar de nuevo todavía.');
    }
    setStripeDialogOpen(false);
    setStripeIntent(null);
    setStripeError(null);
  };

  const handlePaypalCheckout = () => {
    setPaypalError(null);
    if (checkoutDisabledReason) {
      setPaypalError(checkoutDisabledReason);
      return;
    }
    createPaypalOrderMutation.mutate();
  };

  const handleContinueCheckout = () => {
    if (paymentMethod === 'stripe') {
      handleStripeCheckout();
    } else if (paymentMethod === 'card') {
      void handleDatafastCheckout();
    } else if (paymentMethod === 'paypal') {
      handlePaypalCheckout();
    } else {
      handleCheckout();
    }
  };

  const openReview = () => {
    setReviewOpen(true);
  };

  const closeReview = () => {
    setReviewOpen(false);
  };

  const openDetail = (listing: MarketplaceItemDTO) => {
    setSelectedListing(listing);
    setDetailOpen(true);
  };

  const closeDetail = () => {
    setDetailOpen(false);
    setSelectedListing(null);
  };

  const openImagePreview = (src: string, alt: string) => {
    setImagePreview({ src, alt });
  };

  const closeImagePreview = () => {
    setImagePreview(null);
  };

  // Zoomable photos behave as buttons: reachable with Tab and opened with Enter or Space.
  const imageZoomProps = (src: string, alt: string) => ({
    role: 'button',
    tabIndex: 0,
    'aria-label': `Ampliar foto: ${alt}`,
    onClick: () => openImagePreview(src, alt),
    onKeyDown: (event: ReactKeyboardEvent<HTMLElement>) => {
      if (event.key !== 'Enter' && event.key !== ' ') return;
      event.preventDefault();
      openImagePreview(src, alt);
    },
  });

  const markPhotoUrlBroken = useCallback((url: string) => {
    setBrokenPhotoUrls((prev) => {
      if (prev.has(url)) return prev;
      const next = new Set(prev);
      next.add(url);
      return next;
    });
  }, []);

  const openPhotoDialog = (listing: MarketplaceItemDTO) => {
    if (!canManagePhotos) return;
    setPhotoDialogListing(listing);
    setPhotoError(null);
    setPendingPhotoUrl(null);
  };

  const closePhotoDialog = () => {
    setPhotoDialogListing(null);
    setPhotoError(null);
    setPendingPhotoUrl(null);
  };

  const handlePhotoUploadComplete = (files: DriveFileInfo[]) => {
    const listing = photoDialogListing;
    if (!listing) return;
    const file = files[0];
    const link = file?.publicUrl ?? file?.webContentLink ?? file?.webViewLink ?? null;
    if (!link) {
      setPhotoError('No pudimos obtener el enlace público de la imagen.');
      return;
    }
    setPendingPhotoUrl(link);
    updatePhotoMutation.mutate({ assetId: listing.miAssetId, photoUrl: link });
  };

  const handlePhotoRemoval = () => {
    if (!photoDialogListing) return;
    setPendingPhotoUrl(null);
    updatePhotoMutation.mutate({ assetId: photoDialogListing.miAssetId, photoUrl: null });
  };

  const openRentalTermsDialog = (listing: MarketplaceItemDTO) => {
    if (!canManagePhotos || listing.miPurpose !== 'rent') return;
    setRentalTermsDialogListing(listing);
    setRentalTermsForm({
      dailyRate: formatPriceCentsInput(listing.miPriceUsdCents),
      weeklyRate: formatPriceCentsInput(listing.miRentalWeeklyPriceUsdCents),
      deposit: formatPriceCentsInput(listing.miRentalSecurityDepositUsdCents ?? 0),
      lateFee: formatPriceCentsInput(listing.miRentalLateFeeUsdCents ?? listing.miPriceUsdCents),
      minDays: String(listing.miRentalMinDays ?? 1),
      maxDays: String(listing.miRentalMaxDays ?? 30),
      cancellationHours: String(listing.miRentalCancellationWindowHours ?? 24),
      version: listing.miRentalTermsVersion ?? '',
      summary: listing.miRentalTermsSummary ?? '',
      active: Boolean(listing.miRentalTermsVersion),
    });
    updateRentalTermsMutation.reset();
  };

  const rentalAmounts = {
    dailyRate: rentalPriceField(rentalTermsForm.dailyRate, true),
    weeklyRate: rentalPriceField(rentalTermsForm.weeklyRate, true, true),
    deposit: rentalPriceField(rentalTermsForm.deposit, false),
    lateFee: rentalPriceField(rentalTermsForm.lateFee, false),
  };
  const rentalTermsFormInvalid = Object.values(rentalAmounts).some((field) => field.error)
    || [rentalTermsForm.minDays, rentalTermsForm.maxDays, rentalTermsForm.cancellationHours]
      .some((value) => !/^\d+$/.test(value.trim()) || !Number.isSafeInteger(Number(value)))
    || Number(rentalTermsForm.minDays) < 1
    || Number(rentalTermsForm.maxDays) < Number(rentalTermsForm.minDays)
    || Number(rentalTermsForm.maxDays) > 366
    || Number(rentalTermsForm.cancellationHours) > 8760
    || !rentalTermsForm.version.trim() || rentalTermsForm.version.trim().length > 80
    || !rentalTermsForm.summary.trim() || rentalTermsForm.summary.trim().length > 1000;

  const rentalAmountInput = (key: keyof typeof rentalAmounts, label: string) => (
    <Grid item xs={12} sm={6}>
      <TextField
        label={label}
        value={rentalTermsForm[key]}
        onChange={(event) => setRentalTermsForm((current) => ({ ...current, [key]: event.target.value }))}
        disabled={updateRentalTermsMutation.isPending}
        inputProps={{ inputMode: 'decimal', maxLength: 32 }}
        error={Boolean(rentalAmounts[key].error)}
        helperText={rentalAmounts[key].error ?? 'USD. Usa punto o coma; hasta dos decimales.'}
        fullWidth
      />
    </Grid>
  );

  const handleRestoreCart = () => {
    if (!savedCartMeta?.cartId) return;
    setCartId(savedCartMeta.cartId);
    void qc.invalidateQueries({ queryKey: ['marketplace-cart', savedCartMeta.cartId] });
    setToast('Carrito restaurado');
  };

  const handleRestoreBuyer = () => {
    if (!savedBuyerSnapshot) return;
    setBuyerName(savedBuyerSnapshot.name ?? '');
    setBuyerEmail(savedBuyerSnapshot.email ?? '');
    setBuyerPhone(savedBuyerSnapshot.phone ?? '');
    setContactPref(savedBuyerSnapshot.pref ?? 'email');
  };

  const handleClearBuyer = () => {
    setBuyerName('');
    setBuyerEmail('');
    setBuyerPhone('');
    setContactPref('email');
    if (typeof window !== 'undefined') {
      clearSessionPersonalData(BUYER_INFO_KEY);
    }
    setSavedBuyerSnapshot(null);
  };

  const getStatusChipProps = (status?: string | null) => {
    if (!status) return null;
    const lower = status.toLowerCase();
    if (lower.includes('stock')) return { color: 'success' as const, icon: <CheckCircleIcon />, label: 'En stock' };
    if (lower.includes('reserva') || lower.includes('reservado')) return { color: 'warning' as const, icon: <InventoryIcon />, label: 'Reservado' };
    if (lower.includes('mantenimiento')) return { color: 'warning' as const, icon: <WarningAmberIcon />, label: 'Mantenimiento' };
    return { color: 'default' as const, icon: undefined, label: status };
  };
  const isListingAvailable = (status?: string | null) => {
    if (!status) return true;
    const lower = status.toLowerCase();
    return lower.includes('stock') || lower.includes('disponible');
  };
  const formatTokenAmount = (usdCents: number, usdPerToken: number | null) => {
    if (!usdPerToken || usdPerToken <= 0) return null;
    const amount = (usdCents / 100) / usdPerToken;
    if (!Number.isFinite(amount)) return null;
    return amount.toFixed(4);
  };
  const orderSummary = useMemo(() => {
    if (!lastOrder) return null;
    const summaryLines = lastOrder.moItems
      .map((item) => `${item.moiQuantity} × ${item.moiTitle || 'Ítem'} — ${item.moiSubtotalDisplay}`)
      .join('\n');
    const orderText = `Pedido ${lastOrder.moOrderId}\nTotal: ${lastOrder.moTotalDisplay}\nEstado: ${lastOrder.moStatus}\n${summaryLines}`;
    const statusMeta = getOrderStatusMeta(lastOrder.moStatus);
    const history = lastOrder.moStatusHistory ?? [];
    const lastHistoryEntry = history.length > 0 ? history[history.length - 1] : null;
    const lastUpdatedAt = lastOrder.moUpdatedAt ?? (lastHistoryEntry ? lastHistoryEntry[1] : null);
    return (
      <Card variant="outlined">
        <CardHeader title="Pedido creado" subheader={`Total: ${lastOrder.moTotalDisplay}`} />
        <CardContent>
          <Stack spacing={1}>
            {lastOrder.moItems.map((item) => (
              <Stack
                key={item.moiListingId}
                direction="row"
                justifyContent="space-between"
                alignItems="center"
              >
                <Typography variant="body2">
                  {item.moiQuantity} × {item.moiTitle || 'Ítem'}
                </Typography>
                <Typography variant="body2" fontWeight={700}>
                  {item.moiSubtotalDisplay}
                </Typography>
              </Stack>
            ))}
            <Stack direction="row" spacing={1} alignItems="center">
              <Chip label={statusMeta.label} color={statusMeta.color} size="small" />
              <Typography variant="body2" color="text.secondary">
                {statusMeta.desc || lastOrder.moStatus}
              </Typography>
            </Stack>
            {lastOrder.moPaymentProvider === 'bank_transfer' && lastOrder.moCheckoutStatus !== 'paid' && (
              <Alert severity="warning" variant="outlined">
                El pedido existe, pero no está pagado. Abre el seguimiento para enviar la referencia de transferencia; la aprobación requiere revisión independiente.
              </Alert>
            )}
            <Button
              variant="text"
              size="small"
              component="a"
              href={`/marketplace/orden/${lastOrder.moOrderId}`}
              sx={{ alignSelf: 'flex-start', mt: 0.5, px: 0 }}
            >
              Ver seguimiento público
            </Button>
            <Button
              variant="text"
              size="small"
              startIcon={<ContentCopyIcon fontSize="small" />}
              sx={{ alignSelf: 'flex-start', px: 0 }}
              onClick={() => {
                const link = `${window.location.origin}/marketplace/orden/${lastOrder.moOrderId}`;
                if (navigator?.clipboard?.writeText) {
                  navigator.clipboard.writeText(link).then(
                    () => setToast('Enlace de seguimiento copiado'),
                    () => setToast('No pudimos copiar el enlace'),
                  );
                }
              }}
            >
              Copiar enlace
            </Button>
            {lastOrder.moPaymentProvider && (
              <Typography variant="caption" color="text.secondary">
                Pago: {lastOrder.moPaymentProvider?.toUpperCase()} {lastOrder.moPaypalOrderId ? ` · ${lastOrder.moPaypalOrderId}` : ''}
              </Typography>
            )}
            {lastOrder.moPaidAt && (
              <Typography variant="caption" color="text.secondary">
                Pagado el {new Date(lastOrder.moPaidAt).toLocaleString()}
              </Typography>
            )}
            {history.length > 0 && (
              <Stack spacing={0.5}>
                <Typography variant="caption" color="text.secondary">
                  Historial de estado
                </Typography>
                {history.map(([st, ts]) => (
                  <Typography key={`${st}-${ts}`} variant="caption" color="text.secondary">
                    {new Date(ts).toLocaleString()} — {st}
                  </Typography>
                ))}
              </Stack>
            )}
            {lastUpdatedAt && (
              <Typography variant="caption" color="text.secondary">
                Última actualización: {new Date(lastUpdatedAt).toLocaleString()}
              </Typography>
            )}
            <Button
              size="small"
              variant="outlined"
              onClick={() => {
                void navigator.clipboard.writeText(lastOrder.moOrderId).then(
                  () => setCopyToast('ID de pedido copiado'),
                  () => setCopyToast('No se pudo copiar el ID'),
                );
              }}
              sx={{ alignSelf: 'flex-start', mt: 1 }}
            >
              Copiar ID: {lastOrder.moOrderId}
            </Button>
            <Button
              size="small"
              variant="text"
              onClick={() => {
                const blob = new Blob([orderText], { type: 'text/plain' });
                const url = URL.createObjectURL(blob);
                const a = document.createElement('a');
                a.href = url;
                a.download = `pedido-${lastOrder.moOrderId}.txt`;
                a.click();
                URL.revokeObjectURL(url);
                setCopyToast('Resumen descargado');
              }}
            >
              Descargar resumen
            </Button>
            <Button
              size="small"
              variant="outlined"
              onClick={() => {
                void navigator.clipboard.writeText(orderText).then(
                  () => setCopyToast('Resumen copiado'),
                  () => setCopyToast('No se pudo copiar el resumen'),
                );
              }}
            >
              Copiar resumen
            </Button>
          </Stack>
        </CardContent>
      </Card>
    );
  }, [lastOrder, setToast]);

  const renderCartPanel = (variant: 'column' | 'drawer') => (
    <Card
      variant="outlined"
      {...(variant === 'column'
        ? { id: CART_HASH, sx: { scrollMarginTop: 96 } }
        : { sx: { border: 0, borderRadius: 0, bgcolor: 'transparent' } })}
    >
      <CardHeader
        title="Carrito"
        titleTypographyProps={{
          component: 'h2',
          variant: 'h6',
          ...(variant === 'drawer' ? { id: 'marketplace-cart-drawer-title' } : {}),
        }}
        subheader={
          cartReadPaused
            ? 'Esperando conexión'
            : cartQuery.isError
              ? 'Carrito pendiente de confirmar'
              : cartReadPending
                ? 'Cargando carrito…'
                : hasCartItems
                  ? `${cartItems.length} productos · ${cartItemCount} en total`
                  : 'Sin productos aún'
        }
        action={
          variant === 'drawer' ? (
            <IconButton aria-label="Cerrar carrito" onClick={closeCartDrawer} sx={{ minWidth: 44, minHeight: 44 }}>
              <CloseIcon />
            </IconButton>
          ) : (
            <ShoppingCartIcon aria-hidden />
          )
        }
      />
      <CardContent>
        {(cartReadPending || cartReadPaused) && (
          <Stack spacing={1} alignItems="center" role="status">
            <CircularProgress size={20} aria-label="Cargando carrito" />
            {cartReadPaused && (
              <Typography variant="body2">Esperando conexión para recuperar tu carrito.</Typography>
            )}
          </Stack>
        )}
        {cartQuery.isError && (
          <Alert
            severity="warning"
            sx={{ mb: 2 }}
            action={(
              <Button
                color="inherit"
                disabled={cartQuery.fetchStatus !== 'idle'}
                onClick={() => void cartQuery.refetch()}
                sx={{ minHeight: 44 }}
              >
                {cartQuery.fetchStatus !== 'idle' ? 'Reintentando…' : 'Reintentar carrito'}
              </Button>
            )}
          >
            No pudimos cargar tu carrito. Reintenta para confirmar los productos y el total.
          </Alert>
        )}
        {!hasCartItems && !cartReadPending && !cartReadPaused && !cartQuery.isError && (
          <Stack spacing={1}>
            <Typography variant="body2" color="text.secondary">
              {variant === 'drawer' ? 'Tu carrito está vacío.' : 'Agrega artículos para continuar al checkout.'}
            </Typography>
            {(savedCartMeta?.count ?? 0) > 0 && savedCartMeta?.cartId && (
              <Button size="small" variant="outlined" onClick={handleRestoreCart}>
                Recuperar carrito guardado ({savedCartMeta.count} productos)
              </Button>
            )}
            {variant === 'drawer' && (
              <Button variant="contained" onClick={browseFromDrawer} sx={{ alignSelf: 'flex-start', minHeight: 44 }}>
                Explorar catálogo
              </Button>
            )}
          </Stack>
        )}
        <Stack spacing={1.5}>
          {cartItems.map((item) => (
            <Box
              key={item.mciListingId}
              sx={{
                border: '1px solid',
                borderColor: 'divider',
                borderRadius: 1.5,
                p: 1.25,
              }}
            >
              <Stack direction="row" justifyContent="space-between" alignItems="center">
                <Box>
                  <Typography fontWeight={700}>{item.mciTitle}</Typography>
                  <Typography variant="caption" color="text.secondary">
                    {item.mciUnitPriceDisplay} · {item.mciCategory}
                  </Typography>
                  {item.mciPurpose === 'rent' && (
                    <Stack spacing={0.25} mt={0.5}>
                      <Typography variant="caption">
                        {item.mciRentalStartDate} → {item.mciRentalEndDate} · {item.mciRentalDurationDays} día(s)
                      </Typography>
                      <Typography variant="caption" color="text.secondary">
                        Renta: {item.mciRentalChargeDisplay} · Depósito reembolsable: {item.mciSecurityDepositDisplay}
                      </Typography>
                    </Stack>
                  )}
                </Box>
                <IconButton
                  aria-label={`Quitar ${item.mciTitle} del carrito`}
                  size="small"
                  onClick={() => handleUpdateQty(item, 0)}
                  disabled={upsertItemMutation.isPending}
                  sx={{ minWidth: 44, minHeight: 44 }}
                >
                  <DeleteIcon fontSize="small" />
                </IconButton>
              </Stack>
              {item.mciPurpose === 'sale' ? (
              <Stack direction="row" spacing={1} alignItems="center" mt={1}>
                <IconButton
                  aria-label="Disminuir cantidad"
                  size="small"
                  sx={{ minWidth: 44, minHeight: 44 }}
                  onClick={() => handleUpdateQty(item, Math.max(0, item.mciQuantity - 1))}
                  disabled={upsertItemMutation.isPending}
                >
                  <RemoveIcon fontSize="small" />
                </IconButton>
                <TextField
                  type="number"
                  size="small"
                  label="Cantidad"
                  value={item.mciQuantity}
                  onChange={(e) =>
                    handleUpdateQty(item, parseCartQuantity(e.target.value ?? '0', item.mciQuantity))
                  }
                  inputProps={{ min: 0, max: 1 }}
                  sx={{ width: 120 }}
                />
                <IconButton
                  aria-label="Incrementar cantidad"
                  size="small"
                  sx={{ minWidth: 44, minHeight: 44 }}
                  onClick={() => handleUpdateQty(item, 1)}
                  disabled={upsertItemMutation.isPending || item.mciQuantity >= 1}
                >
                  <AddIcon fontSize="small" />
                </IconButton>
                <Typography variant="body2" fontWeight={700} sx={{ ml: 'auto' }}>
                  {item.mciSubtotalDisplay}
                </Typography>
              </Stack>
              ) : (
                <Stack direction="row" justifyContent="space-between" alignItems="center" mt={1}>
                  <Chip size="small" label="1 activo con fechas" />
                  <Typography variant="body2" fontWeight={700}>
                    Total retenido al pagar: {item.mciSubtotalDisplay}
                  </Typography>
                </Stack>
              )}
            </Box>
          ))}
          <Stack direction="row" justifyContent="space-between" alignItems="center" mt={1}>
            <Typography variant="subtitle2">Subtotal</Typography>
            <Typography variant="h6" fontWeight={800}>
              {cartSubtotal}
            </Typography>
          </Stack>
          {hasCartItems && (
            <Stack direction="row" spacing={1} useFlexGap sx={{ flexWrap: 'wrap' }}>
              <Button
                variant="text"
                color="inherit"
                size="small"
                onClick={() => {
                  void clearCart();
                }}
                disabled={upsertItemMutation.isPending}
                sx={{ alignSelf: 'flex-start' }}
              >
                Vaciar carrito
              </Button>
              {variant === 'drawer' ? (
                <Button variant="contained" onClick={goToCheckoutFromDrawer} disabled={cartNeedsConfirmation} sx={{ minHeight: 44 }}>
                  Ir al checkout
                </Button>
              ) : (
                <Button
                  variant="outlined"
                  size="small"
                  onClick={() => {
                    openReview();
                  }}
                  disabled={Boolean(checkoutDisabledReason)}
                >
                  Continuar al checkout
                </Button>
              )}
            </Stack>
          )}
          {formatLastSavedTimestamp(savedCartMeta?.updatedAt) && (
            <Typography variant="caption" color="text.secondary">
              {formatLastSavedTimestamp(savedCartMeta?.updatedAt)}
            </Typography>
          )}
        </Stack>
      </CardContent>
    </Card>
  );

  return (
    <Box sx={{ minHeight: '100vh', bgcolor: 'background.default', py: 4, px: { xs: 2, md: 6 } }}>
      <Stack spacing={3} maxWidth="lg" sx={{ mx: 'auto' }}>
        <Stack spacing={1}>
          <Typography variant="h4" fontWeight={800}>
            Tienda de inventario
          </Typography>
          <Typography variant="body2" color="text.secondary">
            1) Elige equipos, 2) Ingresa contacto, 3) Selecciona cómo pagar. Guarda tu carrito y retoma cuando quieras.
          </Typography>
          <Alert
            severity="info"
            action={<Button component={RouterLink} to="/tiendas" size="small">Explorar merch</Button>}
          >
            La merch de artistas usa un catálogo y checkout separados por vendedor. Su disponibilidad depende del piloto.
          </Alert>
          {restorableCartMeta ? (
            <Alert
              severity="info"
              action={
                <Stack direction="row" spacing={1}>
                  <Button size="small" onClick={handleRestoreCart} variant="contained">
                    Recuperar carrito
                  </Button>
                  <Button size="small" onClick={scrollToListings} variant="text" color="inherit">
                    Ver catálogo
                  </Button>
                </Stack>
              }
            >
              Tienes un carrito guardado con {restorableCartMeta.count} productos · actualizado{' '}
              {formatLastSavedTimestamp(restorableCartMeta.updatedAt) ?? 'hace poco'}.
            </Alert>
          ) : null}
        </Stack>

        {listingsQuery.isLoading && (
          <Box display="flex" justifyContent="center">
            <CircularProgress aria-label={t('auditAccessibility.loadingMarketplace')} />
          </Box>
        )}

        {listingsQuery.isError && (
          <Alert
            severity="warning"
            action={
            <Button size="small" onClick={() => void listingsQuery.refetch()}>
                Reintentar
              </Button>
            }
          >
            No pudimos cargar el marketplace en este momento. Intenta recargar o vuelve a intentar en unos minutos.{' '}
            <Button
              size="small"
              component={RouterLink}
              to="/configuracion/estado"
              sx={{ ml: 1 }}
              target="_blank"
              rel="noreferrer"
              color="inherit"
            >
              Reportar problema
            </Button>
          </Alert>
        )}

        {listingsQuery.isError && (
          <Paper variant="outlined" sx={{ p: 3, borderRadius: 2, textAlign: 'center' }}>
            <Typography variant="h6" gutterBottom>
              Catálogo temporalmente no disponible
            </Typography>
            <Typography variant="body2" color="text.secondary">
              Verifica tu conexión o vuelve más tarde. Si el problema persiste, avísanos desde la sección de estado.
            </Typography>
          </Paper>
        )}

        <Grid container spacing={3} id="marketplace-listings" alignItems="stretch">
          <Grid item xs={12} md={8}>
            <Box
              sx={{
                maxHeight: columnScrollHeight,
                overflowY: { md: 'auto' },
                pr: { md: 1 },
              }}
            >
              <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems="center" sx={{ mb: 1 }}>
                <TextField
                  label="Buscar equipo"
                  value={search}
                  onChange={(e) => setSearch(e.target.value)}
                  size="small"
                  fullWidth
              />
              <FormControl size="small" sx={{ minWidth: 160 }}>
                <InputLabel id="marketplace-category-label">Categoría</InputLabel>
                <Select
                  labelId="marketplace-category-label"
                  value={resolvedCategory}
                  label="Categoría"
                  onChange={(event: SelectChangeEvent<string>) => setCategory(event.target.value)}
                >
                  <MenuItem value="all">Todas</MenuItem>
                  {categories.map((cat) => (
                    <MenuItem key={cat} value={cat}>
                      {cat}
                    </MenuItem>
                  ))}
                </Select>
              </FormControl>
              <Stack direction="row" spacing={0.5} alignItems="center" sx={{ flexWrap: 'wrap' }}>
                <Typography variant="caption" color="text.secondary">
                  Modalidad
                </Typography>
                <Chip
                  label="Todo"
                  size="small"
                  variant={purpose === 'all' ? 'filled' : 'outlined'}
                  color={purpose === 'all' ? 'primary' : 'default'}
                  onClick={() => setPurpose('all')}
                />
                <Chip
                  label="Venta"
                  size="small"
                  variant={purpose === 'sale' ? 'filled' : 'outlined'}
                  color={purpose === 'sale' ? 'primary' : 'default'}
                  onClick={() => setPurpose('sale')}
                />
                <Chip
                  label="Renta"
                  size="small"
                  variant={purpose === 'rent' ? 'filled' : 'outlined'}
                  color={purpose === 'rent' ? 'primary' : 'default'}
                  onClick={() => setPurpose('rent')}
                />
              </Stack>
              {conditions.length > 0 && (
                <Stack direction="row" spacing={0.5} alignItems="center" sx={{ flexWrap: 'wrap' }}>
                  <Typography variant="caption" color="text.secondary">
                    Condición
                  </Typography>
                  <Chip
                    label="Todas"
                    size="small"
                    variant={resolvedCondition === 'all' ? 'filled' : 'outlined'}
                    color={resolvedCondition === 'all' ? 'primary' : 'default'}
                    onClick={() => setCondition('all')}
                  />
                  {conditions.map((c) => (
                    <Chip
                      key={c}
                      label={c}
                      size="small"
                      variant={resolvedCondition === c ? 'filled' : 'outlined'}
                      color={resolvedCondition === c ? 'primary' : 'default'}
                      onClick={() => setCondition(c || 'all')}
                    />
                  ))}
                </Stack>
              )}
              <FormControl size="small" sx={{ minWidth: 180, maxWidth: '100%' }}>
                <InputLabel id="marketplace-sort-label">Ordenar por</InputLabel>
                <Select
                  labelId="marketplace-sort-label"
                  sx={{ '& .MuiSelect-select': { whiteSpace: 'normal', overflowWrap: 'anywhere' } }}
                  MenuProps={{ sx: { '& .MuiMenuItem-root': { whiteSpace: 'normal', overflowWrap: 'anywhere' } } }}
                  value={sort}
                  label="Ordenar por"
                  onChange={(event: SelectChangeEvent<'relevance' | 'price-asc' | 'price-desc' | 'title-asc'>) =>
                    setSort(event.target.value as typeof sort)
                  }
                >
                  <MenuItem value="relevance">Relevancia (disponible primero)</MenuItem>
                  <MenuItem value="price-asc">Precio: bajo a alto</MenuItem>
                  <MenuItem value="price-desc">Precio: alto a bajo</MenuItem>
                  <MenuItem value="title-asc">Título A-Z</MenuItem>
                </Select>
              </FormControl>
              <Chip label={`${filteredListings.length} resultados`} size="small" />
              {filtersActiveCount > 0 && (
                <Chip label={`Filtros activos: ${filtersActiveCount}`} size="small" color="primary" variant="outlined" />
              )}
              <Button variant="text" size="small" onClick={resetFilters}>
                Limpiar filtros
              </Button>
              {filtersActiveCount > 0 && (
                <Link
                  component="button"
                  variant="body2"
                  onClick={() => {
                    const url = window.location.href;
                    void navigator.clipboard.writeText(url).then(
                      () => setToast('Enlace de filtros copiado'),
                      () => setToast('No se pudo copiar el enlace'),
                    );
                  }}
                  sx={{ textDecoration: 'none' }}
                >
                  Copiar enlace de filtros
                </Link>
              )}
            </Stack>
            {filtersActiveCount > 0 && (
              <Stack direction="row" spacing={0.5} flexWrap="wrap" sx={{ mb: 1 }}>
                {resolvedCategory !== 'all' && <Chip label={`Categoría: ${resolvedCategory}`} size="small" />}
                {purpose !== 'all' && <Chip label={`Modalidad: ${purpose === 'sale' ? 'Venta' : 'Renta'}`} size="small" />}
                {resolvedCondition !== 'all' && <Chip label={`Condición: ${resolvedCondition}`} size="small" />}
                {sort !== 'relevance' && <Chip label={`Orden: ${sort}`} size="small" />}
                {search.trim() && <Chip label="Búsqueda activa" size="small" />}
              </Stack>
            )}
            <LazyPaginatedList
              items={sortedListings}
              pagination={{
                itemLabel: 'resultados',
                initialRowsPerPage: 12,
                resetKey: [search.trim(), resolvedCategory, resolvedCondition, purpose, sort].join('|'),
              }}
              renderItems={(visibleListings) => (
                <Grid container spacing={2}>
                  {!listingsQuery.isLoading && filteredListings.length === 0 && (
                    <Grid item xs={12}>
                      <Alert
                        severity="info"
                        action={
                          <Button color="inherit" size="small" onClick={resetFilters}>
                            Limpiar filtros
                          </Button>
                        }
                      >
                        No encontramos resultados con estos filtros.
                      </Alert>
                      <Button component={RouterLink} to="/servicios" variant="outlined" sx={{ mt: 1 }}>
                        Explorar servicios de TDF
                      </Button>
                    </Grid>
                  )}
                  {visibleListings.map((item) => (
                    <Grid item xs={12} sm={6} key={item.miListingId}>
                  <Card variant="outlined" sx={{ height: '100%', display: 'flex', flexDirection: 'column' }}>
                    <CardContent sx={{ display: 'flex', flexDirection: 'column', gap: 1.25, flexGrow: 1 }}>
                      <Stack direction="row" justifyContent="space-between" alignItems="center">
                        <Tooltip title={item.miTitle}>
                          <Typography variant="h6" fontWeight={700} noWrap>
                            {item.miTitle}
                          </Typography>
                        </Tooltip>
                        <Chip label={item.miCategory} size="small" />
                      </Stack>
                      <Tooltip title={`${item.miBrand ?? 'Sin marca'} ${item.miModel ?? ''}`}>
                        <Typography variant="body2" color="text.secondary" noWrap>
                          {item.miBrand ?? 'Sin marca'} {item.miModel ?? ''}
                        </Typography>
                      </Tooltip>
                      <Stack direction="row" spacing={1} flexWrap="wrap">
                        {item.miBrand && <Chip size="small" label={item.miBrand} variant="outlined" />}
                        {item.miModel && <Chip size="small" label={item.miModel} variant="outlined" />}
                        <Chip size="small" label={item.miCategory} color="default" variant="outlined" />
                        <Chip
                          size="small"
                          color="primary"
                          label={
                            item.miPurpose === 'rent'
                              ? 'Renta'
                              : item.miPurpose === 'sale'
                                ? 'Venta'
                                : 'Venta y Renta'
                          }
                        />
                      </Stack>
                      <Box
                        sx={{
                          width: '100%',
                          maxHeight: 140,
                          borderRadius: 1.5,
                          border: '1px solid',
                          borderColor: 'divider',
                          overflow: 'hidden',
                          bgcolor: 'rgba(148,163,184,0.08)',
                          display: 'flex',
                          alignItems: 'center',
                          justifyContent: 'center',
                          position: 'relative',
                        }}
                      >
                        {!isListingAvailable(item.miStatus) && (
                          <Chip
                            size="small"
                            color="warning"
                            label={item.miStatus ?? 'No disponible'}
                            sx={{ position: 'absolute', top: 8, left: 8, bgcolor: 'warning.light', fontWeight: 600 }}
                          />
                        )}
                        {(() => {
                          const src = normalizePhotoUrl(item.miPhotoUrl);
                          if (src && !brokenPhotoUrls.has(src)) {
                            return (
                              <Box
                                component="img"
                                src={src}
                                alt={item.miTitle}
                                sx={{ width: '100%', height: '100%', objectFit: 'cover', cursor: 'zoom-in' }}
                                loading="lazy"
                                onError={() => markPhotoUrlBroken(src)}
                                {...imageZoomProps(src, item.miTitle)}
                              />
                            );
                          }
                          return (
                            <Stack spacing={0.75} alignItems="center" py={2.5} px={1.5} textAlign="center">
                              <InventoryIcon sx={{ color: 'text.secondary' }} />
                              <Typography variant="caption" color="text.secondary">
                                Sin foto
                              </Typography>
                              {!canManagePhotos && (
                                <Typography variant="caption" color="text.secondary">
                                  Las fotos las gestiona Operación.
                                </Typography>
                              )}
                              {canManagePhotos && (
                                <Button
                                  size="small"
                                  variant="outlined"
                                  startIcon={<AddPhotoAlternateIcon />}
                                  onClick={() => openPhotoDialog(item)}
                                  disabled={updatePhotoMutation.isPending}
                                >
                                  Agregar foto
                                </Button>
                              )}
                            </Stack>
                          );
                        })()}
                      </Box>
                      <Stack spacing={0.25}>
                        <Typography variant="h5" fontWeight={800}>
                          {item.miPriceDisplay}
                        </Typography>
                        {showTokenRates && (
                          <Typography variant="body2" color="text.secondary">
                            {adaUsdRate
                              ? `≈ ${formatTokenAmount(item.miPriceUsdCents, adaUsdRate) ?? '—'} ADA`
                              : null}
                            {adaUsdRate && sedUsdRate ? ' · ' : null}
                            {sedUsdRate
                              ? `≈ ${formatTokenAmount(item.miPriceUsdCents, sedUsdRate) ?? '—'} SED`
                              : null}
                          </Typography>
                        )}
                      </Stack>
                      {(() => {
                        const props = getStatusChipProps(item.miStatus);
                        return (
                          <Stack direction="row" spacing={1} flexWrap="wrap">
                            <Button
                              size="small"
                              variant="outlined"
                              startIcon={<ContentCopyIcon fontSize="small" />}
                              onClick={() => {
                                const detail = `${item.miTitle} · ${item.miBrand ?? ''} ${item.miModel ?? ''} · ${
                                  item.miPriceDisplay
                                }`;
                                void navigator.clipboard.writeText(detail.trim()).then(
                                  () => setToast('Detalle copiado'),
                                  () => setToast('No se pudo copiar el detalle'),
                                );
                              }}
                            >
                              Copiar detalle
                            </Button>
                            <Button size="small" variant="text" onClick={() => openDetail(item)}>
                              Ver detalles
                            </Button>
                            <Button
                              size="small"
                              variant="outlined"
                              onClick={() => {
                                const link = `${window.location.origin}/marketplace?listing=${item.miListingId}`;
                                void navigator.clipboard.writeText(link).then(
                                  () => setToast('Enlace copiado'),
                                  () => setToast('No se pudo copiar el enlace'),
                                );
                              }}
                            >
                              <ShareIcon fontSize="small" sx={{ mr: 0.5 }} />
                              Copiar enlace
                            </Button>
                            {props && (
                              <Chip
                                size="small"
                                color={props.color}
                                icon={props.icon}
                                label={props.label ?? item.miStatus}
                                sx={{ alignSelf: 'flex-start' }}
                              />
                            )}
                            {item.miCondition && (
                              <Chip size="small" label={`Condición: ${item.miCondition}`} variant="outlined" />
                            )}
                          </Stack>
                        );
                      })()}
                      <Stack direction="row" spacing={1} alignItems="center" sx={{ mt: 'auto' }}>
                        <Tooltip
                          title={
                            item.miPurpose === 'rent' && !item.miRentalTermsVersion
                              ? 'Operaciones todavía no ha aprobado una tarifa y términos activos para esta renta.'
                              : isListingAvailable(item.miStatus)
                                ? ''
                                : `No disponible para agregar (${item.miStatus ?? 'estado desconocido'})`
                          }
                          disableHoverListener={
                            isListingAvailable(item.miStatus)
                              && (item.miPurpose !== 'rent' || Boolean(item.miRentalTermsVersion))
                          }
                        >
                          <span>
                            <Button
                              variant="contained"
                              size="small"
                              startIcon={<ShoppingCartIcon />}
                              onClick={() => {
                                if (item.miPurpose === 'sale' && cartListingIds.has(item.miListingId)) {
                                  openCartDrawer();
                                  return;
                                }
                                handleAdd(item);
                              }}
                              disabled={
                                upsertItemMutation.isPending
                                || !isListingAvailable(item.miStatus)
                                || (item.miPurpose === 'rent' && !item.miRentalTermsVersion)
                              }
                              aria-label={`${addButtonLabel(item)}: ${item.miTitle}`}
                            >
                              {addButtonLabel(item)}
                            </Button>
                            {canManagePhotos && item.miPurpose === 'rent' && (
                              <Button
                                size="small"
                                variant="outlined"
                                onClick={() => openRentalTermsDialog(item)}
                              >
                                Configurar renta
                              </Button>
                            )}
                          </span>
                        </Tooltip>
                      </Stack>
                    </CardContent>
                  </Card>
                    </Grid>
                  ))}
                </Grid>
              )}
            />
            </Box>
          </Grid>

          <Grid item xs={12} md={4}>
            <Box
              sx={{
                maxHeight: columnScrollHeight,
                overflowY: { md: 'auto' },
                pl: { md: 1 },
              }}
            >
              <Stack spacing={2}>
                {showRestoreBanner && savedCartMeta && (
                  <Alert
                    severity="info"
                    action={
                      <Button size="small" onClick={handleRestoreCart}>
                        Recuperar
                      </Button>
                    }
                    onClose={() => setShowRestoreBanner(false)}
                  >
                    Tienes un carrito guardado con {savedCartMeta.count} productos.
                  </Alert>
                )}
                {renderCartPanel('column')}

                {!hasCartItems ? (
                  <Card variant="outlined">
                    <CardHeader title="Checkout" />
                    <CardContent>
                      <Stack spacing={1.25}>
                        <Alert severity="info" variant="outlined">
                          Agrega al menos un producto para continuar al checkout.
                        </Alert>
                        <Button size="small" variant="text" onClick={scrollToListings} sx={{ alignSelf: 'flex-start' }}>
                          Explorar catálogo
                        </Button>
                      </Stack>
                    </CardContent>
                  </Card>
                ) : (
                  <Card variant="outlined" id="marketplace-checkout" tabIndex={-1} sx={{ scrollMarginTop: 96, outline: 'none' }}>
                    <CardHeader title="Checkout" />
                    <CardContent>
                      <Stack spacing={1.5}>
                        <Stack direction="row" spacing={1} alignItems="center">
                          <Chip label="Paso 1: contacto" size="small" color="primary" />
                          <Chip label="Paso 2: pago" size="small" color="secondary" variant="outlined" />
                        </Stack>
                        {!isValidName || !isValidEmail ? (
                          <Alert severity="info" variant="outlined">
                            Completa nombre y correo antes de elegir tarjeta o PayPal. Si prefieres coordinar por WhatsApp, elige
                            “Correo/WhatsApp”.
                          </Alert>
                        ) : null}
                        <Stack direction="row" spacing={1} justifyContent="flex-end">
                          <Button
                            size="small"
                            variant="text"
                            disabled={!savedBuyerSnapshot}
                            onClick={handleRestoreBuyer}
                          >
                            Usar datos guardados
                          </Button>
                          <Button size="small" variant="text" color="inherit" onClick={handleClearBuyer}>
                            Limpiar datos
                          </Button>
                        </Stack>
                        <TextField
                          label="Nombre completo"
                          value={buyerName}
                          onChange={(e) => setBuyerName(e.target.value)}
                          fullWidth
                          error={Boolean(buyerName) && !isValidName}
                          helperText={Boolean(buyerName) && !isValidName ? 'Ingresa tu nombre' : undefined}
                        />
                        <TextField
                          label="Email"
                          value={buyerEmail}
                          onChange={(e) => setBuyerEmail(e.target.value)}
                          type="email"
                          fullWidth
                          error={Boolean(buyerEmail) && !isValidEmail}
                          helperText={Boolean(buyerEmail) && !isValidEmail ? 'Correo no válido' : undefined}
                        />
                        <TextField
                          type="tel"
                          label={isRentalCart ? 'Teléfono para entrega (obligatorio)' : 'Teléfono (opcional)'}
                          value={buyerPhone}
                          onChange={(e) => setBuyerPhone(e.target.value)}
                          fullWidth
                        />
                        {isRentalCart && (
                          <Stack spacing={1.25}>
                            <Alert severity="info" variant="outlined">
                              La renta y el depósito son conceptos separados. Pagar confirma la reserva; no significa que el equipo ya fue entregado ni que el depósito fue reembolsado.
                            </Alert>
                            <FormControl fullWidth size="small">
                              <InputLabel id="marketplace-rental-identity-type-label">Documento</InputLabel>
                              <Select
                                labelId="marketplace-rental-identity-type-label"
                                label="Documento"
                                value={rentalIdentityType}
                                onChange={(event) => setRentalIdentityType(event.target.value as 'cedula' | 'passport' | 'ruc')}
                              >
                                <MenuItem value="cedula">Cédula</MenuItem>
                                <MenuItem value="passport">Pasaporte</MenuItem>
                                <MenuItem value="ruc">RUC</MenuItem>
                              </Select>
                            </FormControl>
                            <TextField
                              label="Número de documento"
                              value={rentalIdentityNumber}
                              onChange={(event) => setRentalIdentityNumber(event.target.value)}
                              inputProps={{ maxLength: 32, autoComplete: 'off' }}
                              error={Boolean(rentalIdentityNumber) && !isValidRentalIdentity}
                              helperText="Lo usamos para validar la entrega. Solo guardamos el tipo de documento y sus últimos cuatro caracteres."
                              fullWidth
                            />
                            <FormControlLabel
                              control={(
                                <Checkbox
                                  checked={rentalTermsAccepted}
                                  onChange={(event) => setRentalTermsAccepted(event.target.checked)}
                                />
                              )}
                              label={`Acepto los términos de renta ${rentalCartItem?.mciRentalStartDate ?? ''}–${rentalCartItem?.mciRentalEndDate ?? ''} y la inspección de salida/retorno.`}
                            />
                          </Stack>
                        )}
                        <Stack spacing={0.5}>
                          <Typography variant="caption" color="text.secondary">
                            Preferencia de contacto
                          </Typography>
                          <Stack direction="row" spacing={1}>
                            <Chip
                              label="Email"
                              color={contactPref === 'email' ? 'primary' : 'default'}
                              size="small"
                              variant={contactPref === 'email' ? 'filled' : 'outlined'}
                              onClick={() => setContactPref('email')}
                            />
                            <Chip
                              label="Teléfono / WhatsApp"
                              color={contactPref === 'phone' ? 'primary' : 'default'}
                              size="small"
                              variant={contactPref === 'phone' ? 'filled' : 'outlined'}
                              onClick={() => setContactPref('phone')}
                            />
                          </Stack>
                          <Typography variant="caption" color="text.secondary">
                            Te contactaremos por {contactPref === 'email' ? 'correo' : 'teléfono/WhatsApp'} en menos de 24 h para coordinar pago y entrega.
                          </Typography>
                          {contactPref === 'phone' && !isValidPhone && (
                            <Typography variant="caption" color="warning.main">
                              Agrega un número de teléfono para coordinar por WhatsApp.
                            </Typography>
                          )}
                        </Stack>
                        <Stack spacing={1}>
                          <Typography variant="caption" color="text.secondary">
                            Elige cómo pagar
                          </Typography>
                          <Stack direction="row" spacing={1} flexWrap="wrap">
                            <Chip
                              label={paymentMethodLabel('contact')}
                              color={paymentMethod === 'contact' ? 'primary' : 'default'}
                              variant={paymentMethod === 'contact' ? 'filled' : 'outlined'}
                              onClick={() => setPaymentMethod('contact')}
                              size="small"
                            />
                            {showStripeOption && (
                              <Chip
                                label={paymentMethodLabel('stripe')}
                                color={paymentMethod === 'stripe' ? 'primary' : 'default'}
                                variant={paymentMethod === 'stripe' ? 'filled' : 'outlined'}
                                onClick={() => setPaymentMethod('stripe')}
                                size="small"
                              />
                            )}
                            {showDatafastOption && (
                              <Chip
                                label={paymentMethodLabel('card')}
                                color={paymentMethod === 'card' ? 'primary' : 'default'}
                                variant={paymentMethod === 'card' ? 'filled' : 'outlined'}
                                onClick={() => setPaymentMethod('card')}
                                size="small"
                              />
                            )}
                            {showPaypalOption && (
                              <Chip
                                label="PayPal"
                                color={paymentMethod === 'paypal' ? 'primary' : 'default'}
                                variant={paymentMethod === 'paypal' ? 'filled' : 'outlined'}
                                onClick={() => setPaymentMethod('paypal')}
                                size="small"
                              />
                            )}
                          </Stack>
                          {(Boolean(stripeError) || Boolean(datafastError) || Boolean(paypalError)) && (
                            <PaymentAlternativesNotice availabilityUnknown={!marketplacePaymentMethodsQuery.isSuccess}
                              methods={[
                                ...(showStripeOption ? ['stripe'] : []),
                                ...(showDatafastOption ? ['datafast'] : []),
                                ...(showPaypalOption && paypalReady ? ['paypal'] : []),
                              ]}
                              failedMethod={stripeError ? 'stripe' : datafastError ? 'datafast' : 'paypal'}
                              blocked
                            />
                          )}
                          {marketplacePaymentMethodsQuery.isError && (
                            <Alert severity="warning" variant="outlined">
                              No pudimos verificar los métodos de pago en línea. Puedes enviar una solicitud sin pago.
                            </Alert>
                          )}
                          {paymentMethod === 'card' && (
                            <Stack direction="row" spacing={0.5} alignItems="center">
                              <CreditCardIcon fontSize="small" color="primary" />
                              <Typography variant="caption" color="text.secondary">
                                Aceptamos Visa, Mastercard, Diners, Discover y Amex.
                              </Typography>
                            </Stack>
                          )}
                          {paymentMethod === 'stripe' && stripeError && (
                            <Alert severity="warning" variant="outlined" onClose={() => setStripeError(null)}>
                              {stripeError}
                            </Alert>
                          )}
                          <Button
                            variant="contained"
                            onClick={openReview}
                            disabled={Boolean(checkoutDisabledReason)}
                          >
                            {continuePaymentLabel(paymentMethod)}
                          </Button>
                          {checkoutDisabledReason && (
                            <Alert severity="info" variant="outlined">
                              {checkoutDisabledReason} Completa los datos de contacto en esta sección.
                            </Alert>
                          )}
                        </Stack>
                        {checkoutMutation.isError && (
                          <Alert severity="error">No pudimos crear el pedido. Revisa tus datos.</Alert>
                        )}
                        {datafastError && (
                          <Alert
                            severity="warning"
                            onClose={() => setDatafastError(null)}
                            action={
                              <Stack direction="row" spacing={1}>
                                <Button
                                  size="small"
                                  variant="contained"
                                  onClick={() => {
                                    setDatafastError(null);
                                    void handleDatafastCheckout();
                                  }}
                                >
                                  Reintentar pago
                                </Button>
                                <Button
                                  size="small"
                                  variant="text"
                                  component="a"
                                  href="mailto:info@tdfrecords.net"
                                >
                                  Necesito ayuda
                                </Button>
                              </Stack>
                            }
                          >
                            {datafastError} · Verifica tu banco o prueba nuevamente.
                          </Alert>
                        )}
                        {paypalError && (
                          <Alert
                            severity="warning"
                            onClose={() => setPaypalError(null)}
                            action={
                              <Stack direction="row" spacing={1}>
                                <Button
                                  size="small"
                                  variant="contained"
                                  onClick={() => {
                                    setPaypalError(null);
                                    handlePaypalCheckout();
                                  }}
                                >
                                  Reintentar PayPal
                                </Button>
                                <Button
                                  size="small"
                                  variant="text"
                                  component="a"
                                  href="mailto:info@tdfrecords.net"
                                >
                                  Necesito ayuda
                                </Button>
                              </Stack>
                            }
                          >
                            {paypalError} · Revisa tu sesión o intenta otra vez.
                          </Alert>
                        )}
                      </Stack>
                    </CardContent>
                  </Card>
                )}

                {orderSummary}
              </Stack>
            </Box>
          </Grid>
        </Grid>
      {hasCartItems && !cartDrawerOpen && (
        // Mobile-only shortcut: the cart column stacks below every listing on
        // small screens, so keep a compact entry point pinned to the bottom.
        // `sticky` (not `fixed`) keeps it in flow: no overlap with the footer
        // and no shift of content above it.
        <Box
          data-testid="marketplace-mobile-cart-bar"
          sx={{
            display: { xs: 'flex', md: 'none' },
            position: 'sticky',
            // Above the global music player when one is playing.
            bottom: BOTTOM_DOCK_OFFSET,
            zIndex: (muiTheme) => muiTheme.zIndex.appBar,
            mx: -2,
            px: 2,
            pt: 1,
            pb: 'calc(8px + env(safe-area-inset-bottom, 0px))',
            bgcolor: 'background.paper',
            borderTop: '1px solid',
            borderColor: 'divider',
          }}
        >
          <Button
            fullWidth
            variant="contained"
            startIcon={<ShoppingCartIcon />}
            onClick={openCartDrawer}
            aria-haspopup="dialog"
            sx={{ minHeight: 48 }}
          >
            {`Ver carrito (${cartItemCount}) · ${cartSubtotal}`}
          </Button>
        </Box>
      )}
      <Drawer
        anchor={isCompactViewport ? 'bottom' : 'right'}
        open={cartDrawerOpen}
        onClose={closeCartDrawer}
        PaperProps={{
          role: 'dialog',
          'aria-labelledby': 'marketplace-cart-drawer-title',
          sx: isCompactViewport
            ? {
                maxHeight: '85vh',
                borderTopLeftRadius: 16,
                borderTopRightRadius: 16,
                pb: 'env(safe-area-inset-bottom, 0px)',
              }
            : { width: 420, maxWidth: '100vw' },
        }}
      >
        <Box data-testid="marketplace-cart-drawer" sx={{ overflowY: 'auto' }}>
          {renderCartPanel('drawer')}
        </Box>
      </Drawer>
      <Snackbar
        open={Boolean(toast)}
        autoHideDuration={toastState?.cartAction ? 6000 : 2200}
        onClose={(_event, reason) => {
          if (reason === 'clickaway') return;
          setToast(null);
        }}
        anchorOrigin={{ vertical: 'bottom', horizontal: 'center' }}
        sx={hasCartItems ? { bottom: { xs: 'calc(80px + env(safe-area-inset-bottom, 0px))', md: 24 } } : undefined}
      >
        <Alert
          severity="success"
          onClose={toastState?.cartAction ? undefined : () => setToast(null)}
          action={toastState?.cartAction ? (
            <Button color="inherit" size="small" onClick={openCartDrawer} sx={{ fontWeight: 700 }}>
              Ver carrito
            </Button>
          ) : undefined}
          sx={{ width: '100%', alignItems: 'center' }}
        >
          {toast}
        </Alert>
      </Snackbar>
      <Snackbar
        open={Boolean(copyToast)}
        autoHideDuration={2000}
        onClose={() => setCopyToast(null)}
        anchorOrigin={{ vertical: 'bottom', horizontal: 'center' }}
      >
        <Alert severity="info" onClose={() => setCopyToast(null)} sx={{ width: '100%' }}>
          {copyToast}
        </Alert>
      </Snackbar>
      <Dialog open={Boolean(photoDialogListing)} onClose={closePhotoDialog} maxWidth="sm" fullWidth>
        <DialogTitle>Gestionar foto</DialogTitle>
        <DialogContent dividers>
          <Stack spacing={2}>
            <Stack spacing={0.25}>
              <Typography variant="h6" fontWeight={700}>
                {photoDialogListing?.miTitle ?? 'Equipo'}
              </Typography>
              <Typography variant="body2" color="text.secondary">
                Sube una imagen y la guardaremos en el host de assets del sistema.
              </Typography>
            </Stack>
            {(() => {
              const src = normalizePhotoUrl(photoDialogListing?.miPhotoUrl);
              if (!src || brokenPhotoUrls.has(src)) return null;
              return (
                <Box
                  component="img"
                  src={src}
                  alt={photoDialogListing?.miTitle ?? 'Foto'}
                  sx={{
                    width: '100%',
                    borderRadius: 1.5,
                    maxHeight: 220,
                    objectFit: 'cover',
                    border: '1px solid',
                    borderColor: 'divider',
                    cursor: 'zoom-in',
                  }}
                  onError={() => markPhotoUrlBroken(src)}
                  {...imageZoomProps(src, photoDialogListing?.miTitle ?? 'Foto')}
                />
              );
            })()}
            <GoogleDriveUploadWidget
              recoveryScope={`inventory-asset:${photoDialogListing?.miAssetId ?? 'new'}`}
              label="Subir imagen"
              helperText="JPG o PNG. Guardaremos la foto en el host de assets."
              onComplete={handlePhotoUploadComplete}
              accept="image/*"
              multiple={false}
              dense
              authMode="assets"
            />
            <Stack direction="row" spacing={1} alignItems="center">
              <Button
                variant="text"
                color="inherit"
                onClick={handlePhotoRemoval}
                disabled={
                  updatePhotoMutation.isPending ||
                  (!photoDialogListing?.miPhotoUrl && !pendingPhotoUrl)
                }
                startIcon={<DeleteIcon fontSize="small" />}
              >
                Quitar foto
              </Button>
              {updatePhotoMutation.isPending && (
                <Stack direction="row" spacing={0.5} alignItems="center">
                  <CircularProgress size={16} />
                  <Typography variant="caption" color="text.secondary">
                    Guardando foto...
                  </Typography>
                </Stack>
              )}
              {pendingPhotoUrl && (
                <Typography variant="caption" color="text.secondary" sx={{ wordBreak: 'break-all' }}>
                  Enlace: {pendingPhotoUrl}
                </Typography>
              )}
            </Stack>
            {photoError && (
              <Alert severity="error" onClose={() => setPhotoError(null)}>
                {photoError}
              </Alert>
            )}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={closePhotoDialog} color="inherit">
            Cerrar
          </Button>
        </DialogActions>
      </Dialog>
      <Dialog
        open={stripeDialogOpen}
        onClose={() => {
          setStripeDialogOpen(false);
          setStripeIntent(null);
          setStripeError(null);
        }}
        maxWidth="xs"
        fullWidth
      >
        <DialogTitle>Pagar con Stripe</DialogTitle>
        <DialogContent dividers>
          <Stack spacing={2}>
            {stripeError && (<>
              <Alert severity="warning" onClose={() => setStripeError(null)}>
                {stripeError}
              </Alert>
              <PaymentAlternativesNotice availabilityUnknown={!marketplacePaymentMethodsQuery.isSuccess} methods={[
                ...(showDatafastOption ? ['datafast'] : []),
                ...(showPaypalOption && paypalReady ? ['paypal'] : []),
              ]} failedMethod="stripe" blocked />
            </>)}
            {stripePromise && stripeElementsOptions && stripeIntent ? (
              <Elements stripe={stripePromise} options={stripeElementsOptions}>
                <MarketplaceStripePaymentForm
                  clientSecret={stripeIntent.spiClientSecret}
                  error={stripeError}
                  orderId={stripeIntent.spiOrderId}
                  totalDisplay={cartSubtotal}
                  onSuccess={handleStripePaymentSuccess}
                  onError={setStripeError}
                />
              </Elements>
            ) : (
              <Alert severity="info" variant="outlined">
                Preparando el pago...
              </Alert>
            )}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button
            onClick={() => {
              setStripeDialogOpen(false);
              setStripeIntent(null);
              setStripeError(null);
            }}
            color="inherit"
          >
            Cerrar
          </Button>
        </DialogActions>
      </Dialog>
      {datafastBuyerPrompt.dialog}
      <Dialog
        open={datafastDialogOpen}
        onClose={() => {
          setDatafastDialogOpen(false);
          setDatafastError(null);
        }}
        maxWidth="xs"
        fullWidth
      >
        <DialogTitle>Pagar con tarjeta</DialogTitle>
        <DialogContent dividers>
          <Stack spacing={1}>
            <Typography variant="body2" color="text.secondary">
              Paga con tarjeta de crédito o débito. Al finalizar serás redirigido para confirmar tu pedido. Si no
              ves el formulario, pulsa “Reintentar” y revisa tu conexión.
            </Typography>
            {datafastError && (<>
              <Alert severity="warning" onClose={() => setDatafastError(null)}>
                {datafastError}
              </Alert>
              <PaymentAlternativesNotice availabilityUnknown={!marketplacePaymentMethodsQuery.isSuccess} methods={showPaypalOption && paypalReady ? ['paypal'] : []} failedMethod="datafast" blocked />
            </>)}
            {datafastCheckout && datafastReturnUrl && (
              <Box ref={datafastFormRef} key={datafastWidgetKey} sx={{ minHeight: 360, '& form': { width: '100%' } }}>
                <form
                  action={datafastReturnUrl}
                  className="paymentWidgets"
                  data-brands="VISA MASTER DINERS AMEX DISCOVER"
                ></form>
              </Box>
            )}
            {datafastCheckout && (
              <Alert severity="info" variant="outlined">
                {cartItems.length} artículo(s) · Total: {cartSubtotal}
              </Alert>
            )}
            {!datafastCheckout && (
              <Alert severity="info" variant="outlined">
                Preparando el pago…
              </Alert>
            )}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button
            onClick={() => {
              setDatafastError(null);
              setDatafastWidgetKey((k) => k + 1);
            }}
          >
            Reintentar
          </Button>
          <Button
            onClick={() => {
              setDatafastDialogOpen(false);
            }}
            color="inherit"
          >
            Cerrar
          </Button>
        </DialogActions>
      </Dialog>
      <Dialog
        open={Boolean(rentalTermsDialogListing)}
        onClose={() => setRentalTermsDialogListing(null)}
        maxWidth="md"
        fullWidth
      >
        <DialogTitle>Tarifa y términos de renta</DialogTitle>
        <DialogContent dividers>
          <Stack spacing={1.5}>
            <Alert severity="warning" variant="outlined">
              Activar esta versión la publica para nuevos checkouts. Las órdenes existentes conservan sus fechas, importes y versión aceptada.
            </Alert>
            <Grid container spacing={1.5}>
              {rentalAmountInput('dailyRate', 'Tarifa diaria (USD)')}
              {rentalAmountInput('weeklyRate', 'Tarifa semanal (USD, opcional)')}
              {rentalAmountInput('deposit', 'Depósito reembolsable (USD)')}
              {rentalAmountInput('lateFee', 'Cargo tardío (USD)')}
              {([
                ['Días mínimos', 'minDays'],
                ['Días máximos', 'maxDays'],
                ['Ventana de cancelación (horas)', 'cancellationHours'],
              ] as const).map(([label, key]) => (
                <Grid item xs={12} sm={6} key={key}>
                  <TextField
                    label={label}
                    type="number"
                    value={rentalTermsForm[key as keyof typeof rentalTermsForm]}
                    onChange={(event) => setRentalTermsForm((current) => ({ ...current, [key]: event.target.value }))}
                    inputProps={{ min: key === 'minDays' || key === 'maxDays' ? 1 : 0, step: 1 }}
                    fullWidth
                  />
                </Grid>
              ))}
            </Grid>
            <TextField
              label="Versión de términos"
              value={rentalTermsForm.version}
              onChange={(event) => setRentalTermsForm((current) => ({ ...current, version: event.target.value }))}
              inputProps={{ maxLength: 80 }}
              helperText="Incrementa la versión cuando cambies tarifas, depósito, límites o políticas comerciales."
              fullWidth
            />
            <TextField
              label="Resumen mostrado al cliente"
              value={rentalTermsForm.summary}
              onChange={(event) => setRentalTermsForm((current) => ({ ...current, summary: event.target.value }))}
              inputProps={{ maxLength: 1000 }}
              multiline
              minRows={3}
              fullWidth
            />
            <FormControlLabel
              control={(
                <Checkbox
                  checked={rentalTermsForm.active}
                  onChange={(event) => setRentalTermsForm((current) => ({ ...current, active: event.target.checked }))}
                />
              )}
              label="Versión activa y aprobada para checkout público"
            />
            {updateRentalTermsMutation.isError && (
              <Alert severity="error">
                {updateRentalTermsMutation.error ? friendlyErrorMessage(updateRentalTermsMutation.error, 'No se pudieron guardar los términos.') : 'No se pudieron guardar los términos.'}
              </Alert>
            )}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setRentalTermsDialogListing(null)} color="inherit">Cancelar</Button>
          <Button
            variant="contained"
            disabled={rentalTermsFormInvalid || updateRentalTermsMutation.isPending}
            onClick={() => updateRentalTermsMutation.mutate()}
          >
            {updateRentalTermsMutation.isPending ? 'Guardando…' : 'Guardar versión'}
          </Button>
        </DialogActions>
      </Dialog>
      <Dialog
        open={Boolean(rentalDialogListing)}
        onClose={() => setRentalDialogListing(null)}
        maxWidth="sm"
        fullWidth
      >
        <DialogTitle>Elige las fechas de renta</DialogTitle>
        <DialogContent dividers>
          {rentalDialogListing && (
            <Stack spacing={1.5}>
              <Typography variant="subtitle1" fontWeight={700}>
                {rentalDialogListing.miTitle}
              </Typography>
              <Alert severity="info" variant="outlined">
                Confirmaremos el precio y reservaremos el equipo al continuar. Esta selección todavía no es un pago ni una entrega.
              </Alert>
              <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1.5}>
                <TextField
                  type="date"
                  label="Inicio"
                  value={rentalStartDate}
                  onChange={(event) => setRentalStartDate(event.target.value)}
                  inputProps={{ min: todayIso }}
                  InputLabelProps={{ shrink: true }}
                  fullWidth
                />
                <TextField
                  type="date"
                  label="Devolución"
                  value={rentalEndDate}
                  onChange={(event) => setRentalEndDate(event.target.value)}
                  inputProps={{ min: rentalStartDate || todayIso }}
                  InputLabelProps={{ shrink: true }}
                  fullWidth
                />
              </Stack>
              {rentalDateError && (rentalStartDate || rentalEndDate) && (
                <Alert severity="warning">{rentalDateError}</Alert>
              )}
              <Stack spacing={0.5}>
                <Typography variant="body2">
                  Tarifa diaria vigente: {rentalDialogListing.miPriceDisplay}
                </Typography>
                {rentalDialogListing.miRentalWeeklyPriceDisplay && (
                  <Typography variant="body2">
                    Tarifa semanal: {rentalDialogListing.miRentalWeeklyPriceDisplay}
                  </Typography>
                )}
                <Typography variant="body2">
                  Depósito reembolsable: {rentalDialogListing.miRentalSecurityDepositDisplay ?? 'USD 0,00'}
                </Typography>
                <Typography variant="caption" color="text.secondary">
                  Plazo permitido: {rentalDialogListing.miRentalMinDays ?? 1}–{rentalDialogListing.miRentalMaxDays ?? 366} días · zona horaria {rentalDialogListing.miRentalTimezone ?? 'America/Guayaquil'}
                </Typography>
                {rentalDialogListing.miRentalTermsSummary ? (
                  <LegalDisclosure
                    dense
                    id="rental-terms"
                    title="Términos de renta"
                    summary={rentalDialogListing.miRentalTermsVersion ? `Versión ${rentalDialogListing.miRentalTermsVersion}` : undefined}
                  >
                    <MarkdownText variant="body2">
                      {rentalDialogListing.miRentalTermsSummary}
                    </MarkdownText>
                  </LegalDisclosure>
                ) : rentalDialogListing.miRentalTermsVersion && (
                  <Typography variant="caption" color="text.secondary">
                    Términos {rentalDialogListing.miRentalTermsVersion}
                  </Typography>
                )}
              </Stack>
            </Stack>
          )}
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setRentalDialogListing(null)} color="inherit">
            Cancelar
          </Button>
          <Button
            variant="contained"
            onClick={confirmRentalDates}
            disabled={Boolean(rentalDateError) || upsertItemMutation.isPending}
          >
            {upsertItemMutation.isPending ? 'Verificando disponibilidad…' : 'Agregar renta'}
          </Button>
        </DialogActions>
      </Dialog>
      <Dialog open={reviewOpen} onClose={closeReview} maxWidth="sm" fullWidth>
        <DialogTitle>Revisa tu pedido</DialogTitle>
        <DialogContent dividers>
          <Stack spacing={1.5}>
            <Typography variant="subtitle1" fontWeight={700}>
              Total: {cartSubtotal}
            </Typography>
            <Typography variant="body2" color="text.secondary">
              Contacto: {buyerName || '—'} · {buyerEmail || '—'}
            </Typography>
            <Stack spacing={0.5}>
              {cartItems.map((item) => (
                <Box key={item.mciListingId}>
                  <Typography variant="body2">
                    {item.mciQuantity} × {item.mciTitle} — {item.mciSubtotalDisplay}
                  </Typography>
                  {item.mciPurpose === 'rent' && (
                    <Typography variant="caption" color="text.secondary">
                      {item.mciRentalStartDate} → {item.mciRentalEndDate}; renta {item.mciRentalChargeDisplay}; depósito reembolsable {item.mciSecurityDepositDisplay}
                    </Typography>
                  )}
                </Box>
              ))}
            </Stack>
            {isRentalCart && (
              <Alert severity="info" variant="outlined">
                Aceptaste los términos versionados. El pago confirmado reserva el activo; la entrega, inspección, deducción y devolución del depósito se registran por separado.
              </Alert>
            )}
            <Typography variant="body2" color="text.secondary">
              Método de pago: {paymentMethodLabel(paymentMethod)}
            </Typography>
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={closeReview} color="inherit">
            Volver
          </Button>
          <Button
            variant="contained"
            onClick={() => {
              closeReview();
              handleContinueCheckout();
            }}
            disabled={
              checkoutMutation.isPending ||
              stripePaymentIntentMutation.isPending ||
              datafastCheckoutMutation.isPending ||
              createPaypalOrderMutation.isPending ||
              capturePaypalMutation.isPending ||
              (paymentMethod === 'stripe' && !showStripeOption) ||
              (paymentMethod === 'paypal' && (!paypalClientId || !paypalReady)) ||
              Boolean(checkoutDisabledReason)
            }
          >
            {paymentMethod === 'stripe'
              ? stripePaymentIntentMutation.isPending
                ? 'Abriendo Stripe...'
                : 'Pagar con Stripe'
              : paymentMethod === 'paypal'
                ? capturePaypalMutation.isPending
                  ? 'Confirmando PayPal…'
                  : createPaypalOrderMutation.isPending
                    ? 'Abriendo PayPal…'
                    : 'Pagar con PayPal'
                : paymentMethod === 'card'
                  ? datafastCheckoutMutation.isPending
                    ? 'Abriendo pago con tarjeta…'
                    : 'Pagar con tarjeta'
                  : checkoutMutation.isPending
                    ? 'Enviando pedido…'
                    : 'Confirmar pedido'}
          </Button>
        </DialogActions>
      </Dialog>
      <Dialog
        open={paypalDialogOpen}
        onClose={() => {
          setPaypalDialogOpen(false);
          setPaypalOrder(null);
        }}
        maxWidth="xs"
        fullWidth
      >
        <DialogTitle>Pagar con PayPal</DialogTitle>
        <DialogContent dividers>
          <Stack spacing={1}>
            <Typography variant="body2" color="text.secondary">
              Confirma tu pago de {cartSubtotal}. Se procesará con PayPal de forma segura.
            </Typography>
            {!paypalReady && <Alert severity="info">Cargando PayPal...</Alert>}
            {paypalError && <>
              <Alert severity="warning">{paypalError}</Alert>
              <PaymentAlternativesNotice availabilityUnknown={!marketplacePaymentMethodsQuery.isSuccess} methods={showDatafastOption ? ['datafast'] : []} failedMethod="paypal" blocked />
            </>}
            <Box id="paypal-button-container" sx={{ mt: 1 }} />
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button
            onClick={() => {
              setPaypalDialogOpen(false);
              setPaypalOrder(null);
            }}
            color="inherit"
          >
            Cerrar
          </Button>
        </DialogActions>
      </Dialog>
      <Dialog open={detailOpen && Boolean(selectedListing)} onClose={closeDetail} maxWidth="sm" fullWidth>
        <DialogTitle>Detalle del equipo</DialogTitle>
        <DialogContent dividers>
          {selectedListing && (
            <Stack spacing={1.5}>
              <Stack direction="row" spacing={1} alignItems="center" justifyContent="space-between">
                <Typography variant="h6" fontWeight={700}>
                  {selectedListing.miTitle}
                </Typography>
                <Chip size="small" label={selectedListing.miCategory} />
              </Stack>
              <Typography variant="body2" color="text.secondary">
                {selectedListing.miBrand ?? 'Sin marca'} {selectedListing.miModel ?? ''}
              </Typography>
              {(() => {
                const src = normalizePhotoUrl(selectedListing.miPhotoUrl);
                if (!src || brokenPhotoUrls.has(src)) {
                  return (
                    <Stack spacing={0.75} alignItems="center" py={3} px={2} textAlign="center">
                      <InventoryIcon sx={{ color: 'text.secondary' }} />
                      <Typography variant="caption" color="text.secondary">
                        Sin foto
                      </Typography>
                    </Stack>
                  );
                }
                return (
                  <Box
                    component="img"
                    src={src}
                    alt={selectedListing.miTitle}
                    sx={{ width: '100%', borderRadius: 2, objectFit: 'cover', maxHeight: 260, cursor: 'zoom-in' }}
                    onError={() => markPhotoUrlBroken(src)}
                    {...imageZoomProps(src, selectedListing.miTitle)}
                  />
                );
              })()}
              <Stack direction="row" spacing={1} flexWrap="wrap">
                <Chip size="small" label={selectedListing.miPurpose === 'rent' ? 'Renta' : 'Venta'} />
                {selectedListing.miCondition && <Chip size="small" label={`Condición: ${selectedListing.miCondition}`} />}
                {selectedListing.miStatus && <Chip size="small" label={selectedListing.miStatus} />}
              </Stack>
              <Stack spacing={0.25}>
                <Typography variant="h5" fontWeight={800}>
                  {selectedListing.miPriceDisplay}
                </Typography>
                {selectedListing.miPurpose === 'rent' && (
                  <Typography variant="caption" color="text.secondary">
                    por día · depósito reembolsable {selectedListing.miRentalSecurityDepositDisplay ?? 'USD 0,00'} · términos {selectedListing.miRentalTermsVersion ?? 'pendientes'}
                  </Typography>
                )}
              </Stack>
              <Stack direction="row" spacing={1}>
                <Button
                  variant="contained"
                  size="small"
                  startIcon={<ShoppingCartIcon />}
                  onClick={() => {
                    const alreadyInCart = selectedListing.miPurpose === 'sale'
                      && cartListingIds.has(selectedListing.miListingId);
                    closeDetail();
                    if (alreadyInCart) {
                      openCartDrawer();
                      return;
                    }
                    handleAdd(selectedListing);
                  }}
                  disabled={
                    upsertItemMutation.isPending
                    || !isListingAvailable(selectedListing.miStatus)
                    || (selectedListing.miPurpose === 'rent' && !selectedListing.miRentalTermsVersion)
                  }
                >
                  {addButtonLabel(selectedListing)}
                </Button>
                {canManagePhotos && selectedListing.miPurpose === 'rent' && (
                  <Button size="small" variant="outlined" onClick={() => openRentalTermsDialog(selectedListing)}>
                    Configurar renta
                  </Button>
                )}
                <Button
                  size="small"
                  variant="outlined"
                  onClick={() => {
                    const detail = `${selectedListing.miTitle} · ${selectedListing.miBrand ?? ''} ${selectedListing.miModel ?? ''} · ${
                      selectedListing.miPriceDisplay
                    }`;
                    void navigator.clipboard.writeText(detail.trim()).then(
                      () => setToast('Detalle copiado'),
                      () => setToast('No se pudo copiar el detalle'),
                    );
                  }}
                >
                  Copiar detalle
                </Button>
              </Stack>
              <ExperienceReviews
                targetKind="marketplace_listing"
                targetId={selectedListing.miListingId}
                title="Reseñas verificadas"
              />
            </Stack>
          )}
        </DialogContent>
        <DialogActions>
          <Button onClick={closeDetail} color="inherit">
            Cerrar
          </Button>
        </DialogActions>
      </Dialog>
      <Dialog
        open={Boolean(imagePreview)}
        onClose={closeImagePreview}
        maxWidth={false}
        aria-label={imagePreview ? `Foto ampliada: ${imagePreview.alt}` : 'Foto ampliada'}
        PaperProps={{ sx: { bgcolor: 'transparent', boxShadow: 'none', m: 0 } }}
        BackdropProps={{ sx: { bgcolor: 'rgba(0,0,0,0.85)' } }}
      >
        {imagePreview && (
          <Box sx={{ position: 'relative', p: { xs: 1, sm: 2 } }}>
            <IconButton
              aria-label="Cerrar"
              onClick={closeImagePreview}
              sx={{ position: 'absolute', top: 8, right: 8, color: 'common.white', bgcolor: 'rgba(0,0,0,0.35)' }}
            >
              <CloseIcon />
            </IconButton>
            <Box
              component="img"
              src={imagePreview.src}
              alt={imagePreview.alt}
              sx={{
                maxWidth: '92vw',
                maxHeight: '92vh',
                objectFit: 'contain',
                borderRadius: 2,
                display: 'block',
              }}
            />
          </Box>
        )}
      </Dialog>
    </Stack>
  </Box>
);
}
