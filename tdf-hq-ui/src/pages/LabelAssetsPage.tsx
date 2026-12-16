import MarkdownText from '../components/MarkdownText';
import { resolveApiBase } from '../config/apiBase';
import { useMemo, useRef, useState, type MouseEvent } from 'react';
import {
  Alert,
  Autocomplete,
  Box,
  Button,
  Card,
  CardContent,
  Chip,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  IconButton,
  InputAdornment,
  Menu,
  MenuItem,
  Stack,
  Table,
  TableContainer,
  TableBody,
  TableCell,
  TableHead,
  TableRow,
  TextField,
  Tooltip,
  Typography,
} from '@mui/material';
import AddIcon from '@mui/icons-material/Add';
import DeleteIcon from '@mui/icons-material/Delete';
import EditIcon from '@mui/icons-material/Edit';
import { useDocumentTitle } from '../hooks/useDocumentTitle';
import ExitToAppIcon from '@mui/icons-material/ExitToApp';
import HowToRegIcon from '@mui/icons-material/HowToReg';
import QrCodeIcon from '@mui/icons-material/QrCode';
import RefreshIcon from '@mui/icons-material/Refresh';
import SearchIcon from '@mui/icons-material/Search';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Link as RouterLink } from 'react-router-dom';
import type { AssetCheckoutDTO, AssetDTO, AssetUpdate, DropdownOptionDTO, PageResponse, RoomDTO } from '../api/types';
import { Admin } from '../api/admin';
import { Inventory, type AssetCheckinRequest, type AssetCheckoutRequest, type AssetQrDTO } from '../api/inventory';
import { Rooms } from '../api/rooms';
import { CheckoutDialog, CheckinDialog } from '../components/AssetDialogs';
import ConfirmDialog from '../components/ConfirmDialog';
import GoogleDriveUploadWidget from '../components/GoogleDriveUploadWidget';
import LazyPaginatedList from '../components/LazyPaginatedList';
import { buildInventoryScanUrl } from '../config/appConfig';
import { buildPublicContentUrl } from '../services/googleDrive';
import { useToast } from '../contexts/ToastContext';
import { useSession } from '../session/SessionContext';
import { buildAccessibleModuleSet } from '../utils/accessControl';
import { friendlyErrorMessage } from '../api/errorMessage';

interface AssetFormState {
  name: string;
  category: string;
  status: string;
  locationId: string;
  photoUrl: string;
  notes: string;
}

type AssetsPayload = PageResponse<AssetDTO> | { items: AssetDTO[] } | AssetDTO[];

function normalizeAssets(payload: AssetsPayload): AssetDTO[] {
  if (Array.isArray(payload)) return payload;
  return payload.items ?? [];
}

const API_BASE = resolveApiBase();
const ASSET_CATEGORY_KEY = 'asset-category';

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
  if (path.startsWith('assets/serve/') || path.startsWith('assets/inventory/')) {
    return `${base}/${path}`;
  }
  const assetsBase = `${base}/assets/serve`;
  return `${assetsBase}/${path}`;
};

function buildEmptyForm(): AssetFormState {
  return {
    name: '',
    category: '',
    status: 'Active',
    locationId: '',
    photoUrl: '',
    notes: '',
  };
}

function formFromAsset(asset: AssetDTO): AssetFormState {
  return {
    name: asset.name,
    category: asset.category,
    status: asset.status ?? 'Active',
    locationId: asset.location ?? '',
    photoUrl: asset.photoUrl ?? '',
    notes: '',
  };
}

const getAssetLocationLabels = (asset: AssetDTO, roomMap: Map<string, RoomDTO>) => {
  if (!asset.location) {
    return {
      table: '—',
      summary: 'Sin sala asignada',
    };
  }
  const room = roomMap.get(asset.location);
  const label = room?.rName ?? asset.location;
  return {
    table: label,
    summary: label,
  };
};

const STATUS_OPTIONS = [
  { value: 'all', label: 'Todos' },
  { value: 'Active', label: 'Activos' },
  { value: 'Booked', label: 'Prestados' },
  { value: 'OutForMaintenance', label: 'Mantenimiento' },
  { value: 'Retired', label: 'Retirados' },
];
const SECONDARY_ASSET_ACTIONS_LABEL = 'QR, historial y mas';
const SINGLE_ASSET_SETUP_GUIDANCE =
  `Solo hay un asset por ahora. Usa prestamo/devolucion cuando este disponible o ${SECONDARY_ASSET_ACTIONS_LABEL} desde esta fila. Cuando el catalogo crezca, aqui apareceran buscador y filtros.`;
const MULTI_ASSET_ACTIONS_GUIDANCE =
  `Usa el boton de prestamo o devolucion cuando este disponible para registrar movimientos rapidos. ${SECONDARY_ASSET_ACTIONS_LABEL} concentra editar, ver QR, historial y eliminar en una sola entrada por fila.`;

function getAssetMovementState(status: string) {
  const normalizedStatus = status.trim().toLowerCase();

  return {
    canCheckout: normalizedStatus === 'active',
    canCheckin: normalizedStatus === 'booked',
  };
}

export default function LabelAssetsPage() {
  useDocumentTitle('Label / Activos');
  const qc = useQueryClient();
  const { session } = useSession();
  const { showUndo } = useToast();
  const deletedAssetRef = useRef<AssetDTO | null>(null);
  const modules = useMemo(
    () => buildAccessibleModuleSet(session?.roles, session?.modules),
    [session?.modules, session?.roles],
  );
  const canManageCategories = modules.has('admin');
  const assetsQuery = useQuery({
    queryKey: ['assets', 'all'],
    queryFn: async () => {
      const assets: AssetDTO[] = [];
      for (let page = 1; ; page += 1) {
        const response = await Inventory.list({ page, pageSize: 100 });
        const items = normalizeAssets(response);
        assets.push(...items);
        if (Array.isArray(response) || !('total' in response)
            || assets.length >= response.total || items.length === 0) return assets;
      }
    },
  });
  const roomsQuery = useQuery({
    queryKey: ['rooms'],
    queryFn: () => Rooms.list(),
  });
  const dropdownsQuery = useQuery({
    queryKey: ['dropdowns', ASSET_CATEGORY_KEY],
    queryFn: () => Admin.listDropdowns(ASSET_CATEGORY_KEY, true),
    enabled: canManageCategories,
    staleTime: 5 * 60 * 1000,
  });
  const [search, setSearch] = useState('');
  const [statusFilter, setStatusFilter] = useState<string>('all');
  const [categoryFilter, setCategoryFilter] = useState<string>('all');
  const [selected, setSelected] = useState<AssetDTO | null>(null);
  const [historyAsset, setHistoryAsset] = useState<AssetDTO | null>(null);
  const [editingAsset, setEditingAsset] = useState<AssetDTO | null>(null);
  const [assetForm, setAssetForm] = useState<AssetFormState>(buildEmptyForm);
  const [assetFormError, setAssetFormError] = useState<string | null>(null);
  const [deleteConfirmOpen, setDeleteConfirmOpen] = useState(false);
  const [pendingDeleteAsset, setPendingDeleteAsset] = useState<AssetDTO | null>(null);
  const [qrDataUrl, setQrDataUrl] = useState<string | null>(null);
  const [history, setHistory] = useState<AssetCheckoutDTO[]>([]);
  const latestHistoryAssetIdRef = useRef<string | null>(null);
  const [dialogOpen, setDialogOpen] = useState<'checkout' | 'checkin' | 'qr' | 'form' | null>(null);
  const [actionsMenuTarget, setActionsMenuTarget] = useState<{
    anchorEl: HTMLElement;
    asset: AssetDTO;
  } | null>(null);
  const [checkoutForm, setCheckoutForm] = useState<AssetCheckoutRequest>({
    coTargetKind: 'party',
    coTargetParty: '',
    coTargetRoom: '',
    coTargetSession: '',
    coDisposition: 'loan',
    coTermsAndConditions: '',
    coHolderEmail: '',
    coHolderPhone: '',
    coPaymentType: '',
    coPaymentInstallments: null,
    coPaymentReference: '',
    coPaymentAmount: '',
    coPaymentCurrency: '',
    coPaymentOutstanding: '',
    coPhotoUrl: '',
    coConditionOut: '',
    coNotes: '',
  });
  const [checkinForm, setCheckinForm] = useState<AssetCheckinRequest>({
    ciConditionIn: '',
    ciNotes: '',
    ciPhotoUrl: '',
  });
  const [feedback, setFeedback] = useState<string | null>(null);

  const assetHistoryMutation = useMutation({
    mutationFn: (assetId: string) => Inventory.history(assetId),
    onSuccess: (data, assetId) => {
      if (latestHistoryAssetIdRef.current === assetId) {
        setHistory(data);
      }
    },
  });

  const qrMutation = useMutation({
    mutationFn: (assetId: string) => Inventory.generateQr(assetId),
    onSuccess: (data: AssetQrDTO) => {
      const url = data.qrUrl;
      const qrImg = `https://api.qrserver.com/v1/create-qr-code/?size=320x320&data=${encodeURIComponent(url)}`;
      setQrDataUrl(qrImg);
      setDialogOpen('qr');
    },
  });

  const checkoutMutation = useMutation({
    mutationFn: ({ assetId, payload }: { assetId: string; payload: AssetCheckoutRequest }) =>
      Inventory.checkout(assetId, payload),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['assets'] });
      setFeedback('Equipo marcado como check-out.');
      setDialogOpen(null);
    },
    onError: (err) => setFeedback(friendlyErrorMessage(err, 'No se pudo registrar el check-out.')),
  });

  const checkinMutation = useMutation({
    mutationFn: ({ assetId, payload }: { assetId: string; payload: AssetCheckinRequest }) =>
      Inventory.checkin(assetId, payload),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['assets'] });
      setFeedback('Equipo marcado como devuelto.');
      setDialogOpen(null);
    },
    onError: (err) => setFeedback(friendlyErrorMessage(err, 'No se pudo registrar el check-in.')),
  });

  const createMutation = useMutation({
    mutationFn: async (draft: AssetFormState) => {
      const trimmedPhoto = draft.photoUrl.trim();
      const created = await Inventory.create({
        cName: draft.name.trim(),
        cCategory: draft.category.trim(),
        cPhotoUrl: trimmedPhoto ? trimmedPhoto : null,
      });
      const updates: AssetUpdate = {};
      if (draft.status && draft.status !== created.status) updates.uStatus = draft.status;
      if (draft.locationId) updates.uLocationId = draft.locationId;
      if (draft.notes) updates.uNotes = draft.notes;
      if (Object.keys(updates).length > 0) {
        return Inventory.update(created.assetId, updates);
      }
      return created;
    },
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['assets'] });
      setDialogOpen(null);
      setAssetForm(buildEmptyForm());
      setEditingAsset(null);
      setFeedback('Asset creado.');
    },
    onError: (err) => setAssetFormError(friendlyErrorMessage(err, 'No se pudo crear el asset.')),
  });

  const updateMutation = useMutation({
    mutationFn: ({ assetId, draft }: { assetId: string; draft: AssetFormState }) =>
      Inventory.update(assetId, {
        uName: draft.name.trim(),
        uCategory: draft.category.trim(),
        uStatus: draft.status,
        uLocationId: draft.locationId ? draft.locationId : null,
        uNotes: draft.notes.trim() ? draft.notes.trim() : null,
        uPhotoUrl: draft.photoUrl.trim() ? draft.photoUrl.trim() : null,
      }),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['assets'] });
      setDialogOpen(null);
      setAssetForm(buildEmptyForm());
      setEditingAsset(null);
      setFeedback('Asset actualizado.');
    },
    onError: (err) => setAssetFormError(friendlyErrorMessage(err, 'No se pudo actualizar el asset.')),
  });

  const deleteMutation = useMutation({
    mutationFn: (assetId: string) => Inventory.remove(assetId),
    onSuccess: () => {
      void qc.invalidateQueries({ queryKey: ['assets'] });
      const deletedAsset = deletedAssetRef.current;
      if (deletedAsset) {
        showUndo('Asset eliminado', () => {
          void Inventory.create({
            cName: deletedAsset.name,
            cCategory: deletedAsset.category,
            cPhotoUrl: deletedAsset.photoUrl ?? null,
          }).then(() => {
            void qc.invalidateQueries({ queryKey: ['assets'] });
          });
        });
      }
      deletedAssetRef.current = null;
    },
    onError: (err) => setFeedback(friendlyErrorMessage(err, 'No se pudo eliminar el asset.')),
  });

  const openCheckout = (asset: AssetDTO) => {
    setSelected(asset);
    setCheckoutForm({
      coTargetKind: 'party',
      coTargetParty: '',
      coTargetRoom: '',
      coTargetSession: '',
      coDisposition: 'loan',
      coTermsAndConditions: '',
      coHolderEmail: '',
      coHolderPhone: '',
      coPaymentType: '',
      coPaymentInstallments: null,
      coPaymentReference: '',
      coPaymentAmount: '',
      coPaymentCurrency: '',
      coPaymentOutstanding: '',
      coPhotoUrl: '',
      coConditionOut: '',
      coNotes: '',
    });
    setDialogOpen('checkout');
  };

  const openCheckin = (asset: AssetDTO) => {
    setSelected(asset);
    setCheckinForm({
      ciConditionIn: '',
      ciNotes: '',
      ciPhotoUrl: '',
    });
    setDialogOpen('checkin');
  };

  const openQr = (asset: AssetDTO) => {
    setSelected(asset);
    if (asset.qrToken) {
      const url = buildInventoryScanUrl(asset.qrToken);
      const qrImg = `https://api.qrserver.com/v1/create-qr-code/?size=320x320&data=${encodeURIComponent(url)}`;
      setQrDataUrl(qrImg);
      setDialogOpen('qr');
    } else if (asset.assetId) {
      qrMutation.mutate(asset.assetId);
    }
  };

  const openHistory = (asset: AssetDTO) => {
    latestHistoryAssetIdRef.current = asset.assetId;
    setHistoryAsset(asset);
    setHistory([]);
    assetHistoryMutation.mutate(asset.assetId);
  };

  const closeHistory = () => {
    latestHistoryAssetIdRef.current = null;
    setHistoryAsset(null);
    setHistory([]);
    assetHistoryMutation.reset();
  };

  const assets = useMemo(() => assetsQuery.data ?? [], [assetsQuery.data]);
  const rooms = useMemo(() => roomsQuery.data ?? [], [roomsQuery.data]);
  const roomMap = useMemo(() => new Map<string, RoomDTO>(rooms.map((r) => [r.roomId, r])), [rooms]);
  const dropdownOptions = useMemo(() => dropdownsQuery.data ?? [], [dropdownsQuery.data]);
  const assetCategories = useMemo(
    () => Array.from(new Set(assets.map((a) => a.category))).sort((a, b) => a.localeCompare(b)),
    [assets],
  );
  const categoryOptions = useMemo(() => {
    const map = new Map<string, DropdownOptionDTO>();
    dropdownOptions.forEach((opt) => {
      map.set(opt.value, opt);
    });
    assetCategories.forEach((value) => {
      if (!map.has(value)) {
        map.set(value, {
          optionId: `asset:${value}`,
          category: ASSET_CATEGORY_KEY,
          value,
          label: null,
          active: true,
          sortOrder: null,
        });
      }
    });
    const list = Array.from(map.values());
    list.sort((a, b) => {
      const orderA = a.sortOrder ?? Number.MAX_SAFE_INTEGER;
      const orderB = b.sortOrder ?? Number.MAX_SAFE_INTEGER;
      if (orderA !== orderB) return orderA - orderB;
      return (a.label ?? a.value).localeCompare(b.label ?? b.value);
    });
    return list;
  }, [dropdownOptions, assetCategories]);
  const categoryLabels = useMemo(() => {
    const labels = new Map<string, string>();
    categoryOptions.forEach((option) => {
      labels.set(option.value, option.label ?? option.value);
    });
    return labels;
  }, [categoryOptions]);
  const filterCategoryOptions = useMemo(
    () => categoryOptions.filter((opt) => assetCategories.includes(opt.value)),
    [categoryOptions, assetCategories],
  );
  const singleAvailableCategory = filterCategoryOptions.length === 1 ? filterCategoryOptions[0] : null;
  const singleAvailableCategoryLabel = singleAvailableCategory?.label ?? singleAvailableCategory?.value ?? '';
  const showSingleCategorySummary = Boolean(
    singleAvailableCategory
    && (categoryFilter === 'all' || categoryFilter === singleAvailableCategory.value),
  );
  const selectedCategoryOption = useMemo(() => {
    const trimmed = assetForm.category.trim();
    if (!trimmed) return null;
    return categoryOptions.find((opt) => opt.value === trimmed || opt.label === trimmed) ?? null;
  }, [assetForm.category, categoryOptions]);

  const trimmedSearch = search.trim();
  const assetsMatchingSearchAndCategory = useMemo(() => {
    const term = trimmedSearch.toLowerCase();
    return assets.filter((asset) => {
      const matchesSearch =
        !term ||
        `${asset.name} ${asset.category} ${asset.brand ?? ''} ${asset.model ?? ''} ${asset.status}`
          .toLowerCase()
          .includes(term);
      const matchesCategory = categoryFilter === 'all' || asset.category === categoryFilter;
      return matchesSearch && matchesCategory;
    });
  }, [assets, categoryFilter, trimmedSearch]);

  const visibleStatusCounts = useMemo(() => {
    return assetsMatchingSearchAndCategory.reduce<Record<string, number>>((acc, asset) => {
      const key = asset.status ?? 'Unknown';
      acc[key] = (acc[key] ?? 0) + 1;
      return acc;
    }, {});
  }, [assetsMatchingSearchAndCategory]);

  const filteredAssets = useMemo(() => {
    return assetsMatchingSearchAndCategory.filter((asset) => statusFilter === 'all' || asset.status === statusFilter);
  }, [assetsMatchingSearchAndCategory, statusFilter]);
  const visibleStatusOptions = useMemo(() => {
    if (assetsMatchingSearchAndCategory.length === 0) return STATUS_OPTIONS;
    return STATUS_OPTIONS.filter(
      (opt) => opt.value === 'all' || statusFilter === opt.value || (visibleStatusCounts[opt.value] ?? 0) > 0,
    );
  }, [assetsMatchingSearchAndCategory.length, statusFilter, visibleStatusCounts]);
  const singleVisibleStatusOption = useMemo(() => {
    if (assetsMatchingSearchAndCategory.length === 0) return null;
    const realStatusOptions = visibleStatusOptions.filter((opt) => opt.value !== 'all');
    return realStatusOptions.length === 1 ? realStatusOptions[0] : null;
  }, [assetsMatchingSearchAndCategory.length, visibleStatusOptions]);
  const showSingleStatusSummary = Boolean(
    singleVisibleStatusOption
    && (statusFilter === 'all' || statusFilter === singleVisibleStatusOption.value),
  );
  const combinedSingleChoiceSummary = showSingleCategorySummary && showSingleStatusSummary
    ? `${singleAvailableCategoryLabel} · ${singleVisibleStatusOption?.label ?? ''}`
    : '';
  const categoryFilterLabel =
    categoryFilter === 'all'
      ? null
      : categoryLabels.get(categoryFilter) ?? categoryFilter;
  const statusFilterLabel =
    statusFilter === 'all' ? null : STATUS_OPTIONS.find((opt) => opt.value === statusFilter)?.label ?? statusFilter;
  const activeFilterLabels = [
    ...(trimmedSearch ? [`Busca: ${trimmedSearch}`] : []),
    ...(categoryFilterLabel ? [`Categoría: ${categoryFilterLabel}`] : []),
    ...(statusFilterLabel ? [`Estado: ${statusFilterLabel}`] : []),
  ];
  const filtersActiveCount = activeFilterLabels.length;
  const showFilteredEmptyState = !assetsQuery.isError && !assetsQuery.isLoading && filteredAssets.length === 0 && filtersActiveCount > 0;
  const filterSummaryLabels = showFilteredEmptyState ? [] : activeFilterLabels;
  const filteredEmptyStateMessage =
    activeFilterLabels.length > 0
      ? `No hay assets con los filtros actuales: ${activeFilterLabels.join(' · ')}. Limpia filtros o ajusta la búsqueda si esperabas resultados.`
      : 'No hay assets con los filtros actuales.';
  const sharedVisibleCategorySummary = useMemo(() => {
    if (categoryFilter !== 'all' || showSingleCategorySummary || filteredAssets.length < 2) return '';
    const uniqueCategories = Array.from(new Set(filteredAssets.map((asset) => asset.category.trim()).filter(Boolean)));
    if (uniqueCategories.length !== 1) return '';
    const onlyCategory = uniqueCategories[0];
    if (!onlyCategory) return '';
    return `Mostrando una sola categoría: ${categoryLabels.get(onlyCategory) ?? onlyCategory}.`;
  }, [categoryFilter, categoryLabels, filteredAssets, showSingleCategorySummary]);
  const sharedVisibleLocationSummary = useMemo(() => {
    if (filteredAssets.length < 2) return '';
    const uniqueLocations = Array.from(
      new Set(filteredAssets.map((asset) => getAssetLocationLabels(asset, roomMap).summary)),
    );
    if (uniqueLocations.length !== 1) return '';
    const onlyLocation = uniqueLocations[0];
    if (!onlyLocation) return '';
    return onlyLocation === 'Sin sala asignada'
      ? 'Todos los assets visibles están sin sala asignada.'
      : `Mostrando una sola ubicación: ${onlyLocation}.`;
  }, [filteredAssets, roomMap]);
  const showFilterSummary = !assetsQuery.isError && !showFilteredEmptyState && !assetsQuery.isLoading && (assets.length > 0 || filtersActiveCount > 0);
  const showCategoryColumn = !showSingleCategorySummary && !sharedVisibleCategorySummary && categoryFilter === 'all';
  const showStatusColumn = !showSingleStatusSummary;
  const showLocationColumn = !sharedVisibleLocationSummary;
  const showSingleAssetSetupGuidance = !assetsQuery.isLoading && assets.length === 1 && filtersActiveCount === 0;
  const showFilterCard = assetsQuery.isLoading || assets.length > 1 || filtersActiveCount > 0;
  const showRefreshAction = assetsQuery.isError || assets.length > 0;

  const handleOpenNew = () => {
    setEditingAsset(null);
    setAssetForm(buildEmptyForm());
    setAssetFormError(null);
    setDialogOpen('form');
  };

  const handleEdit = (asset: AssetDTO) => {
    setEditingAsset(asset);
    setAssetForm(formFromAsset(asset));
    setAssetFormError(null);
    setDialogOpen('form');
  };

  const handleDelete = (asset: AssetDTO) => {
    setPendingDeleteAsset(asset);
    setDeleteConfirmOpen(true);
  };

  const handleDeleteConfirm = () => {
    if (pendingDeleteAsset) {
      deletedAssetRef.current = pendingDeleteAsset;
      deleteMutation.mutate(pendingDeleteAsset.assetId);
    }
    setDeleteConfirmOpen(false);
    setPendingDeleteAsset(null);
  };

  const clearFilters = () => {
    setSearch('');
    setStatusFilter('all');
    setCategoryFilter('all');
  };

  const openActionsMenu = (event: MouseEvent<HTMLButtonElement>, asset: AssetDTO) => {
    setActionsMenuTarget({ anchorEl: event.currentTarget, asset });
  };

  const closeActionsMenu = () => {
    setActionsMenuTarget(null);
  };

  const runAssetMenuAction = (action: (asset: AssetDTO) => void) => {
    const asset = actionsMenuTarget?.asset;
    closeActionsMenu();
    if (asset) {
      action(asset);
    }
  };

  const handleSaveAsset = () => {
    const trimmedName = assetForm.name.trim();
    const trimmedCategory = assetForm.category.trim();
    if (!trimmedName) {
      setAssetFormError('Agrega un nombre para el asset.');
      return;
    }
    if (!trimmedCategory) {
      setAssetFormError('Agrega una categoría.');
      return;
    }
    const draft: AssetFormState = {
      name: trimmedName,
      category: trimmedCategory,
      status: assetForm.status,
      locationId: assetForm.locationId,
      photoUrl: assetForm.photoUrl,
      notes: assetForm.notes,
    };
    if (editingAsset) {
      updateMutation.mutate({ assetId: editingAsset.assetId, draft });
    } else {
      createMutation.mutate(draft);
    }
  };

  const displayLocation = (asset: AssetDTO) => getAssetLocationLabels(asset, roomMap).table;

  const renderStatusChip = (status: string) => {
    const key = status.toLowerCase();
    const color: 'default' | 'success' | 'warning' | 'info' =
      key === 'active' ? 'success' : key === 'booked' ? 'warning' : key === 'outformaintenance' ? 'info' : 'default';
    return <Chip size="small" label={status} color={color} variant="outlined" />;
  };

  const renderMovementAction = (asset: AssetDTO) => {
    const movementState = getAssetMovementState(asset.status);

    if (movementState.canCheckin) {
      return (
      <Tooltip title="Registrar devolucion">
        <IconButton
          size="small"
          onClick={() => openCheckin(asset)}
          aria-label={`Abrir devolucion de ${asset.name}`}
        >
          <HowToRegIcon fontSize="small" />
        </IconButton>
      </Tooltip>
      );
    }

    if (movementState.canCheckout) {
      return (
      <Tooltip title="Registrar prestamo">
        <IconButton
          size="small"
          onClick={() => openCheckout(asset)}
          aria-label={`Abrir prestamo de ${asset.name}`}
        >
          <ExitToAppIcon fontSize="small" />
        </IconButton>
      </Tooltip>
      );
    }

    return null;
  };

  return (
    <Box sx={{ color: '#0f172a' }}>
      <Stack direction="row" justifyContent="space-between" alignItems="center" mb={2}>
        <Box>
          <Typography variant="overline" color="text.secondary">
            Label / Assets
          </Typography>
          <Typography variant="h4" fontWeight={800}>
            Catálogo de assets y equipo del label
          </Typography>
          <Typography variant="body1" color="text.secondary">
            Reutiliza el inventario para que marketing, estudio y label tengan una sola lista de equipo, préstamos y QR.
          </Typography>
        </Box>
        <Stack direction="row" spacing={1}>
          {showRefreshAction && (
            <Button variant="outlined" startIcon={<RefreshIcon />} onClick={() => void qc.invalidateQueries({ queryKey: ['assets'] })}>
              Actualizar
            </Button>
          )}
          {canManageCategories && (
            <Button
              variant="outlined"
              component={RouterLink}
              to={`/configuracion/opciones-ux?category=${ASSET_CATEGORY_KEY}`}
            >
              Gestionar categorías
            </Button>
          )}
          <Button variant="contained" startIcon={<AddIcon />} onClick={handleOpenNew}>
            Agregar asset
          </Button>
        </Stack>
      </Stack>

      {feedback && (
        <Alert severity="info" sx={{ mb: 2 }} onClose={() => setFeedback(null)}>
          {feedback}
        </Alert>
      )}
      {assetsQuery.isError && <Alert severity="error" sx={{ mb: 2 }}>No se pudo cargar el inventario.</Alert>}

      {showFilterCard && (
        <Card sx={{ mb: 2 }}>
          <CardContent>
            <Stack direction={{ xs: 'column', md: 'row' }} spacing={2}>
              <TextField
                fullWidth
                label="Buscar assets"
                placeholder="Buscar por nombre, categoría o modelo"
                value={search}
                onChange={(e) => setSearch(e.target.value)}
                InputProps={{
                  startAdornment: (
                    <InputAdornment position="start">
                      <SearchIcon fontSize="small" />
                    </InputAdornment>
                  ),
                }}
              />
              {combinedSingleChoiceSummary ? null : showSingleCategorySummary ? (
                  <Stack
                    spacing={0.5}
                    sx={{
                      minHeight: 56,
                      justifyContent: 'center',
                      minWidth: { md: 240 },
                      px: 1.5,
                      py: 1.25,
                      border: '1px solid',
                      borderColor: 'divider',
                      borderRadius: 1,
                    }}
                  >
                    <Typography variant="caption" color="text.secondary">
                      Categoria disponible
                    </Typography>
                    <Typography variant="body2" fontWeight={600}>
                      {singleAvailableCategoryLabel}
                    </Typography>
                    <Typography variant="caption" color="text.secondary">
                      No hace falta filtrarla: es la unica categoria cargada ahora mismo.
                    </Typography>
                  </Stack>
                ) : (
                  <TextField
                    select
                    label="Categoría"
                    value={categoryFilter}
                    onChange={(e) => setCategoryFilter(e.target.value)}
                    sx={{ minWidth: 180 }}
                  >
                    <MenuItem value="all">Todas</MenuItem>
                    {filterCategoryOptions.map((opt) => (
                      <MenuItem key={opt.value} value={opt.value}>
                        {opt.label ?? opt.value}
                      </MenuItem>
                    ))}
                  </TextField>
                )}
            </Stack>
            {combinedSingleChoiceSummary ? (
              <Stack
                spacing={0.5}
                mt={2}
                sx={{
                  minHeight: 40,
                  justifyContent: 'center',
                  px: 1.5,
                  py: 1.25,
                  border: '1px solid',
                  borderColor: 'divider',
                  borderRadius: 1,
                }}
              >
                <Typography variant="caption" color="text.secondary">
                  Vista actual
                </Typography>
                <Typography variant="body2" fontWeight={600}>
                  {combinedSingleChoiceSummary}
                </Typography>
                <Typography variant="caption" color="text.secondary">
                  No hace falta filtrar categoría ni estado: esta vista solo tiene una categoría y un estado por ahora.
                </Typography>
              </Stack>
            ) : showSingleStatusSummary ? (
              <Stack
                spacing={0.5}
                mt={2}
                sx={{
                  minHeight: 40,
                  justifyContent: 'center',
                  px: 1.5,
                  py: 1.25,
                  border: '1px solid',
                  borderColor: 'divider',
                  borderRadius: 1,
                }}
              >
                <Typography variant="caption" color="text.secondary">
                  Estado disponible
                </Typography>
                <Typography variant="body2" fontWeight={600}>
                  {singleVisibleStatusOption?.label}
                </Typography>
                <Typography variant="caption" color="text.secondary">
                  No hace falta filtrarlo: es el unico estado presente en esta vista.
                </Typography>
              </Stack>
            ) : (
              <Stack spacing={1} mt={2}>
                <Typography variant="caption" color="text.secondary">
                  Filtrar por estado
                </Typography>
                <Stack direction="row" spacing={1} flexWrap="wrap" useFlexGap>
                  {visibleStatusOptions.map((opt) => {
                    const count = opt.value === 'all' ? assetsMatchingSearchAndCategory.length : (visibleStatusCounts[opt.value] ?? 0);
                    const isActive = statusFilter === opt.value;
                    const showCount = !assetsQuery.isError && !assetsQuery.isLoading && (opt.value === 'all' || count > 0);
                    return (
                      <Chip
                        key={opt.value}
                        label={`${opt.label}${showCount ? ` (${count})` : ''}`}
                        onClick={() => setStatusFilter(opt.value)}
                        variant={isActive ? 'filled' : 'outlined'}
                        color={isActive ? 'primary' : 'default'}
                        aria-label={`Filtrar assets por estado ${opt.label}`}
                        aria-pressed={isActive}
                        sx={{ textTransform: 'capitalize' }}
                      />
                    );
                  })}
                </Stack>
              </Stack>
            )}
            {showFilterSummary && (
              <Stack
                direction={{ xs: 'column', md: 'row' }}
                spacing={1}
                mt={2}
                alignItems={{ xs: 'flex-start', md: 'center' }}
                justifyContent="space-between"
              >
                <Stack direction="row" spacing={1} flexWrap="wrap" useFlexGap>
                  <Chip label={`Mostrando ${filteredAssets.length} de ${assets.length} assets`} size="small" />
                  {filterSummaryLabels.map((label) => (
                    <Chip key={label} label={label} size="small" variant="outlined" />
                  ))}
                </Stack>
                {filtersActiveCount > 0 && !showFilteredEmptyState && (
                  <Button size="small" variant="text" onClick={clearFilters}>
                    Limpiar filtros
                  </Button>
                )}
              </Stack>
            )}
          </CardContent>
        </Card>
      )}

      <Card sx={{ bgcolor: 'background.paper', border: '1px solid', borderColor: 'divider' }}>
        <CardContent>
          {(sharedVisibleCategorySummary || sharedVisibleLocationSummary) && (
            <Stack spacing={0.5} sx={{ mb: 1.5 }}>
              {sharedVisibleCategorySummary && (
                <Typography variant="body2" color="text.secondary">
                  {sharedVisibleCategorySummary}
                </Typography>
              )}
              {sharedVisibleLocationSummary && (
                <Typography variant="body2" color="text.secondary">
                  {sharedVisibleLocationSummary}
                </Typography>
              )}
            </Stack>
          )}
          {!assetsQuery.isLoading && assets.length > 0 && (
            <Typography
              variant={showSingleAssetSetupGuidance ? 'body2' : 'caption'}
              color="text.secondary"
              sx={{ display: 'block', mb: 1.5 }}
            >
              {showSingleAssetSetupGuidance
                ? SINGLE_ASSET_SETUP_GUIDANCE
                : MULTI_ASSET_ACTIONS_GUIDANCE}
            </Typography>
          )}
          {showFilteredEmptyState ? (
            <Alert
              severity="info"
              action={(
                <Button color="inherit" size="small" onClick={clearFilters}>
                  Limpiar filtros
                </Button>
              )}
            >
              {filteredEmptyStateMessage}
            </Alert>
          ) : assetsQuery.isLoading ? (
            <Typography variant="body2" color="text.secondary">
              Cargando inventario…
            </Typography>
          ) : assetsQuery.isError && assets.length === 0 ? null : assets.length === 0 ? (
            <Alert severity="info" variant="outlined">
              Todavía no hay assets. Agrégalos desde Agregar asset; el buscador y los filtros aparecerán cuando exista al menos uno.
            </Alert>
          ) : (
            <LazyPaginatedList
              items={filteredAssets}
              pagination={{
                itemLabel: 'assets',
                initialRowsPerPage: 25,
                resetKey: [trimmedSearch, categoryFilter, statusFilter].join('|'),
              }}
              renderItems={(visibleAssets) => (
                <TableContainer sx={{ overflowX: 'auto' }}>
<Table size="small">
                  <TableHead>
                    <TableRow>
                      <TableCell>Asset</TableCell>
                      {showCategoryColumn && <TableCell>Categoría</TableCell>}
                      {showStatusColumn && <TableCell>Estado</TableCell>}
                      {showLocationColumn && <TableCell>Ubicación</TableCell>}
                      <TableCell align="right">Movimiento y mas</TableCell>
                    </TableRow>
                  </TableHead>
                  <TableBody>
                    {visibleAssets.map((asset) => {
                      const photoSrc = normalizePhotoUrl(asset.photoUrl);
                      return (
                        <TableRow key={asset.assetId} hover>
                          <TableCell>
                            <Stack direction="row" spacing={1.5} alignItems="center">
                              {photoSrc && (
                                <Box
                                  component="img"
                                  src={photoSrc}
                                  alt={asset.name}
                                  loading="lazy"
                                  sx={{
                                    width: 44,
                                    height: 44,
                                    borderRadius: 1,
                                    border: '1px solid',
                                    borderColor: 'divider',
                                    objectFit: 'cover',
                                    flexShrink: 0,
                                    bgcolor: 'grey.100',
                                  }}
                                />
                              )}
                              <Stack spacing={0.25}>
                                <Typography fontWeight={600}>{asset.name}</Typography>
                                {(asset.brand ?? asset.model) && (
                                  <Typography variant="caption" color="text.secondary">
                                    {[asset.brand, asset.model].filter(Boolean).join(' · ')}
                                  </Typography>
                                )}
                                {asset.qrToken && (
                                  <Typography variant="caption" color="text.secondary">
                                    QR activo
                                  </Typography>
                                )}
                              </Stack>
                            </Stack>
                          </TableCell>
                          {showCategoryColumn && <TableCell>{asset.category}</TableCell>}
                          {showStatusColumn && <TableCell>{renderStatusChip(asset.status)}</TableCell>}
                          {showLocationColumn && <TableCell>{displayLocation(asset)}</TableCell>}
                          <TableCell align="right">
                            <Stack direction="row" spacing={1} justifyContent="flex-end" flexWrap="wrap" useFlexGap>
                              {renderMovementAction(asset)}
                              <Button
                                size="small"
                                onClick={(event) => openActionsMenu(event, asset)}
                                aria-label={`Abrir ${SECONDARY_ASSET_ACTIONS_LABEL} para ${asset.name}`}
                                aria-haspopup="menu"
                                aria-expanded={actionsMenuTarget?.asset.assetId === asset.assetId ? 'true' : undefined}
                              >
                                {SECONDARY_ASSET_ACTIONS_LABEL}
                              </Button>
                            </Stack>
                          </TableCell>
                        </TableRow>
                      );
                    })}
                  </TableBody>
                </Table>
</TableContainer>
              )}
            />
          )}
        </CardContent>
      </Card>

      <Menu
        anchorEl={actionsMenuTarget?.anchorEl ?? null}
        open={Boolean(actionsMenuTarget)}
        onClose={closeActionsMenu}
      >
        <MenuItem onClick={() => runAssetMenuAction(handleEdit)}>
          <EditIcon fontSize="small" sx={{ mr: 1 }} />
          Editar
        </MenuItem>
        <MenuItem onClick={() => runAssetMenuAction((asset) => void openQr(asset))}>
          <QrCodeIcon fontSize="small" sx={{ mr: 1 }} />
          Ver QR
        </MenuItem>
        <MenuItem onClick={() => runAssetMenuAction(openHistory)}>
          Historial
        </MenuItem>
        <MenuItem
          onClick={() => runAssetMenuAction(handleDelete)}
          disabled={deleteMutation.isPending}
        >
          <DeleteIcon fontSize="small" sx={{ mr: 1 }} />
          Eliminar
        </MenuItem>
      </Menu>

      <CheckoutDialog
        open={dialogOpen === 'checkout'}
        onClose={() => setDialogOpen(null)}
        asset={selected}
        form={checkoutForm}
        onFormChange={setCheckoutForm}
        onSubmit={() => selected && checkoutMutation.mutate({ assetId: selected.assetId, payload: checkoutForm })}
        loading={checkoutMutation.isPending}
      />

      <CheckinDialog
        open={dialogOpen === 'checkin'}
        onClose={() => setDialogOpen(null)}
        asset={selected}
        form={checkinForm}
        onFormChange={setCheckinForm}
        onSubmit={() => selected && checkinMutation.mutate({ assetId: selected.assetId, payload: checkinForm })}
        loading={checkinMutation.isPending}
      />

      <Dialog open={dialogOpen === 'qr'} onClose={() => setDialogOpen(null)} maxWidth="sm" fullWidth>
        <DialogTitle>QR de asset</DialogTitle>
        <DialogContent sx={{ textAlign: 'center' }}>
          {qrDataUrl ? (
            <img src={qrDataUrl} alt="QR" style={{ width: '100%', maxWidth: 320 }} />
          ) : (
            <Typography variant="body2">Generando QR…</Typography>
          )}
          {selected?.qrToken && (
            <Typography variant="body2" sx={{ mt: 1 }}>
              Token: {selected.qrToken}
            </Typography>
          )}
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setDialogOpen(null)}>Cerrar</Button>
        </DialogActions>
      </Dialog>

      <Dialog open={dialogOpen === 'form'} onClose={() => setDialogOpen(null)} maxWidth="sm" fullWidth>
        <DialogTitle>{editingAsset ? 'Editar asset' : 'Nuevo asset'}</DialogTitle>
        <DialogContent dividers>
          <Stack spacing={2} sx={{ mt: 1 }}>
            <TextField
              label="Nombre"
              value={assetForm.name}
              onChange={(e) => setAssetForm((prev) => ({ ...prev, name: e.target.value }))}
              required
              fullWidth
            />
            <Autocomplete<DropdownOptionDTO, false, false, true>
              freeSolo
              fullWidth
              options={categoryOptions}
              value={selectedCategoryOption}
              inputValue={assetForm.category}
              onInputChange={(_, value) => setAssetForm((prev) => ({ ...prev, category: value }))}
              onChange={(_, value) => {
                if (!value) {
                  setAssetForm((prev) => ({ ...prev, category: '' }));
                } else if (typeof value === 'string') {
                  setAssetForm((prev) => ({ ...prev, category: value }));
                } else {
                  setAssetForm((prev) => ({ ...prev, category: value.value }));
                }
              }}
              getOptionLabel={(option) =>
                typeof option === 'string' ? option : option.label ?? option.value
              }
              renderOption={(props, option) => {
                const label = option.label ?? option.value;
                return <li {...props}>{option.active ? label : `${label} (inactiva)`}</li>;
              }}
              noOptionsText={dropdownsQuery.isFetching ? 'Cargando categorías…' : 'Agrega una categoría'}
              renderInput={(params) => (
                <TextField
                  {...params}
                  label="Categoría"
                  required
                  helperText={
                    canManageCategories
                      ? 'Gestiona categorías en Configuración → Opciones UX.'
                      : 'Selecciona o escribe una categoría.'
                  }
                />
              )}
            />
            <GoogleDriveUploadWidget
              recoveryScope={`inventory-asset:${editingAsset?.assetId ?? 'new'}`}
              label="Subir foto"
              helperText="Adjunta una foto y la guardaremos en el host de assets."
              onComplete={(files) => {
                const link = files[0]?.publicUrl ?? files[0]?.webContentLink ?? files[0]?.webViewLink;
                if (link) {
                  setAssetForm((prev) => ({ ...prev, photoUrl: link }));
                }
              }}
              accept="image/*"
              dense
              authMode="assets"
            />
            <TextField
              label="Notas"
              value={assetForm.notes}
              onChange={(e) => setAssetForm((prev) => ({ ...prev, notes: e.target.value }))}
              fullWidth
              placeholder="Notas internas u observaciones"
            />
            <TextField
              select
              label="Estado"
              value={assetForm.status}
              onChange={(e) => setAssetForm((prev) => ({ ...prev, status: e.target.value }))}
            >
              {STATUS_OPTIONS.filter((opt) => opt.value !== 'all').map((opt) => (
                <MenuItem key={opt.value} value={opt.value}>
                  {opt.label}
                </MenuItem>
              ))}
            </TextField>
            <TextField
              select
              label="Ubicación (sala)"
              value={assetForm.locationId}
              onChange={(e) => setAssetForm((prev) => ({ ...prev, locationId: e.target.value }))}
              helperText="Opcional. Usa las salas del estudio para ubicar el asset."
            >
              <MenuItem value="">Sin sala</MenuItem>
              {rooms.map((room) => (
                <MenuItem key={room.roomId} value={room.roomId}>
                  {room.rName}
                </MenuItem>
              ))}
            </TextField>
            {assetFormError && <Alert severity="error">{assetFormError}</Alert>}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setDialogOpen(null)}>Cancelar</Button>
          <Button
            variant="contained"
            onClick={handleSaveAsset}
            disabled={createMutation.isPending || updateMutation.isPending}
          >
            {createMutation.isPending || updateMutation.isPending ? 'Guardando…' : 'Guardar'}
          </Button>
        </DialogActions>
      </Dialog>

      {historyAsset && (
        <Card sx={{ mt: 3, bgcolor: 'rgba(255,255,255,0.5)', border: '1px solid', borderColor: 'divider' }}>
          <CardContent>
            <Stack
              direction={{ xs: 'column', sm: 'row' }}
              spacing={1}
              justifyContent="space-between"
              alignItems={{ xs: 'flex-start', sm: 'center' }}
              sx={{ mb: 1.5 }}
            >
              <Box>
                <Typography variant="h6">Historial · {historyAsset.name}</Typography>
                <Typography variant="body2" color="text.secondary">
                  Revisa prestamos y devoluciones sin dejar esta vista.
                </Typography>
              </Box>
              <Button size="small" variant="text" onClick={closeHistory}>
                Ocultar historial
              </Button>
            </Stack>
            {assetHistoryMutation.isPending ? (
              <Typography variant="body2" color="text.secondary">
                Cargando historial…
              </Typography>
            ) : assetHistoryMutation.isError ? (
              <Alert severity="error">No se pudo cargar el historial de este asset.</Alert>
            ) : history.length === 0 ? (
              <Alert severity="info">Todavia no hay prestamos o devoluciones registrados para este asset.</Alert>
            ) : (
              <TableContainer sx={{ overflowX: 'auto' }}>
<Table size="small">
                <TableHead>
                  <TableRow>
                    <TableCell>Salida</TableCell>
                    <TableCell>Devuelto</TableCell>
                    <TableCell>Destino</TableCell>
                    <TableCell>Notas</TableCell>
                  </TableRow>
                </TableHead>
                <TableBody>
                  {history.map((h) => (
                    <TableRow key={h.checkoutId}>
                      <TableCell>{formatDate(h.checkedOutAt)}</TableCell>
                      <TableCell>{h.returnedAt ? formatDate(h.returnedAt) : '—'}</TableCell>
                      <TableCell>{h.targetKind}</TableCell>
                      <TableCell><MarkdownText>{h.notes ?? '—'}</MarkdownText></TableCell>
                    </TableRow>
                  ))}
                </TableBody>
              </Table>
</TableContainer>
            )}
          </CardContent>
        </Card>
      )}
      <ConfirmDialog
        open={deleteConfirmOpen}
        onClose={() => setDeleteConfirmOpen(false)}
        onConfirm={handleDeleteConfirm}
        title="Eliminar activo"
        description={`¿Eliminar ${pendingDeleteAsset?.name ?? ''}? Podrás deshacer la acción durante unos segundos.`}
        severity="danger"
        confirming={deleteMutation.isPending}
      />
    </Box>
  );
}

function formatDate(value: string) {
  const d = new Date(value);
  if (Number.isNaN(d.getTime())) return value;
  return d.toLocaleString();
}
