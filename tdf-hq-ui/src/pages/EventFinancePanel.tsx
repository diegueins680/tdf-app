import { useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Button, Chip, Divider, MenuItem, Stack, TextField, Typography } from '@mui/material';
import { getSocialEventsFinanceSummaryUiState } from './socialEventsPageState';
import { formatDateTimeForUser, resolveRuntimeCurrency } from '../utils/formatters';
import { formatEventMoney as formatMoney } from '../utils/eventFinanceMoney';
import { currencyAmountError, parseOptionalPriceCents } from '../utils/priceInput';
import { buildEventFinanceCsvRows } from '../utils/eventFinanceCsv';
import { serializeCsvCell, type CsvCell } from '../utils/csv';
import { friendlyErrorMessage } from '../api/errorMessage';
import { DateTime } from 'luxon';
import {
  SocialEventsAPI,
  type SocialEventDTO,
  type SocialEventBudgetLineDTO,
  type SocialEventFinanceEntryDTO,
  type SocialEventFinanceSummaryDTO,
} from '../api/socialEvents';
import { ContractsAPI } from '../api/contracts';

interface BudgetLineFormState {
  code: string;
  name: string;
  type: 'income' | 'expense';
  category: string;
  plannedAmount: string;
  notes: string;
}

interface FinanceEntryFormState {
  budgetLineId: string;
  direction: 'income' | 'expense';
  source: string;
  category: string;
  concept: string;
  amount: string;
  currency: string;
  status: 'draft' | 'posted' | 'pending' | 'void';
  externalRef: string;
  notes: string;
  occurredAt: string;
}

interface ContractDraftState {
  kind: string;
  counterparty: string;
  concept: string;
  amount: string;
  currency: string;
  status: 'draft' | 'pending' | 'posted';
  notes: string;
}

const BUDGET_CATEGORY_OPTIONS = [
  'tickets',
  'sponsorship',
  'talent',
  'production',
  'marketing',
  'operations',
  'logistics',
  'permits',
  'security',
  'hospitality',
  'procurement',
  'contracting',
  'assets',
  'liabilities',
  'general',
] as const;

const FINANCE_SOURCE_OPTIONS: {
  value: string;
  label: string;
  direction: 'income' | 'expense';
  category: string;
}[] = [
  { value: 'ticket_sale', label: 'Venta de tickets', direction: 'income', category: 'tickets' },
  { value: 'ticket_refund', label: 'Reembolso de tickets', direction: 'expense', category: 'tickets' },
  { value: 'sponsorship', label: 'Patrocinio', direction: 'income', category: 'sponsorship' },
  { value: 'contract_commitment', label: 'Contrato (compromiso)', direction: 'expense', category: 'contracting' },
  { value: 'contract_payment', label: 'Contrato (pago)', direction: 'expense', category: 'contracting' },
  { value: 'purchase_order', label: 'Compra (orden)', direction: 'expense', category: 'procurement' },
  { value: 'purchase_payment', label: 'Compra (pago)', direction: 'expense', category: 'procurement' },
  { value: 'asset_purchase', label: 'Activo (adquisición)', direction: 'expense', category: 'assets' },
  { value: 'liability_loan', label: 'Pasivo (financiamiento)', direction: 'income', category: 'liabilities' },
  { value: 'liability_payment', label: 'Pasivo (pago)', direction: 'expense', category: 'liabilities' },
  { value: 'accounts_receivable', label: 'Cuenta por cobrar', direction: 'income', category: 'operations' },
  { value: 'accounts_receivable_collection', label: 'Cobro de CxC', direction: 'income', category: 'operations' },
  { value: 'vendor_payment', label: 'Pago a proveedor', direction: 'expense', category: 'operations' },
  { value: 'merchandise', label: 'Merchandising', direction: 'income', category: 'operations' },
  { value: 'operations', label: 'Operación', direction: 'expense', category: 'operations' },
  { value: 'manual', label: 'Manual', direction: 'expense', category: 'general' },
  { value: 'other', label: 'Otro', direction: 'expense', category: 'general' },
];

const FINANCE_STATUS_OPTIONS: {
  value: FinanceEntryFormState['status'];
  label: string;
}[] = [
  { value: 'posted', label: 'Publicado' },
  { value: 'pending', label: 'Pendiente' },
  { value: 'draft', label: 'Borrador' },
  { value: 'void', label: 'Anulado' },
];

const PROJECT_BUDGET_TEMPLATE: {
  code: string;
  name: string;
  type: 'income' | 'expense';
  category: string;
}[] = [
  { code: 'INC-TICKETS', name: 'Venta de tickets', type: 'income', category: 'tickets' },
  { code: 'INC-SPONSORS', name: 'Patrocinios', type: 'income', category: 'sponsorship' },
  { code: 'EXP-TALENT', name: 'Contratación de talento', type: 'expense', category: 'contracting' },
  { code: 'EXP-PROD', name: 'Producción técnica', type: 'expense', category: 'production' },
  { code: 'EXP-MKT', name: 'Marketing y pauta', type: 'expense', category: 'marketing' },
  { code: 'EXP-LOG', name: 'Logística y operación', type: 'expense', category: 'logistics' },
  { code: 'EXP-PERMITS', name: 'Permisos y legales', type: 'expense', category: 'operations' },
  { code: 'EXP-SECURITY', name: 'Seguridad', type: 'expense', category: 'security' },
];

const formatPercent = (value?: number | null) => {
  if (typeof value !== 'number' || Number.isNaN(value)) return 'n/a';
  return `${value.toFixed(1)}%`;
};

const toDateTimeInputValue = (iso?: string | null) => {
  if (!iso) return DateTime.local().toFormat("yyyy-LL-dd'T'HH:mm");
  const dt = DateTime.fromISO(iso);
  if (!dt.isValid) return DateTime.local().toFormat("yyyy-LL-dd'T'HH:mm");
  return dt.toLocal().toFormat("yyyy-LL-dd'T'HH:mm");
};

const toUtcIso = (dateTimeInput: string) => {
  const dt = DateTime.fromISO(dateTimeInput, { zone: 'local' });
  return dt.isValid ? (dt.toUTC().toISO() ?? new Date().toISOString()) : new Date().toISOString();
};

const downloadCsvFile = (filename: string, rows: CsvCell[][]) => {
  const csv = rows.map((row) => row.map(serializeCsvCell).join(',')).join('\n');
  const blob = new Blob([csv], { type: 'text/csv;charset=utf-8;' });
  const url = URL.createObjectURL(blob);
  const link = document.createElement('a');
  link.href = url;
  link.download = filename;
  link.click();
  URL.revokeObjectURL(url);
};

export default function EventFinancePanel({ event: ev, eventId, sessionPartyId }: {
  event: SocialEventDTO;
  eventId: string;
  sessionPartyId: string;
}) {
  const qc = useQueryClient();
  const preferredCurrency = ev.eventCurrency ?? resolveRuntimeCurrency();
  const budgetLineQuery = useQuery({
    queryKey: ['social-budget-lines', eventId, sessionPartyId],
    queryFn: () => SocialEventsAPI.listBudgetLines(eventId),
  });
  const financeEntryQuery = useQuery({
    queryKey: ['social-finance-entries', eventId, sessionPartyId],
    queryFn: () => SocialEventsAPI.listFinanceEntries(eventId),
  });
  const financeSummaryQuery = useQuery({
    queryKey: ['social-finance-summary', eventId, sessionPartyId],
    queryFn: () => SocialEventsAPI.getFinanceSummary(eventId),
  });
  const [feedback, setFeedback] = useState<{ kind: 'success' | 'error'; message: string } | null>(null);
  const budgetLines = budgetLineQuery.data ?? [];
  const financeEntries = financeEntryQuery.data ?? [];
  const financeSummary = financeSummaryQuery.data ?? null;
  const financeSummaryUiState = financeSummary
    ? getSocialEventsFinanceSummaryUiState(financeSummary)
    : null;
  const initialBudgetLineFormState: BudgetLineFormState = {
    code: '',
    name: '',
    type: 'expense' as const,
    category: 'general',
    plannedAmount: '',
    notes: '',
  };
  const [budgetDraft, setBudgetDraft] = useState(initialBudgetLineFormState);
  const initialFinanceEntryFormState: FinanceEntryFormState = {
    budgetLineId: '',
    direction: 'expense' as const,
    source: 'manual',
    category: 'general',
    concept: '',
    amount: '',
    currency: preferredCurrency,
    status: 'posted' as const,
    externalRef: '',
    notes: '',
    occurredAt: toDateTimeInputValue(),
  };
  const [financeDraft, setFinanceDraft] = useState(initialFinanceEntryFormState);
  const initialContractDraftState: ContractDraftState = {
    kind: 'event_vendor_contract',
    counterparty: '',
    concept: '',
    amount: '',
    currency: preferredCurrency,
    status: 'pending' as const,
    notes: '',
  };
  const [contractDraft, setContractDraft] = useState(initialContractDraftState);
  const budgetAmountError = currencyAmountError(budgetDraft.plannedAmount);
  const contractAmountError = currencyAmountError(contractDraft.amount, true);
  const financeAmountError = currencyAmountError(financeDraft.amount, true);
  const contractRefs = Array.from(
    new Set(
      financeEntries
        .filter(
          (entry) =>
            (entry.efeSource === 'contract_commitment' || entry.efeSource === 'contract_payment')
            && Boolean(entry.efeExternalRef),
        )
        .map((entry) => String(entry.efeExternalRef)),
    ),
  );

  const createBudgetLineMutation = useMutation({
    mutationFn: ({ eventId }: { eventId: string }) => {
      const draft = budgetDraft;
      const plannedCents = parseOptionalPriceCents(draft.plannedAmount);
      if (!draft.name.trim()) throw new Error('Nombre de línea presupuestaria requerido.');
      if (plannedCents === null) throw new Error('Ingresa un presupuesto; usa 0 si aún no hay un monto previsto.');
      const payload: SocialEventBudgetLineDTO = {
        eblCode: draft.code.trim() || draft.name,
        eblName: draft.name.trim(),
        eblType: draft.type,
        eblCategory: draft.category.trim() || 'general',
        eblPlannedCents: plannedCents,
        eblActualCents: null,
        eblNotes: draft.notes.trim() || null,
      };
      return SocialEventsAPI.createBudgetLine(eventId, payload);
    },
    onSuccess: (_line, { eventId }) => {
      setBudgetDraft(initialBudgetLineFormState);
      void qc.invalidateQueries({ queryKey: ['social-budget-lines', eventId] });
      void qc.invalidateQueries({ queryKey: ['social-finance-summary', eventId] });
      setFeedback({ kind: 'success', message: 'Línea presupuestaria creada.' });
    },
    onError: (err: Error) => setFeedback({ kind: 'error', message: friendlyErrorMessage(err) }),
  });

  const seedBudgetTemplateMutation = useMutation({
    mutationFn: async ({ eventId, existingLines }: { eventId: string; existingLines: SocialEventBudgetLineDTO[] }) => {
      const existingCodes = new Set(
        existingLines.map((line) => String(line.eblCode ?? '').trim().toUpperCase()).filter(Boolean),
      );
      const missingLines = PROJECT_BUDGET_TEMPLATE.filter((line) => !existingCodes.has(line.code));
      for (const line of missingLines) {
        await SocialEventsAPI.createBudgetLine(eventId, {
          eblCode: line.code,
          eblName: line.name,
          eblType: line.type,
          eblCategory: line.category,
          eblPlannedCents: 0,
          eblActualCents: null,
          eblNotes: 'Creado automáticamente desde plantilla PM.',
        });
      }
      return missingLines.length;
    },
    onSuccess: (createdCount, { eventId }) => {
      void qc.invalidateQueries({ queryKey: ['social-budget-lines', eventId] });
      void qc.invalidateQueries({ queryKey: ['social-finance-summary', eventId] });
      setFeedback({
        kind: 'success',
        message:
          createdCount > 0
            ? `Plantilla PM aplicada (${createdCount} líneas nuevas).`
            : 'La plantilla PM ya estaba aplicada.',
      });
    },
    onError: (err: Error) => setFeedback({ kind: 'error', message: friendlyErrorMessage(err) }),
  });

  const createContractCommitmentMutation = useMutation({
    mutationFn: async ({ eventId }: { eventId: string }) => {
      const draft = contractDraft;
      const amountCents = parseOptionalPriceCents(draft.amount);
      if (!draft.concept.trim()) throw new Error('Concepto de contrato requerido.');
      if (amountCents === null || amountCents <= 0) throw new Error('El monto del contrato debe ser mayor que cero.');
      const currency = draft.currency.trim().toUpperCase() || preferredCurrency;
      const contractResponse = await ContractsAPI.create({
        kind: draft.kind.trim() || 'event_vendor_contract',
        eventId,
        counterparty: draft.counterparty.trim() || null,
        concept: draft.concept.trim(),
        amountCents,
        currency,
        notes: draft.notes.trim() || null,
        metadata: {
          module: 'social_events',
          flow: 'project_contracting',
          createdAt: new Date().toISOString(),
        },
      });
      await SocialEventsAPI.createFinanceEntry(eventId, {
        efeBudgetLineId: null,
        efeDirection: 'expense',
        efeSource: 'contract_commitment',
        efeCategory: 'contracting',
        efeConcept: draft.concept.trim(),
        efeAmountCents: amountCents,
        efeCurrency: currency,
        efeStatus: draft.status,
        efeExternalRef: contractResponse.id,
        efeNotes: draft.notes.trim() || null,
        efeOccurredAt: new Date().toISOString(),
      });
      return contractResponse.id;
    },
    onSuccess: (contractId, { eventId }) => {
      setContractDraft(initialContractDraftState);
      void qc.invalidateQueries({ queryKey: ['social-finance-entries', eventId] });
      void qc.invalidateQueries({ queryKey: ['social-budget-lines', eventId] });
      void qc.invalidateQueries({ queryKey: ['social-finance-summary', eventId] });
      setFeedback({
        kind: 'success',
        message: `Contrato creado y compromiso registrado (ID ${contractId}).`,
      });
    },
    onError: (err: Error) => setFeedback({ kind: 'error', message: friendlyErrorMessage(err) }),
  });

  const downloadContractPdfMutation = useMutation({
    mutationFn: ({ contractId }: { contractId: string }) => ContractsAPI.downloadPdf(contractId),
    onSuccess: (blob, { contractId }) => {
      const url = URL.createObjectURL(blob);
      const link = document.createElement('a');
      link.href = url;
      link.download = `contrato-${contractId}.pdf`;
      link.click();
      URL.revokeObjectURL(url);
      setFeedback({ kind: 'success', message: `PDF de contrato ${contractId} descargado.` });
    },
    onError: (err: Error) => setFeedback({ kind: 'error', message: friendlyErrorMessage(err) }),
  });

  const createFinanceEntryMutation = useMutation({
    mutationFn: ({ eventId }: { eventId: string }) => {
      const draft = financeDraft;
      const amountCents = parseOptionalPriceCents(draft.amount);
      if (!draft.concept.trim()) throw new Error('Concepto contable requerido.');
      if (amountCents === null || amountCents <= 0) throw new Error('El monto debe ser mayor que cero.');
      const payload: SocialEventFinanceEntryDTO = {
        efeBudgetLineId: draft.budgetLineId.trim() || null,
        efeDirection: draft.direction,
        efeSource: draft.source.trim() || 'manual',
        efeCategory: draft.category.trim() || 'general',
        efeConcept: draft.concept.trim(),
        efeAmountCents: amountCents,
        efeCurrency: draft.currency.trim().toUpperCase() || preferredCurrency,
        efeStatus: draft.status,
        efeExternalRef: draft.externalRef.trim() || null,
        efeNotes: draft.notes.trim() || null,
        efeOccurredAt: toUtcIso(draft.occurredAt),
      };
      return SocialEventsAPI.createFinanceEntry(eventId, payload);
    },
    onSuccess: (_entry, { eventId }) => {
      setFinanceDraft(initialFinanceEntryFormState);
      void qc.invalidateQueries({ queryKey: ['social-finance-entries', eventId] });
      void qc.invalidateQueries({ queryKey: ['social-budget-lines', eventId] });
      void qc.invalidateQueries({ queryKey: ['social-finance-summary', eventId] });
      setFeedback({ kind: 'success', message: 'Asiento contable registrado.' });
    },
    onError: (err: Error) => setFeedback({ kind: 'error', message: friendlyErrorMessage(err) }),
  });

  const exportEventFinanceCsv = ({
    event,
    budgetLines,
    financeEntries,
    financeSummary,
  }: {
    event: SocialEventDTO;
    budgetLines: SocialEventBudgetLineDTO[];
    financeEntries: SocialEventFinanceEntryDTO[];
    financeSummary: SocialEventFinanceSummaryDTO | null;
  }) => {
    const eventId = event.eventId ? String(event.eventId) : '';
    if (!eventId) return;
    try {
      const rows = buildEventFinanceCsvRows(event, budgetLines, financeEntries, financeSummary);
      const safeTitle = event.eventTitle.toLowerCase().replace(/[^a-z0-9]+/g, '-').replace(/(^-|-$)/g, '');
      const filename = `reporte-financiero-${safeTitle || 'evento'}-${eventId}-${Date.now()}.csv`;
      downloadCsvFile(filename, rows);
      setFeedback({ kind: 'success', message: `Reporte CSV exportado para ${event.eventTitle}.` });
    } catch (error) {
      setFeedback({ kind: 'error', message: friendlyErrorMessage(error, 'No se pudo exportar el reporte financiero.') });
    }
  };

  return (
    <Stack spacing={1.5}>
      {feedback && (
        <Alert severity={feedback.kind} onClose={() => setFeedback(null)}>
          {feedback.message}
        </Alert>
      )}
      {typeof ev.eventBudgetCents === 'number' && (
        <Typography>Presupuesto general: {formatMoney(ev.eventBudgetCents, preferredCurrency)}</Typography>
      )}
      <Stack spacing={1}>
        <Typography variant="subtitle2" fontWeight={700}>Finanzas del evento</Typography>
        {financeSummaryQuery.isLoading ? (
          <Typography variant="body2" color="text.secondary">Calculando resumen financiero...</Typography>
        ) : financeSummaryQuery.error ? (
          <Alert severity="warning">No se pudo cargar el resumen financiero.</Alert>
        ) : financeSummary ? (
          <Stack spacing={1}>
            <Stack direction="row" spacing={1} flexWrap="wrap">
              {financeSummaryUiState?.metrics.map((metric) => (
                <Chip
                  key={metric.key}
                  size="small"
                  label={`${metric.label}: ${
                    metric.valueType === 'percent'
                      ? formatPercent(metric.value)
                      : formatMoney(metric.value, financeSummary.efsCurrency)
                  }`}
                  color={metric.color}
                  variant={metric.variant}
                />
              ))}
            </Stack>
            {financeSummaryUiState?.omittedEmptyDetailSummary && (
              <Typography variant="caption" color="text.secondary">
                {financeSummaryUiState.omittedEmptyDetailSummary}
              </Typography>
            )}
            <Stack direction="row" spacing={1}>
              <Button
                size="small"
                variant="outlined"
                disabled={
                  budgetLineQuery.data == null ||
                  financeEntryQuery.data == null ||
                  Boolean(budgetLineQuery.error) ||
                  Boolean(financeEntryQuery.error)
                }
                onClick={() =>
                  exportEventFinanceCsv({
                    event: ev,
                    budgetLines,
                    financeEntries,
                    financeSummary,
                  })
                }
              >
                Exportar CSV
              </Button>
            </Stack>
          </Stack>
        ) : null}

        <Typography variant="body2" fontWeight={700}>Líneas de presupuesto</Typography>
        {budgetLineQuery.error ? (
          <Alert severity="warning">No se pudieron cargar las líneas presupuestarias.</Alert>
        ) : budgetLines.length === 0 ? (
          <Typography variant="body2" color="text.secondary">Aún no hay líneas de presupuesto.</Typography>
        ) : (
          <Stack spacing={0.75}>
            {budgetLines.map((line) => (
              <Stack key={line.eblId ?? line.eblCode} direction="row" spacing={1} alignItems="center" flexWrap="wrap">
                <Chip size="small" label={`${line.eblCode} · ${line.eblType}`} />
                <Typography variant="caption" color="text.secondary">
                  Plan: {formatMoney(line.eblPlannedCents, preferredCurrency)} · Real: {formatMoney(line.eblActualCents ?? 0, preferredCurrency)}
                </Typography>
              </Stack>
            ))}
          </Stack>
        )}

        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
          <TextField
            label="Nombre línea"
            size="small"
            value={budgetDraft.name}
            onChange={(e) => setBudgetDraft({ ...budgetDraft, name: e.target.value })}
            sx={{ flex: 1 }}
          />
          <TextField
            label="Código"
            size="small"
            value={budgetDraft.code}
            onChange={(e) => setBudgetDraft({ ...budgetDraft, code: e.target.value })}
            sx={{ width: 130 }}
          />
          <TextField
            select
            label="Tipo"
            size="small"
            value={budgetDraft.type}
            onChange={(e) => setBudgetDraft({ ...budgetDraft, type: e.target.value as 'income' | 'expense' })}
            sx={{ width: 120 }}
          >
            <MenuItem value="expense">Gasto</MenuItem>
            <MenuItem value="income">Ingreso</MenuItem>
          </TextField>
          <TextField
            label="Categoría"
            select
            size="small"
            value={budgetDraft.category}
            onChange={(e) => setBudgetDraft({ ...budgetDraft, category: e.target.value })}
            sx={{ width: 140 }}
          >
            {BUDGET_CATEGORY_OPTIONS.map((option) => (
              <MenuItem key={option} value={option}>
                {option}
              </MenuItem>
            ))}
          </TextField>
          <TextField
            label={`Plan (${preferredCurrency})`}
            size="small"
            inputProps={{ inputMode: 'decimal', maxLength: 32 }}
            error={Boolean(budgetAmountError)}
            helperText={budgetAmountError ?? 'Hasta dos decimales, por ejemplo 25,50.'}
            value={budgetDraft.plannedAmount}
            onChange={(e) => setBudgetDraft({ ...budgetDraft, plannedAmount: e.target.value })}
            sx={{ width: 150 }}
          />
          <Button
            variant="outlined"
            size="small"
            onClick={() => eventId && createBudgetLineMutation.mutate({ eventId })}
            disabled={createBudgetLineMutation.isPending || !eventId}
          >
            Agregar línea
          </Button>
          <Button
            variant="text"
            size="small"
            onClick={() => eventId && seedBudgetTemplateMutation.mutate({ eventId, existingLines: budgetLines })}
            disabled={seedBudgetTemplateMutation.isPending || !eventId}
          >
            Plantilla PM
          </Button>
        </Stack>

        <Divider />

        <Typography variant="body2" fontWeight={700}>Contratos y compromisos</Typography>
        {contractRefs.length === 0 ? (
          <Typography variant="body2" color="text.secondary">
            Aún no hay contratos vinculados.
          </Typography>
        ) : (
          <Stack spacing={0.75}>
            {contractRefs.map((contractId) => (
              <Stack key={contractId} direction="row" spacing={1} alignItems="center" flexWrap="wrap">
                <Chip size="small" label={`Contrato ${contractId}`} />
                <Button
                  size="small"
                  variant="outlined"
                  onClick={() => downloadContractPdfMutation.mutate({ contractId })}
                  disabled={downloadContractPdfMutation.isPending}
                >
                  PDF
                </Button>
                <Button
                  size="small"
                  variant="text"
                  onClick={() =>
                    setFinanceDraft({
                      ...financeDraft,
                      source: 'contract_payment',
                      direction: 'expense',
                      category: 'contracting',
                      externalRef: contractId,
                      concept: financeDraft.concept || `Pago contrato ${contractId}`,
                    })
                  }
                >
                  Registrar pago
                </Button>
              </Stack>
            ))}
          </Stack>
        )}

        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
          <TextField
            label="Tipo de contrato"
            size="small"
            value={contractDraft.kind}
            onChange={(e) =>
              setContractDraft({ ...contractDraft, kind: e.target.value })
            }
            sx={{ minWidth: 180 }}
          />
          <TextField
            label="Contraparte"
            size="small"
            value={contractDraft.counterparty}
            onChange={(e) =>
              setContractDraft({ ...contractDraft, counterparty: e.target.value })
            }
            sx={{ flex: 1 }}
          />
          <TextField
            label="Concepto"
            size="small"
            value={contractDraft.concept}
            onChange={(e) =>
              setContractDraft({ ...contractDraft, concept: e.target.value })
            }
            sx={{ flex: 1 }}
          />
        </Stack>

        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
          <TextField
            label={`Monto (${contractDraft.currency.trim().toUpperCase() || preferredCurrency})`}
            size="small"
            inputProps={{ inputMode: 'decimal', maxLength: 32 }}
            error={Boolean(contractAmountError)}
            helperText={contractAmountError ?? 'Hasta dos decimales, por ejemplo 25,50.'}
            value={contractDraft.amount}
            onChange={(e) =>
              setContractDraft({ ...contractDraft, amount: e.target.value })
            }
            sx={{ width: 170 }}
          />
          <TextField
            label="Moneda"
            size="small"
            value={contractDraft.currency}
            onChange={(e) =>
              setContractDraft({ ...contractDraft, currency: e.target.value.toUpperCase() })
            }
            sx={{ width: 110 }}
          />
          <TextField
            select
            label="Estado compromiso"
            size="small"
            value={contractDraft.status}
            onChange={(e) =>
              setContractDraft({
                ...contractDraft,
                status: e.target.value as ContractDraftState['status'],
              })
            }
            sx={{ width: 180 }}
          >
            <MenuItem value="pending">Pendiente</MenuItem>
            <MenuItem value="draft">Borrador</MenuItem>
            <MenuItem value="posted">Publicado</MenuItem>
          </TextField>
          <TextField
            label="Notas"
            size="small"
            value={contractDraft.notes}
            onChange={(e) =>
              setContractDraft({ ...contractDraft, notes: e.target.value })
            }
            sx={{ flex: 1 }}
          />
          <Button
            variant="contained"
            size="small"
            onClick={() => eventId && createContractCommitmentMutation.mutate({ eventId })}
            disabled={createContractCommitmentMutation.isPending || !eventId}
          >
            Crear contrato
          </Button>
        </Stack>

        <Typography variant="body2" fontWeight={700}>Asientos contables</Typography>
        {financeEntryQuery.error ? (
          <Alert severity="warning">No se pudieron cargar los asientos contables.</Alert>
        ) : financeEntries.length === 0 ? (
          <Typography variant="body2" color="text.secondary">Sin movimientos aún.</Typography>
        ) : (
          <Stack spacing={0.75}>
            {financeEntries.slice(0, 8).map((entry) => (
              <Stack key={entry.efeId ?? `${entry.efeConcept}-${entry.efeOccurredAt}`} direction="row" spacing={1} alignItems="center" flexWrap="wrap">
                <Chip size="small" label={`${entry.efeDirection} · ${entry.efeSource}`} variant="outlined" />
                <Typography variant="caption" color="text.secondary">
                  {formatDateTimeForUser(entry.efeOccurredAt)} · {entry.efeConcept} · {formatMoney(entry.efeAmountCents, entry.efeCurrency)} · {entry.efeStatus}
                  {entry.efeExternalRef ? ` · Ref: ${entry.efeExternalRef}` : ''}
                </Typography>
              </Stack>
            ))}
          </Stack>
        )}

        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
          <TextField
            select
            label="Línea presupuesto"
            size="small"
            value={financeDraft.budgetLineId}
            onChange={(e) => setFinanceDraft({ ...financeDraft, budgetLineId: e.target.value })}
            sx={{ minWidth: 180 }}
          >
            <MenuItem value="">Sin línea</MenuItem>
            {budgetLines.map((line) => (
              <MenuItem key={line.eblId ?? line.eblCode} value={line.eblId ?? ''}>
                {line.eblCode} · {line.eblName}
              </MenuItem>
            ))}
          </TextField>
          <TextField
            select
            label="Fuente"
            size="small"
            value={financeDraft.source}
            onChange={(e) => setFinanceDraft({
              ...financeDraft,
              source: e.target.value,
              direction:
                FINANCE_SOURCE_OPTIONS.find((opt) => opt.value === e.target.value)?.direction ?? financeDraft.direction,
              category:
                FINANCE_SOURCE_OPTIONS.find((opt) => opt.value === e.target.value)?.category ?? financeDraft.category,
            })}
            sx={{ minWidth: 210 }}
          >
            {FINANCE_SOURCE_OPTIONS.map((option) => (
              <MenuItem key={option.value} value={option.value}>
                {option.label}
              </MenuItem>
            ))}
          </TextField>
          <TextField
            select
            label="Dirección"
            size="small"
            value={financeDraft.direction}
            onChange={(e) => setFinanceDraft({ ...financeDraft, direction: e.target.value as 'income' | 'expense' })}
            sx={{ width: 130 }}
          >
            <MenuItem value="expense">Gasto</MenuItem>
            <MenuItem value="income">Ingreso</MenuItem>
          </TextField>
          <TextField
            select
            label="Estado"
            size="small"
            value={financeDraft.status}
            onChange={(e) => setFinanceDraft({
              ...financeDraft,
              status: e.target.value as FinanceEntryFormState['status'],
            })}
            sx={{ width: 130 }}
          >
            {FINANCE_STATUS_OPTIONS.map((option) => (
              <MenuItem key={option.value} value={option.value}>
                {option.label}
              </MenuItem>
            ))}
          </TextField>
        </Stack>
        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
          <TextField
            select
            label="Categoría"
            size="small"
            value={financeDraft.category}
            onChange={(e) => setFinanceDraft({ ...financeDraft, category: e.target.value })}
            sx={{ minWidth: 150 }}
          >
            {BUDGET_CATEGORY_OPTIONS.map((option) => (
              <MenuItem key={option} value={option}>
                {option}
              </MenuItem>
            ))}
          </TextField>
          <TextField
            label="Concepto"
            size="small"
            value={financeDraft.concept}
            onChange={(e) => setFinanceDraft({ ...financeDraft, concept: e.target.value })}
            sx={{ flex: 1 }}
          />
          <TextField
            label="Referencia externa"
            size="small"
            value={financeDraft.externalRef}
            onChange={(e) => setFinanceDraft({ ...financeDraft, externalRef: e.target.value })}
            sx={{ flex: 1 }}
          />
        </Stack>
        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
          <TextField
            label={`Monto (${financeDraft.currency.trim().toUpperCase() || preferredCurrency})`}
            size="small"
            inputProps={{ inputMode: 'decimal', maxLength: 32 }}
            error={Boolean(financeAmountError)}
            helperText={financeAmountError ?? 'Hasta dos decimales, por ejemplo 25,50.'}
            value={financeDraft.amount}
            onChange={(e) => setFinanceDraft({ ...financeDraft, amount: e.target.value })}
            sx={{ width: 160 }}
          />
          <TextField
            label="Moneda"
            size="small"
            value={financeDraft.currency}
            onChange={(e) => setFinanceDraft({ ...financeDraft, currency: e.target.value.toUpperCase() })}
            sx={{ width: 110 }}
          />
          <TextField
            label="Ocurrió en"
            size="small"
            type="datetime-local"
            value={financeDraft.occurredAt}
            onChange={(e) => setFinanceDraft({ ...financeDraft, occurredAt: e.target.value })}
            InputLabelProps={{ shrink: true }}
            sx={{ minWidth: 210 }}
          />
          <TextField
            label="Notas"
            size="small"
            value={financeDraft.notes}
            onChange={(e) => setFinanceDraft({ ...financeDraft, notes: e.target.value })}
            sx={{ flex: 1 }}
          />
          <Button
            variant="contained"
            size="small"
            onClick={() => eventId && createFinanceEntryMutation.mutate({ eventId })}
            disabled={createFinanceEntryMutation.isPending || !eventId}
          >
            Registrar
          </Button>
        </Stack>
      </Stack>
    </Stack>
  );
}
