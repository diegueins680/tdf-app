import { useEffect, useMemo, useRef, useState } from 'react';
import AddCircleIcon from '@mui/icons-material/AddCircle';
import DescriptionIcon from '@mui/icons-material/Description';
import PrintIcon from '@mui/icons-material/Print';
import RefreshIcon from '@mui/icons-material/Refresh';
import RemoveCircleOutlineIcon from '@mui/icons-material/RemoveCircleOutline';
import {
  Alert,
  Autocomplete,
  Box,
  Button,
  Card,
  CardContent,
  Checkbox,
  FormControlLabel,
  Chip,
  Divider,
  Grid,
  MenuItem,
  Stack,
  Table,
  TableBody,
  TableCell,
  TableHead,
  TableRow,
  TextField,
  Typography,
} from '@mui/material';
import { createFilterOptions } from '@mui/material/Autocomplete';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import {
  Invoices,
  forgetInvoiceIssueAttempt,
  invoiceIssueFingerprint,
  invoiceIssueSettled,
  nextInvoiceIssueAttempt,
  type GenerateSessionInvoiceInput,
  type GenerateSessionInvoiceResponse,
  type InvoiceDTO,
  type InvoiceIssueAttempt,
} from '../api/invoices';
import { Sessions, type SessionDTO } from '../api/sessions';
import type { PartySelectorOption } from '../api/partySelector';
import { friendlyErrorMessage } from '../api/errorMessage';
import { PartySelector } from './party-selector/PartySelector';
import LazyPaginatedList from './LazyPaginatedList';
import { useCurrency } from '../contexts/CurrencyContext';
import { useLocalePreferences } from '../contexts/LocalePreferencesContext';
import { formatDateTime } from '../utils/formatters';

interface InvoiceLineDraft {
  id: string;
  description: string;
  quantity: string;
  unitAmount: string;
  taxBps: string;
  sriCode: string;
  sriAuxiliaryCode: string;
  sriAdditionalInfo: string;
  sriIvaCode: string;
}

const TAX_RATE_OPTIONS = [
  { value: '0', label: '0% (IVA 0)' },
  { value: '500', label: '5% (IVA 5)' },
  { value: '1500', label: '15% (IVA 15)' },
] as const;

const sessionFilterOptions = createFilterOptions<SessionDTO>({
  stringify: (option) =>
    [
      option.sessionId,
      option.sService,
      option.sStatus,
      option.sBookingRef,
      option.sClientPartyRef,
      option.sEngineerRef,
    ]
      .filter(Boolean)
      .join(' ')
      .toLowerCase(),
});

const makeLineDraft = (description = ''): InvoiceLineDraft => ({
  id: `${Date.now()}-${Math.random().toString(36).slice(2, 8)}`,
  description,
  quantity: '1',
  unitAmount: '',
  taxBps: '0',
  sriCode: '',
  sriAuxiliaryCode: '',
  sriAdditionalInfo: '',
  sriIvaCode: '',
});

const parsePositiveInteger = (raw: string | null | undefined): number | null => {
  const trimmed = raw?.trim() ?? '';
  if (!/^\d+$/.test(trimmed)) return null;
  const parsed = Number.parseInt(trimmed, 10);
  return Number.isSafeInteger(parsed) && parsed > 0 ? parsed : null;
};

const sessionLabel = (session: SessionDTO, locale: string, timezone: string) => {
  const customer = session.sClientPartyRef ? 'Cliente vinculado' : 'Sin cliente';
  return `${formatDateTime(session.sStartAt, { locale, timeZone: timezone })} · ${session.sService} · ${customer}`;
};

const toOptionalText = (value: string): string | undefined => {
  const trimmed = value.trim();
  return trimmed === '' ? undefined : trimmed;
};

const normalizeLineDraft = (line: InvoiceLineDraft): GenerateSessionInvoiceInput['lineItems'][number] => {
  const description = line.description.trim();
  if (!description) {
    throw new Error('Cada línea necesita una descripción.');
  }
  const quantity = Number.parseInt(line.quantity.trim(), 10);
  if (!Number.isSafeInteger(quantity) || quantity <= 0) {
    throw new Error(`Cantidad inválida para "${description}".`);
  }
  const unitAmount = Number.parseFloat(line.unitAmount.trim().replace(',', '.'));
  if (Number.isNaN(unitAmount) || unitAmount < 0) {
    throw new Error(`Monto inválido para "${description}".`);
  }
  const taxBps = Number.parseInt(line.taxBps.trim(), 10);
  if (!Number.isSafeInteger(taxBps) || taxBps < 0) {
    throw new Error(`IVA inválido para "${description}".`);
  }
  return {
    description,
    quantity,
    unitCents: Math.round(unitAmount * 100),
    taxBps,
    sriCode: toOptionalText(line.sriCode),
    sriAuxiliaryCode: toOptionalText(line.sriAuxiliaryCode),
    sriAdditionalInfo: toOptionalText(line.sriAdditionalInfo),
    sriIvaCode: toOptionalText(line.sriIvaCode),
  };
};

const isSriError = (value: GenerateSessionInvoiceResponse['sri']): value is { ok: false; error: string } =>
  typeof value === 'object' && value != null && 'error' in value;

export default function SessionInvoiceGeneratorCard() {
  const { currency: preferredCurrency, locale, timezone } = useLocalePreferences();
  const { formatMoney } = useCurrency();
  const qc = useQueryClient();
  const [sessionInput, setSessionInput] = useState('');
  const [selectedSession, setSelectedSession] = useState<SessionDTO | null>(null);
  const [selectedCustomer, setSelectedCustomer] = useState<PartySelectorOption | null>(null);
  const [currency, setCurrency] = useState(preferredCurrency);
  const [invoiceNumber, setInvoiceNumber] = useState('');
  const [notes, setNotes] = useState('');
  const [certificatePassword, setCertificatePassword] = useState('');
  const [generateReceipt, setGenerateReceipt] = useState(false);
  const [issueSri, setIssueSri] = useState(true);
  const [formError, setFormError] = useState<string | null>(null);
  const [result, setResult] = useState<GenerateSessionInvoiceResponse | null>(null);
  const [lines, setLines] = useState<InvoiceLineDraft[]>([makeLineDraft()]);

  const sessionsQuery = useQuery({
    queryKey: ['sessions', 'invoice-generator'],
    queryFn: () => Sessions.list({ page: 1, pageSize: 100 }),
    staleTime: 5 * 60 * 1000,
  });

  const sessionInvoicesQuery = useQuery<InvoiceDTO[]>({
    queryKey: ['session-invoices', selectedSession?.sessionId ?? 'none'],
    queryFn: () => Invoices.listBySession(selectedSession?.sessionId ?? ''),
    enabled: Boolean(selectedSession?.sessionId),
  });

  useEffect(() => {
    if (!selectedSession) return;
    setLines((current) => {
      if (current.length !== 1) return current;
      const first = current[0];
      if (!first) return current;
      if (first.description.trim() || first.unitAmount.trim()) return current;
      return [
        {
          ...first,
          description: selectedSession.sService,
          sriAdditionalInfo: selectedSession.sNotes ?? selectedSession.sService,
        },
      ];
    });
    setResult(null);
    setFormError(null);
  }, [selectedSession]);

  // PAY-INVOICE-ISSUE-001: one idempotency key per distinct request. Resubmitting
  // the same request (after a timeout or a double click) reuses the key, so the
  // server replays its answer instead of issuing a second SRI invoice; any edit
  // gets a new key. The certificate password is not part of the fingerprint.
  const issueAttempt = useRef<InvoiceIssueAttempt | null>(null);
  // Set when a request failed while an SRI attempt is still unresolved (for
  // example 409 because the first request never stored its answer), so the
  // verified "new attempt" action is reachable from the error as well.
  const [unresolvedAfterError, setUnresolvedAfterError] = useState(false);
  // After the verified reset, a submission of that same invoice request tells
  // the server that staff checked the SRI portal, so it may issue even though
  // an earlier attempt for it is unresolved (the server refuses otherwise).
  // The verification is bound to the request fingerprint it was given for, so
  // it never applies to another session or an edited invoice.
  const portalVerifiedFingerprint = useRef<string | null>(null);
  const startNewIssueAttempt = () => {
    portalVerifiedFingerprint.current = issueAttempt.current?.fingerprint ?? null;
    forgetInvoiceIssueAttempt(issueAttempt.current);
    issueAttempt.current = null;
    setUnresolvedAfterError(false);
    setResult(null);
    setFormError(null);
  };
  const idempotencyKeyFor = (sessionId: string, payload: GenerateSessionInvoiceInput) => {
    issueAttempt.current = nextInvoiceIssueAttempt(issueAttempt.current, sessionId, payload, () => crypto.randomUUID());
    return issueAttempt.current.key;
  };

  const generateMutation = useMutation<GenerateSessionInvoiceResponse, Error, GenerateSessionInvoiceInput>({
    mutationFn: async (payload) => {
      if (!selectedSession?.sessionId) {
        throw new Error('Selecciona una sesión.');
      }
      return Invoices.generateForSession(selectedSession.sessionId, payload);
    },
    onSuccess: async (response) => {
      // Keep the key after an uncertain SRI outcome: the portal may have issued
      // the document, so resubmitting must replay rather than issue again.
      setUnresolvedAfterError(false);
      portalVerifiedFingerprint.current = null;
      if (invoiceIssueSettled(response)) {
        forgetInvoiceIssueAttempt(issueAttempt.current);
        issueAttempt.current = null;
      }
      setResult(response);
      setFormError(null);
      await qc.invalidateQueries({ queryKey: ['session-invoices', selectedSession?.sessionId ?? 'none'] });
    },
    onError: (error, payload) => {
      setFormError(friendlyErrorMessage(error));
      // Keep the key for ordinary retries; offer the verified reset only for
      // a request that issues to SRI.
      setUnresolvedAfterError(issueAttempt.current !== null && payload.issueSri !== false);
    },
  });

  const handleGenerate = () => {
    if (!selectedSession) {
      setFormError('Selecciona una sesión antes de generar la factura.');
      return;
    }
    if (lines.length === 0) {
      setFormError('Agrega al menos una línea a la factura.');
      return;
    }
    const sessionCustomerId = parsePositiveInteger(selectedSession.sClientPartyRef);
    if (!selectedCustomer && sessionCustomerId == null) {
      setFormError('La sesión no tiene un cliente numérico. Selecciona el contacto facturable.');
      return;
    }

    try {
      const payload: GenerateSessionInvoiceInput = {
        customerId: selectedCustomer?.partyId ?? undefined,
        currency: toOptionalText(currency) ?? preferredCurrency,
        number: toOptionalText(invoiceNumber),
        notes: toOptionalText(notes),
        lineItems: lines.map(normalizeLineDraft),
        generateReceipt,
        issueSri,
        certificatePassword: toOptionalText(certificatePassword),
      };
      payload.idempotencyKey = idempotencyKeyFor(selectedSession.sessionId, payload);
      if (
        portalVerifiedFingerprint.current !== null &&
        portalVerifiedFingerprint.current === invoiceIssueFingerprint(selectedSession.sessionId, payload)
      ) {
        payload.sriPortalVerified = true;
      }
      setFormError(null);
      setResult(null);
      generateMutation.mutate(payload);
    } catch (error) {
      setFormError(error instanceof Error ? error.message : String(error));
    }
  };

  const totalPreview = useMemo(
    () =>
      lines.reduce((sum, line) => {
        const quantity = Number.parseInt(line.quantity.trim(), 10);
        const unitAmount = Number.parseFloat(line.unitAmount.trim().replace(',', '.'));
        if (!Number.isFinite(quantity) || quantity <= 0 || Number.isNaN(unitAmount) || unitAmount < 0) return sum;
        return sum + quantity * unitAmount;
      }, 0),
    [lines],
  );

  return (
    <Card variant="outlined">
      <CardContent>
        <Stack direction="row" alignItems="center" justifyContent="space-between" sx={{ mb: 2 }}>
          <Box>
            <Typography variant="h6">Facturar sesión</Typography>
            <Typography variant="body2" color="text.secondary">
              Genera la factura interna y, si corresponde, la emite en SRI usando OpenClaw.
            </Typography>
          </Box>
          <Button
            startIcon={<RefreshIcon />}
            variant="outlined"
            onClick={() => {
              void sessionsQuery.refetch();
              if (selectedSession?.sessionId) {
                void sessionInvoicesQuery.refetch();
              }
            }}
            disabled={sessionsQuery.isFetching || sessionInvoicesQuery.isFetching}
          >
            Refrescar
          </Button>
        </Stack>

        <Grid container spacing={2}>
          <Grid item xs={12}>
            <Autocomplete
              options={sessionsQuery.data?.items ?? []}
              loading={sessionsQuery.isFetching}
              value={selectedSession}
              onChange={(_, value) => setSelectedSession(value)}
              inputValue={sessionInput}
              onInputChange={(_, value) => setSessionInput(value)}
              filterOptions={sessionFilterOptions}
              getOptionLabel={(option) => sessionLabel(option, locale, timezone)}
              isOptionEqualToValue={(option, value) => option.sessionId === value.sessionId}
              renderInput={(params) => (
                <TextField
                  {...params}
                  label="Sesión"
                  placeholder="Busca por servicio, cliente, booking o UUID"
                  helperText="Se cargan las 100 sesiones más recientes."
                />
              )}
            />
          </Grid>

          {selectedSession && (
            <Grid item xs={12}>
              <Stack direction={{ xs: 'column', md: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
                <Chip label={`UUID ${selectedSession.sessionId.slice(0, 8)}…`} />
                <Chip label={selectedSession.sStatus} color="info" variant="outlined" />
                <Chip label={selectedSession.sService} variant="outlined" />
                <Chip label={`Inicio ${formatDateTime(selectedSession.sStartAt, { locale, timeZone: timezone })}`} variant="outlined" />
                {selectedSession.sClientPartyRef ? (
                  <Chip label="Cliente vinculado a la sesión" color="success" variant="outlined" />
                ) : (
                  <Chip label="Sin cliente en sesión" color="warning" variant="outlined" />
                )}
              </Stack>
            </Grid>
          )}

          <Grid item xs={12} md={6}>
            <PartySelector
              value={selectedCustomer}
              onChange={setSelectedCustomer}
              field={{ label: 'Cliente facturable (opcional)', helperText: 'Si lo dejas vacío, se usará el cliente vinculado a la sesión.' }}
              search={{ context: 'billing_contact', kind: 'any', accountOnly: false }}
            />
          </Grid>
          <Grid item xs={12} md={3}>
            <TextField
              label="Moneda"
              fullWidth
              value={currency}
              onChange={(event) => setCurrency(event.target.value.toUpperCase())}
            />
          </Grid>
          <Grid item xs={12} md={3}>
            <TextField
              label="Número interno (opcional)"
              fullWidth
              value={invoiceNumber}
              onChange={(event) => setInvoiceNumber(event.target.value)}
            />
          </Grid>
          <Grid item xs={12}>
            <TextField
              label="Notas internas"
              fullWidth
              multiline
              minRows={2}
              value={notes}
              onChange={(event) => setNotes(event.target.value)}
            />
          </Grid>
        </Grid>

        <Divider sx={{ my: 2 }} />

        <Stack spacing={2}>
          <Stack direction="row" alignItems="center" justifyContent="space-between">
            <Box>
              <Typography variant="subtitle1">Líneas de factura</Typography>
              <Typography variant="body2" color="text.secondary">
                Cada línea se transforma en producto si no existe en el SRI.
              </Typography>
            </Box>
            <Button
              startIcon={<AddCircleIcon />}
              onClick={() => setLines((current) => [...current, makeLineDraft(selectedSession?.sService ?? '')])}
            >
              Agregar línea
            </Button>
          </Stack>

          {lines.map((line, index) => (
            <Box
              key={line.id}
              sx={{ border: (theme) => `1px solid ${theme.palette.divider}`, borderRadius: 2, p: 2 }}
            >
              <Stack direction="row" alignItems="center" justifyContent="space-between" sx={{ mb: 1.5 }}>
                <Typography variant="subtitle2">Línea #{index + 1}</Typography>
                <Button
                  color="inherit"
                  startIcon={<RemoveCircleOutlineIcon />}
                  onClick={() => setLines((current) => current.filter((item) => item.id !== line.id))}
                  disabled={lines.length === 1}
                >
                  Quitar
                </Button>
              </Stack>
              <Grid container spacing={2}>
                <Grid item xs={12} md={6}>
                  <TextField
                    label="Descripción"
                    fullWidth
                    value={line.description}
                    onChange={(event) =>
                      setLines((current) =>
                        current.map((item) =>
                          item.id === line.id ? { ...item, description: event.target.value } : item,
                        ),
                      )
                    }
                  />
                </Grid>
                <Grid item xs={12} md={2}>
                  <TextField
                    label="Cantidad"
                    fullWidth
                    value={line.quantity}
                    onChange={(event) =>
                      setLines((current) =>
                        current.map((item) =>
                          item.id === line.id ? { ...item, quantity: event.target.value } : item,
                        ),
                      )
                    }
                  />
                </Grid>
                <Grid item xs={12} md={2}>
                  <TextField
                    label={`Unitario ${currency || preferredCurrency}`}
                    fullWidth
                    value={line.unitAmount}
                    onChange={(event) =>
                      setLines((current) =>
                        current.map((item) =>
                          item.id === line.id ? { ...item, unitAmount: event.target.value } : item,
                        ),
                      )
                    }
                    placeholder="75.00"
                  />
                </Grid>
                <Grid item xs={12} md={2}>
                  <TextField
                    label="IVA"
                    select
                    fullWidth
                    value={line.taxBps}
                    onChange={(event) =>
                      setLines((current) =>
                        current.map((item) =>
                          item.id === line.id ? { ...item, taxBps: event.target.value } : item,
                        ),
                      )
                    }
                  >
                    {TAX_RATE_OPTIONS.map((option) => (
                      <MenuItem key={option.value} value={option.value}>
                        {option.label}
                      </MenuItem>
                    ))}
                  </TextField>
                </Grid>
                <Grid item xs={12} md={3}>
                  <TextField
                    label="Código SRI"
                    fullWidth
                    value={line.sriCode}
                    onChange={(event) =>
                      setLines((current) =>
                        current.map((item) =>
                          item.id === line.id ? { ...item, sriCode: event.target.value } : item,
                        ),
                      )
                    }
                  />
                </Grid>
                <Grid item xs={12} md={3}>
                  <TextField
                    label="Código auxiliar"
                    fullWidth
                    value={line.sriAuxiliaryCode}
                    onChange={(event) =>
                      setLines((current) =>
                        current.map((item) =>
                          item.id === line.id ? { ...item, sriAuxiliaryCode: event.target.value } : item,
                        ),
                      )
                    }
                  />
                </Grid>
                <Grid item xs={12} md={3}>
                  <TextField
                    label="Info adicional SRI"
                    fullWidth
                    value={line.sriAdditionalInfo}
                    onChange={(event) =>
                      setLines((current) =>
                        current.map((item) =>
                          item.id === line.id ? { ...item, sriAdditionalInfo: event.target.value } : item,
                        ),
                      )
                    }
                  />
                </Grid>
                <Grid item xs={12} md={3}>
                  <TextField
                    label="Código IVA SRI (opcional)"
                    fullWidth
                    value={line.sriIvaCode}
                    onChange={(event) =>
                      setLines((current) =>
                        current.map((item) =>
                          item.id === line.id ? { ...item, sriIvaCode: event.target.value } : item,
                        ),
                      )
                    }
                    placeholder="0, 5, 4"
                  />
                </Grid>
              </Grid>
            </Box>
          ))}
        </Stack>

        <Divider sx={{ my: 2 }} />

        <Grid container spacing={2} sx={{ mb: 2 }}>
          <Grid item xs={12} md={4}>
            <TextField
              label="Clave certificado (opcional)"
              type="password"
              fullWidth
              value={certificatePassword}
              onChange={(event) => setCertificatePassword(event.target.value)}
              helperText="Si la dejas vacía y issueSri está activo, el backend se quedará en espera de firma."
            />
          </Grid>
          <Grid item xs={12} md={4}>
            <Stack sx={{ height: '100%' }} justifyContent="center">
              <FormControlLabel label="Generar comprobante interno" control={<Checkbox
                checked={generateReceipt} onChange={(event) => setGenerateReceipt(event.target.checked)}
              />} />
            </Stack>
          </Grid>
          <Grid item xs={12} md={4}>
            <Stack sx={{ height: '100%' }} justifyContent="center">
              <FormControlLabel label="Emitir en SRI" control={<Checkbox
                checked={issueSri} onChange={(event) => setIssueSri(event.target.checked)}
              />} />
            </Stack>
          </Grid>
        </Grid>

        <Stack direction={{ xs: 'column', md: 'row' }} justifyContent="space-between" alignItems={{ xs: 'flex-start', md: 'center' }} gap={2}>
          <Typography variant="subtitle1">
            Total estimado: {formatMoney(totalPreview, currency || preferredCurrency)}
          </Typography>
          <Stack direction="row" spacing={1}>
            <Button
              className="print-keep"
              onClick={() => window.print()}
              startIcon={<PrintIcon />}
              variant="outlined"
              size="small"
            >
              Imprimir
            </Button>
            <Button
              variant="contained"
              startIcon={<DescriptionIcon />}
              onClick={handleGenerate}
              disabled={generateMutation.isPending}
            >
              Generar factura
            </Button>
          </Stack>
        </Stack>

        {formError && (
          <Alert severity="error" sx={{ mt: 2 }}>
            <Stack spacing={0.5}>
              <Typography variant="body2">{formError}</Typography>
              {unresolvedAfterError && (
                <>
                  <Typography variant="body2">
                    Esta factura tiene un intento SRI sin resolver. Reintentar con los mismos datos no emite otra factura.
                    Si confirmas en el portal del SRI que no se emitió, inicia un nuevo intento.
                  </Typography>
                  <Box>
                    <Button size="small" variant="outlined" onClick={startNewIssueAttempt}>
                      Verifiqué el portal: nuevo intento
                    </Button>
                  </Box>
                </>
              )}
            </Stack>
          </Alert>
        )}

        {result && (
          <Alert severity={isSriError(result.sri) ? 'warning' : 'success'} sx={{ mt: 2 }}>
            <Stack spacing={0.5}>
              <Typography variant="body2" fontWeight={700}>
                Factura #{result.invoice.invId}
                {result.invoice.number ? ` · ${result.invoice.number}` : ''}
              </Typography>
              <Typography variant="body2">
                Estado interno: {result.invoice.statusI} · Total: {formatMoney(result.invoice.totalC / 100, result.invoice.currency)}
              </Typography>
              {isSriError(result.sri) ? (
                <Typography variant="body2">SRI: {result.sri.error}</Typography>
              ) : result.sri ? (
                <Typography variant="body2">
                  SRI: {result.sri.status}
                  {result.sri.invoiceNumber ? ` · Comprobante ${result.sri.invoiceNumber}` : ''}
                  {result.sri.authorizationNumber ? ` · Autorización ${result.sri.authorizationNumber}` : ''}
                </Typography>
              ) : (
                <Typography variant="body2">SRI no ejecutado.</Typography>
              )}
              {!invoiceIssueSettled(result) && (
                <>
                  <Typography variant="body2">
                    La emisión SRI no quedó confirmada. Volver a generar con los mismos datos repite esta respuesta sin
                    emitir otra factura. Si confirmas en el portal del SRI que no se emitió, inicia un nuevo intento.
                  </Typography>
                  <Box>
                    <Button
                      size="small"
                      variant="outlined"
                      onClick={startNewIssueAttempt}
                    >
                      Verifiqué el portal: nuevo intento
                    </Button>
                  </Box>
                </>
              )}
            </Stack>
          </Alert>
        )}

        <Divider sx={{ my: 2 }} />

        <Stack spacing={1}>
          <Typography variant="subtitle1">Facturas existentes de la sesión</Typography>
          {selectedSession == null ? (
            <Alert severity="info">Selecciona una sesión para ver sus facturas vinculadas.</Alert>
          ) : sessionInvoicesQuery.isLoading ? (
            <Typography variant="body2" color="text.secondary">
              Cargando facturas de la sesión…
            </Typography>
          ) : sessionInvoicesQuery.isError ? (
            <Alert severity="error">{friendlyErrorMessage(sessionInvoicesQuery.error)}</Alert>
          ) : (sessionInvoicesQuery.data ?? []).length === 0 ? (
            <Alert severity="info">Esta sesión todavía no tiene facturas vinculadas.</Alert>
          ) : (
            <LazyPaginatedList
              items={sessionInvoicesQuery.data ?? []}
              pagination={{ itemLabel: 'facturas', initialRowsPerPage: 10, resetKey: selectedSession.sessionId }}
              renderItems={(visibleInvoices) => (
                <Table size="small">
                  <TableHead>
                    <TableRow>
                      <TableCell>ID</TableCell>
                      <TableCell>Número</TableCell>
                      <TableCell>Estado</TableCell>
                      <TableCell>Total</TableCell>
                      <TableCell>SRI</TableCell>
                    </TableRow>
                  </TableHead>
                  <TableBody>
                    {visibleInvoices.map((invoice) => (
                      <TableRow key={invoice.invId} hover>
                        <TableCell>{invoice.invId}</TableCell>
                        <TableCell>{invoice.number ?? '—'}</TableCell>
                        <TableCell>{invoice.statusI}</TableCell>
                        <TableCell>{formatMoney(invoice.totalC / 100, invoice.currency)}</TableCell>
                        <TableCell>{invoice.sriDocumentId ?? '—'}</TableCell>
                      </TableRow>
                    ))}
                  </TableBody>
                </Table>
              )}
            />
          )}
        </Stack>
      </CardContent>
    </Card>
  );
}
