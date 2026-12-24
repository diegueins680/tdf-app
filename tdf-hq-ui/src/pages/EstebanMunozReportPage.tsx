import { useEffect, useState, type ReactNode } from 'react';
import {
  Alert,
  Box,
  Button,
  Chip,
  Divider,
  Grid,
  Paper,
  Stack,
  Table,
  TableBody,
  TableCell,
  TableContainer,
  TableHead,
  TableRow,
  Typography,
} from '@mui/material';
import AccountBalanceWalletIcon from '@mui/icons-material/AccountBalanceWallet';
import CalculateIcon from '@mui/icons-material/Calculate';
import DownloadIcon from '@mui/icons-material/Download';
import LocalOfferIcon from '@mui/icons-material/LocalOffer';
import PrintIcon from '@mui/icons-material/Print';
import ReceiptLongIcon from '@mui/icons-material/ReceiptLong';
import SchoolIcon from '@mui/icons-material/School';
import { get, ApiError } from '../api/client';
import { useSession } from '../session/SessionContext';
import { getAuthSessionEpoch } from '../auth/authEvents';
import PageShell from '../components/PageShell';
import type { WorkAccountReportSource } from '../features/finance/davidCelayaReport';
import {
  ESTEBAN_MUNOZ_REPORT_PDF_FILENAME,
  buildEstebanMunozReport,
  buildEstebanMunozReportPdfBlob,
  formatDateLabel,
  formatMonthLabel,
  type AccountDirection,
  type EstebanMunozReport,
  type EstebanReportSource,
  type ReviewedStatement,
} from '../features/finance/estebanMunozReport';

const money = (cents: number) =>
  new Intl.NumberFormat('es-EC', {
    style: 'currency',
    currency: 'USD',
    maximumFractionDigits: 2,
    minimumFractionDigits: 2,
  }).format(cents / 100).replace('USD', '$');

const directionCopy: Record<AccountDirection, { label: string; color: 'default' | 'error' | 'success' }> = {
  esteban_owes_tdf: { label: 'Esteban debe a TDF', color: 'error' },
  tdf_owes_esteban: { label: 'TDF debe a Esteban', color: 'success' },
  settled: { label: 'Registrado', color: 'default' },
};

const metricToneColor = (tone?: 'debt' | 'credit' | 'neutral') => {
  if (tone === 'debt') return 'error.main';
  if (tone === 'credit') return 'success.main';
  return 'text.primary';
};

const netMetricTone = (direction: AccountDirection) => {
  if (direction === 'esteban_owes_tdf') return 'debt';
  if (direction === 'tdf_owes_esteban') return 'credit';
  return 'neutral';
};

const tableSx = {
  minWidth: 760,
  '& thead th': {
    bgcolor: 'action.hover',
    color: 'text.secondary',
    fontSize: 12,
    fontWeight: 800,
    textTransform: 'uppercase',
  },
  '& tbody td': {
    verticalAlign: 'top',
  },
  '& tbody tr:last-of-type td': {
    borderBottom: 0,
  },
} as const;

function Section({
  title,
  subtitle,
  children,
}: {
  title: string;
  subtitle?: string;
  children: ReactNode;
}) {
  return (
    <Paper variant="outlined" sx={{ p: { xs: 2, md: 2.5 }, borderRadius: 2 }}>
      <Stack spacing={2}>
        <Box>
          <Typography variant="h6" fontWeight={850}>{title}</Typography>
          {subtitle && <Typography color="text.secondary">{subtitle}</Typography>}
        </Box>
        {children}
      </Stack>
    </Paper>
  );
}

function Metric({
  icon,
  label,
  value,
  tone,
}: {
  icon: ReactNode;
  label: string;
  value: string;
  tone?: 'debt' | 'credit' | 'neutral';
}) {
  const toneColor = metricToneColor(tone);

  return (
    <Box
      sx={{
        height: '100%',
        minHeight: 96,
        p: 2,
        border: 1,
        borderColor: 'divider',
        borderRadius: 2,
        bgcolor: 'background.paper',
      }}
    >
      <Stack spacing={1}>
        <Box sx={{ color: toneColor, display: 'flex' }}>{icon}</Box>
        <Typography variant="body2" color="text.secondary">{label}</Typography>
        <Typography variant="h5" fontWeight={850} color={toneColor}>{value}</Typography>
      </Stack>
    </Box>
  );
}

function MoneyCell({ cents, strong = false }: { cents: number; strong?: boolean }) {
  return (
    <Typography component="span" fontWeight={strong ? 850 : 600} sx={{ whiteSpace: 'nowrap' }}>
      {money(cents)}
    </Typography>
  );
}

const statementTitles = {
  'esteban-munoz': 'Esteban Muñoz',
  'david-celaya': 'David Celaya',
  'emanuele-pilo-pais': 'Emanuele Pilo Pais',
};

interface StatementProps {
  statement: keyof typeof statementTitles;
  actions?: ReactNode;
  /** Shows the time log that travels with the statement instead of the statement itself. */
  renderWorkLog?: (workLog: WorkAccountReportSource) => ReactNode;
}

export default function EstebanMunozReportPage() {
  return <AccountStatement statement="esteban-munoz" />;
}

export function AccountStatement({ statement, actions, renderWorkLog }: StatementProps) {
  const { session, loading } = useSession();
  if (loading || !session?.partyId) return null;
  return (
    <PrivateReport
      key={`${statement}:${session.partyId}:${getAuthSessionEpoch()}`}
      statement={statement}
      actions={actions}
      renderWorkLog={renderWorkLog}
    />
  );
}

function PrivateReport({ statement, actions, renderWorkLog }: StatementProps) {
  const title = `Reporte de cuenta · ${statementTitles[statement]}`;
  const [report, setReport] = useState<EstebanMunozReport | ReviewedStatement | null>(null);
  const [error, setError] = useState('');
  useEffect(() => {
    const controller = new AbortController();
    const epoch = getAuthSessionEpoch();
    const current = () => !controller.signal.aborted && getAuthSessionEpoch() === epoch;
    void get<EstebanReportSource | ReviewedStatement>(`/session/reports/${statement}`, {
      signal: controller.signal, cache: 'no-store', redirect: 'error',
    }).then((source) => {
      if (!current()) return;
      if ('kind' in source && source.kind === 'reviewed-statement') {
        setReport({ ...source, personName: statementTitles[statement] });
      } else if (!('kind' in source) && statement === 'esteban-munoz') {
        setReport(buildEstebanMunozReport(source));
      } else {
        setError('El reporte solicitado todavía no está disponible.');
      }
    }).catch((cause: unknown) => {
      if (current()) setError(cause instanceof ApiError && [401, 403, 404].includes(cause.status)
        ? 'Esta cuenta no tiene acceso al reporte.'
        : 'No se pudo cargar el reporte. Vuelve a intentar.');
    });
    return () => controller.abort();
  }, [statement]);
  if (!report) return <PageShell title={title}>
    {actions}
    <Alert severity={error ? 'warning' : 'info'}>{error || 'Cargando reporte…'}</Alert>
  </PageShell>;
  if (renderWorkLog) {
    const workLog = 'kind' in report ? report.workLog : undefined;
    if (workLog?.workBlocks.length) return renderWorkLog(workLog);
    return <PageShell title={title}>
      {actions}
      <Alert severity="info">Las jornadas de trabajo de esta cuenta todavía no están cargadas.</Alert>
    </PageShell>;
  }
  if ('kind' in report) return <ReviewedDetails report={report} statement={statement} actions={actions} />;
  return <ReportDetails report={report} />;
}

function useStatementPdf(report: ReviewedStatement | EstebanMunozReport) {
  const [url, setUrl] = useState('');
  useEffect(() => {
    const nextUrl = URL.createObjectURL(buildEstebanMunozReportPdfBlob(report));
    setUrl(nextUrl);
    return () => URL.revokeObjectURL(nextUrl);
  }, [report]);
  return url;
}

function ReviewedDetails({ report, statement, actions }: StatementProps & { report: ReviewedStatement }) {
  const pdfUrl = useStatementPdf(report);
  return (
    <PageShell title={`Reporte de cuenta · ${statementTitles[statement]}`} subtitle={`Revisión documental al ${formatDateLabel(report.cutoffDate)}.`}>
      <Stack spacing={2}>
        {actions}
        <Alert severity="info">{report.summary}</Alert>
        {report.evidence.map((item) => (
          <Paper key={item.concept} variant="outlined" sx={{ p: 2 }}>
            <Typography variant="h6">{item.concept}</Typography>
            <Typography>{item.finding}</Typography>
            <Typography variant="body2" color="text.secondary">{item.source}</Typography>
          </Paper>
        ))}
        <Typography variant="body2">{report.scope}</Typography>
        <Button component="a" href={pdfUrl || undefined} disabled={!pdfUrl}
          download={`reporte-${statement}.pdf`} startIcon={<DownloadIcon />} sx={{ alignSelf: 'start' }}>
          Descargar PDF
        </Button>
      </Stack>
    </PageShell>
  );
}

function ReportDetails({ report }: { report: EstebanMunozReport }) {
  const pdfUrl = useStatementPdf(report);
  const { source } = report;
  const netDirection = directionCopy[report.netDirection];

  return (
    <PageShell
      title="Reporte Esteban Muñoz"
      subtitle={`Estado de cuentas con TDF al ${formatDateLabel(source.cutoffDate)}.`}
    >
      <Stack spacing={3} sx={{ pb: 7, '@media print': { '& .print-hidden': { display: 'none' } } }}>
        <Stack
          className="print-hidden"
          direction={{ xs: 'column', md: 'row' }}
          spacing={1.5}
          justifyContent="space-between"
          alignItems={{ xs: 'stretch', md: 'center' }}
        >
          <Alert severity="info" sx={{ flex: 1 }}>
            Reporte interno. La compensación de saldos no está ejecutada; requiere aprobación contable antes de liquidar.
          </Alert>
          <Stack direction="row" spacing={1} useFlexGap flexWrap="wrap">
            <Button
              variant="outlined"
              startIcon={<DownloadIcon />}
              component="a"
              href={pdfUrl || undefined}
              download={ESTEBAN_MUNOZ_REPORT_PDF_FILENAME}
              disabled={!pdfUrl}
            >
              Descargar PDF
            </Button>
            <Button variant="contained" startIcon={<PrintIcon />} onClick={() => window.print()}>
              Imprimir
            </Button>
          </Stack>
        </Stack>

        <Paper variant="outlined" sx={{ p: { xs: 2.5, md: 3 }, borderRadius: 2 }}>
          <Stack spacing={3}>
            <Stack direction={{ xs: 'column', md: 'row' }} justifyContent="space-between" spacing={2.5}>
              <Box>
                <Typography variant="overline" color="text.secondary">Cuenta personal TDF</Typography>
                <Typography variant="h4" fontWeight={900}>{source.personName}</Typography>
                <Typography color="text.secondary">
                  Último mes pagado: {formatMonthLabel(source.rent.lastPaidMonth)}. Corte de arriendo: {formatMonthLabel(source.rent.throughMonth)}.
                </Typography>
              </Box>
              <Box sx={{ textAlign: { xs: 'left', md: 'right' }, minWidth: 220 }}>
                <Chip label={netDirection.label} color={netDirection.color} sx={{ mb: 1, fontWeight: 800 }} />
                <Typography variant="h3" fontWeight={900}>
                  {money(Math.abs(report.netAfterOffsetCents))}
                </Typography>
                <Typography color="text.secondary">Saldo neto si se compensa</Typography>
              </Box>
            </Stack>

            <Grid container spacing={1.5}>
              <Grid item xs={12} sm={6} md={4} lg={2.4}>
                <Metric
                  icon={<AccountBalanceWalletIcon />}
                  label="Arriendo pendiente"
                  value={money(report.rentDueCents)}
                  tone="debt"
                />
              </Grid>
              <Grid item xs={12} sm={6} md={4} lg={2.4}>
                <Metric
                  icon={<SchoolIcon />}
                  label="Clases de producción"
                  value={money(report.coursePayableCents)}
                  tone="credit"
                />
              </Grid>
              <Grid item xs={12} sm={6} md={4} lg={2.4}>
                <Metric
                  icon={<LocalOfferIcon />}
                  label="Servicios de estudio"
                  value={money(report.studioPayableCents)}
                  tone="credit"
                />
              </Grid>
              <Grid item xs={12} sm={6} md={4} lg={2.4}>
                <Metric
                  icon={<ReceiptLongIcon />}
                  label="Saldo anterior a favor"
                  value={money(report.previousPayableCents)}
                  tone="credit"
                />
              </Grid>
              <Grid item xs={12} sm={6} md={4} lg={2.4}>
                <Metric
                  icon={<CalculateIcon />}
                  label="Neto después de compensar"
                  value={money(Math.abs(report.netAfterOffsetCents))}
                  tone={netMetricTone(report.netDirection)}
                />
              </Grid>
            </Grid>
          </Stack>
        </Paper>

        <Grid container spacing={2}>
          <Grid item xs={12} lg={7}>
            <Section
              title="Arriendo mensual"
              subtitle={`${money(source.rent.monthlyAmountCents)} por mes. El comprobante adjunto se toma como pago aplicado hasta ${formatMonthLabel(source.rent.lastPaidMonth)}.`}
            >
              <Stack direction="row" spacing={1} useFlexGap flexWrap="wrap">
                {report.unpaidRentMonths.map((month) => (
                  <Chip key={month} label={formatMonthLabel(month)} color="error" variant="outlined" />
                ))}
              </Stack>
              <Divider />
              <TableContainer tabIndex={0} role="region" aria-label="Arriendo mensual">
                <Table size="small" sx={tableSx}>
                  <TableHead>
                    <TableRow>
                      <TableCell>Concepto</TableCell>
                      <TableCell>Periodo</TableCell>
                      <TableCell align="right">Cantidad</TableCell>
                      <TableCell align="right">Valor unitario</TableCell>
                      <TableCell align="right">Subtotal</TableCell>
                    </TableRow>
                  </TableHead>
                  <TableBody>
                    <TableRow>
                      <TableCell>
                        <Typography fontWeight={750}>Meses pendientes de renta</Typography>
                      </TableCell>
                      <TableCell>{report.unpaidRentMonths.map(formatMonthLabel).join(', ')}</TableCell>
                      <TableCell align="right">{report.unpaidRentMonths.length}</TableCell>
                      <TableCell align="right"><MoneyCell cents={source.rent.monthlyAmountCents} /></TableCell>
                      <TableCell align="right"><MoneyCell cents={report.rentDueCents} strong /></TableCell>
                    </TableRow>
                  </TableBody>
                </Table>
              </TableContainer>
            </Section>
          </Grid>

          <Grid item xs={12} lg={5}>
            <Section title="Comprobante base" subtitle={source.lastReceipt.source}>
              <TableContainer tabIndex={0} role="region" aria-label="Comprobante base">
                <Table size="small" sx={{ ...tableSx, minWidth: 420 }}>
                  <TableBody>
                    <TableRow>
                      <TableCell>Fecha</TableCell>
                      <TableCell align="right">{source.lastReceipt.originalDateLabel} ({formatDateLabel(source.lastReceipt.date)})</TableCell>
                    </TableRow>
                    <TableRow>
                      <TableCell>No. comprobante</TableCell>
                      <TableCell align="right">{source.lastReceipt.receiptNumber}</TableCell>
                    </TableRow>
                    <TableRow>
                      <TableCell>Valor transferido</TableCell>
                      <TableCell align="right"><MoneyCell cents={source.lastReceipt.amountCents} /></TableCell>
                    </TableRow>
                    <TableRow>
                      <TableCell>Descripción</TableCell>
                      <TableCell align="right">{source.lastReceipt.description}</TableCell>
                    </TableRow>
                    <TableRow>
                      <TableCell>Destino</TableCell>
                      <TableCell align="right">{source.lastReceipt.financialEntity} · {source.lastReceipt.destinationAccount}</TableCell>
                    </TableRow>
                  </TableBody>
                </Table>
              </TableContainer>
            </Section>
          </Grid>
        </Grid>

        <Section
          title="Honorarios por clases de producción"
          subtitle={`Tarifa aplicada: ${money(source.coursePayment.hourlyRateCents)} por hora. Total: ${report.courseRows.length} cursos.`}
        >
          <TableContainer tabIndex={0} role="region" aria-label="Honorarios por clases">
            <Table size="small" sx={tableSx}>
              <TableHead>
                <TableRow>
                  <TableCell>Curso</TableCell>
                  <TableCell>Fechas registradas</TableCell>
                  <TableCell align="right">Horas</TableCell>
                  <TableCell align="right">Tarifa</TableCell>
                  <TableCell align="right">Subtotal</TableCell>
                </TableRow>
              </TableHead>
              <TableBody>
                {report.courseRows.map((course) => (
                  <TableRow key={course.slug}>
                    <TableCell sx={{ width: '32%' }}>
                      <Typography fontWeight={750}>{course.title}</Typography>
                      <Typography variant="body2" color="text.secondary">{course.sourceLabel}</Typography>
                    </TableCell>
                    <TableCell>{course.sessionDates.map(formatDateLabel).join(', ')}</TableCell>
                    <TableCell align="right">{course.hours}</TableCell>
                    <TableCell align="right"><MoneyCell cents={source.coursePayment.hourlyRateCents} /></TableCell>
                    <TableCell align="right"><MoneyCell cents={course.subtotalCents} /></TableCell>
                  </TableRow>
                ))}
                <TableRow sx={{ bgcolor: 'action.hover' }}>
                  <TableCell colSpan={4}>
                    <Typography fontWeight={850}>Total honorarios</Typography>
                  </TableCell>
                  <TableCell align="right">
                    <MoneyCell cents={report.coursePayableCents} strong />
                  </TableCell>
                </TableRow>
              </TableBody>
            </Table>
          </TableContainer>
        </Section>

        <Section
          title="Participación por realización de mastering"
          subtitle={`${source.promotionShare.sourceLabel}. A Esteban le corresponde el ${source.promotionShare.estebanSharePercent}% del pago recibido.`}
        >
          <TableContainer tabIndex={0} role="region" aria-label="Participación de mastering">
            <Table size="small" sx={tableSx}>
              <TableHead>
                <TableRow>
                  <TableCell>Cliente</TableCell>
                  <TableCell>Concepto</TableCell>
                  <TableCell align="right">Pago recibido</TableCell>
                  <TableCell align="right">Participación</TableCell>
                  <TableCell align="right">A favor de Esteban</TableCell>
                </TableRow>
              </TableHead>
              <TableBody>
                <TableRow>
                  <TableCell>{report.promotionShareRow.payerName}</TableCell>
                  <TableCell>{report.promotionShareRow.concept}</TableCell>
                  <TableCell align="right"><MoneyCell cents={report.promotionShareRow.totalPaidCents} /></TableCell>
                  <TableCell align="right">{report.promotionShareRow.estebanSharePercent}%</TableCell>
                  <TableCell align="right"><MoneyCell cents={report.promotionShareRow.estebanShareCents} /></TableCell>
                </TableRow>
                <TableRow sx={{ bgcolor: 'action.hover' }}>
                  <TableCell colSpan={4}>
                    <Typography fontWeight={850}>Total realización de mastering</Typography>
                  </TableCell>
                  <TableCell align="right">
                    <MoneyCell cents={report.promotionShareRow.estebanShareCents} strong />
                  </TableCell>
                </TableRow>
              </TableBody>
            </Table>
          </TableContainer>
        </Section>

        <Section
          title="Cuentas mantenidas con TDF"
          subtitle="Vista consolidada de saldos a cobrar, saldos a pagar y movimientos base."
        >
          <TableContainer tabIndex={0} role="region" aria-label="Cuentas con TDF">
            <Table size="small" sx={tableSx}>
              <TableHead>
                <TableRow>
                  <TableCell>Cuenta</TableCell>
                  <TableCell>Concepto</TableCell>
                  <TableCell>Estado</TableCell>
                  <TableCell>Dirección</TableCell>
                  <TableCell align="right">Monto</TableCell>
                </TableRow>
              </TableHead>
              <TableBody>
                {report.accountPositions.map((item) => {
                  const copy = directionCopy[item.direction];
                  const isNet = item.id === 'net';
                  return (
                    <TableRow key={item.id} sx={isNet ? { bgcolor: 'action.hover' } : undefined}>
                      <TableCell sx={{ width: '30%' }}>
                        <Typography fontWeight={isNet ? 850 : 750}>{item.account}</Typography>
                        <Typography variant="body2" color="text.secondary">{item.detail}</Typography>
                      </TableCell>
                      <TableCell>{item.concept}</TableCell>
                      <TableCell>{item.status}</TableCell>
                      <TableCell><Chip size="small" label={copy.label} color={copy.color} sx={{ fontWeight: 800 }} /></TableCell>
                      <TableCell align="right"><MoneyCell cents={item.amountCents} strong={isNet} /></TableCell>
                    </TableRow>
                  );
                })}
              </TableBody>
            </Table>
          </TableContainer>
        </Section>
      </Stack>
    </PageShell>
  );
}
