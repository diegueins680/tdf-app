import {
  buildEstebanMunozReport, buildEstebanMunozReportPdfBlob, buildEstebanMunozReportPdfSource,
  formatMonthLabel, listMonthsAfterThrough, type EstebanReportSource,
} from './estebanMunozReport';

const example: EstebanReportSource = {
  personName: 'Titular de prueba',
  cutoffDate: '2030-03-06',
  rent: { lastPaidMonth: '2029-12', monthlyAmountCents: 8_000 },
  lastReceipt: {
    source: 'Banco de prueba', date: '2030-01-02', originalDateLabel: '02-01-2030',
    receiptNumber: 'TEST', amountCents: 3_700, description: 'Transferencia de prueba',
    financialEntity: 'Banco de prueba', destinationAccount: 'XXX',
  },
  coursePayment: {
    hourlyRateCents: 700,
    courses: [{ slug: 'demo', title: 'Curso de prueba', sourceLabel: 'Ejemplo', sessionDates: ['2030-02-01'], hours: 4 }],
  },
  promotionShare: {
    payerName: 'Cliente de prueba', concept: 'Servicio A', totalPaidCents: 5_000,
    estebanSharePercent: 30, units: 1, sourceLabel: 'Ejemplo',
  },
  recordingFee: { recognizedOn: '2030-03-06', concept: 'Grabación de prueba', amountCents: 4_100 },
  previousPayables: [{ id: 'prior', account: 'Saldo anterior', concept: 'Previo',
    amountCents: 3_700, status: 'Por pagar', detail: 'Ejemplo' }],
};

it('counts all rent months through the supplied cutoff, including a year boundary', () => {
  const report = buildEstebanMunozReport(example);
  expect(report.unpaidRentMonths).toEqual(['2030-01', '2030-02', '2030-03']);
  expect(report.rentDueCents).toBe(24_000);
  expect(formatMonthLabel('2030-03')).toBe('marzo 2030');
  expect(listMonthsAfterThrough('2030-03', '2030-02')).toEqual([]);
});

it('books only earned credits, keeping the historical receipt separate from the outstanding balance', () => {
  const report = buildEstebanMunozReport(example);
  expect(report).toMatchObject({
    coursePayableCents: 2_800, previousPayableCents: 3_700, studioPayableCents: 5_600,
    payableToEstebanCents: 12_100, netAfterOffsetCents: 11_900, netDirection: 'esteban_owes_tdf',
  });
  const before = buildEstebanMunozReport(example, { asOfDate: '2030-03-05' });
  expect(before.studioPayableCents).toBe(1_500);
  expect(before.accountPositions.some((row) => row.id === 'recording-fee')).toBe(false);
  expect(report.accountPositions.filter((row) => row.id === 'recording-fee')).toHaveLength(1);
});

it('prints the same cutoff, detail and reconciled totals as the page', () => {
  const report = buildEstebanMunozReport(example);
  const pdf = buildEstebanMunozReportPdfSource(report);
  expect(pdf).toContain('6 de marzo de 2030');
  expect(pdf).toContain('Grabacion de prueba');
  expect(pdf).toContain('Total a favor de Esteban: $121.00');
  expect(pdf).toContain('Esteban debe a TDF: $119.00');
  expect(buildEstebanMunozReportPdfBlob(report).type).toBe('application/pdf');
});

it('prints only reviewed entries when the statement is based on documentary evidence', () => {
  const pdf = buildEstebanMunozReportPdfSource({
    kind: 'reviewed-statement',
    cutoffDate: '2030-03-06',
    summary: 'Saldo pendiente por determinar.',
    evidence: [{
      concept: 'Transferencia documentada',
      finding: 'Abono de USD 37 ya realizado.',
      source: 'Comprobante de prueba R-42.',
    }],
    scope: 'Corte de prueba.',
  });
  expect(pdf).toContain('USD 37 ya realizado');
  expect(pdf).toContain('Comprobante de prueba R-42');
  expect(pdf).toContain('Saldo pendiente por determinar');
  expect(pdf).not.toContain('Saldo neto si se aprueba compensacion');
});

it('delivers the original evidence PDF bytes with a reviewed statement', () => {
  const content = '%PDF-1.4 sample evidence';
  const pdf = buildEstebanMunozReportPdfBlob({
    kind: 'reviewed-statement', cutoffDate: '2030-03-06', summary: 'Revisión',
    evidence: [], scope: 'Ejemplo', evidencePdfBase64: btoa(content),
  });
  expect(pdf.type).toBe('application/pdf');
  expect(pdf.size).toBe(content.length);
});
