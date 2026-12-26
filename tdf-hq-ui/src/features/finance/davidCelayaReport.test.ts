import {
  buildWorkAccountReport,
  buildWorkAccountReportPdfBlob,
  buildWorkAccountReportPdfSource,
  formatDateLabel,
  formatDuration,
  type WorkAccountReportSource,
} from './davidCelayaReport';

// Synthetic figures. Real statements live only in the private report documents.
const source: WorkAccountReportSource = {
  personName: 'Titular de prueba',
  reportTitle: 'Reporte de cuenta',
  periodLabel: '1 y 2 de marzo de 2030',
  hourlyRateCents: 1_000,
  notes: 'Ejemplo sintético.',
  workBlocks: [
    { id: 'a', date: '2030-03-01', startTime: '10:00:00', endTime: '13:10:20', startPhotoLabel: 'Foto 1',
      endPhotoLabel: 'Foto 2', description: 'Bloque A.', discountHours: 1, discountReason: 'Prueba.' },
    { id: 'b', date: '2030-03-02', startTime: '15:30:00', endTime: '19:29:40', startPhotoLabel: 'Foto 3',
      endPhotoLabel: 'Foto 4', description: 'Bloque B.', discountHours: 0, discountReason: 'Sin descuento.' },
  ],
};

describe('work log account report', () => {
  it('rounds each block, applies its discount and totals the report', () => {
    const report = buildWorkAccountReport(source);

    expect(report.workBlocks.map((block) => block.durationSeconds)).toEqual([11_420, 14_380]);
    expect(report.workBlocks.map((block) => block.billableHours)).toEqual([3, 4]);
    expect(report.workBlocks.map((block) => block.netBillableHours)).toEqual([2, 4]);
    expect(report.workBlocks.map((block) => block.billableCents)).toEqual([2_000, 4_000]);
    expect(report.totalDurationSeconds).toBe(25_800);
    expect(report.totalBillableHours).toBe(6);
    expect(report.totalBillableCents).toBe(6_000);
    expect(report.totalDiscountHours).toBe(1);
    expect(report.totalDiscountCents).toBe(1_000);
    expect(report.averageDurationSeconds).toBe(12_900);
    expect(report.evidenceCount).toBe(4);
    expect(report.source.cutoffDate).toBe('2030-03-02');
    expect(report.firstStart?.getHours()).toBe(10);
    expect(report.lastEnd?.getMinutes()).toBe(29);
  });

  it('keeps helper formatting stable', () => {
    expect(formatDateLabel('2030-03-02')).toBe('2 de marzo de 2030');
    expect(formatDuration(25_800)).toBe('7h 10m 0s');
  });

  it('generates a downloadable PDF with the rate of the report it prints', () => {
    const report = buildWorkAccountReport(source);
    const pdf = buildWorkAccountReportPdfSource(report);

    expect(buildWorkAccountReportPdfBlob(report).type).toBe('application/pdf');
    expect(pdf.startsWith('%PDF-1.4')).toBe(true);
    expect(pdf).toContain('Titular de prueba');
    expect(pdf).toContain('Bloques de trabajo');
    expect(pdf).toContain('$60,00');
    expect(pdf).toContain('$10,00/h + descuento explicito por bloque');
  });
});
