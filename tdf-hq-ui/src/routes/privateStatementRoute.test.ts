import { isPrivateStatementRoute } from './privateStatementRoute';

it('exempts only the destinations that mount a private account statement', () => {
  expect(isPrivateStatementRoute('/finanzas/reporte-esteban-munoz', '')).toBe(true);
  expect(isPrivateStatementRoute('/finanzas/reporte-esteban-munoz/', '')).toBe(true);
  expect(isPrivateStatementRoute('/finanzas/reporte-david-celaya', '')).toBe(true);
  expect(isPrivateStatementRoute('/finanzas/creador-reporte-cuenta', '?reporte=emanuele-pilo-pais')).toBe(true);
});

it('keeps the report builder, the work log and other finance pages behind their permissions', () => {
  expect(isPrivateStatementRoute('/finanzas/reporte-david-celaya', '?vista=jornadas')).toBe(false);
  expect(isPrivateStatementRoute('/finanzas/creador-reporte-cuenta', '')).toBe(false);
  expect(isPrivateStatementRoute('/finanzas/creador-reporte-cuenta', '?reporte=otro')).toBe(false);
  expect(isPrivateStatementRoute('/finanzas/facturas', '')).toBe(false);
  expect(isPrivateStatementRoute('/finanzas/reporte-esteban-munoz-extra', '')).toBe(false);
});
