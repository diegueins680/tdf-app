// Destinations that mount a private account statement. Its endpoint authorizes the
// designated readers itself, so the route must not demand the Invoicing module.
// The general report builder and the work log keep their permission checks.
export function isPrivateStatementRoute(pathname: string, search: string): boolean {
  const path = pathname.replace(/\/+$/, '');
  const params = new URLSearchParams(search);
  if (path === '/finanzas/reporte-esteban-munoz') return true;
  if (path === '/finanzas/reporte-david-celaya') return params.get('vista') !== 'jornadas';
  if (path === '/finanzas/creador-reporte-cuenta') return params.get('reporte') === 'emanuele-pilo-pais';
  return false;
}
