// Destinations that mount a private account statement. Its endpoint authorizes the
// designated readers itself, so the route must not demand the Invoicing module.
// Every view of a statement reads that endpoint. The general report builder keeps its
// permission checks.
export function isPrivateStatementRoute(pathname: string, search: string): boolean {
  const path = pathname.replace(/\/+$/, '');
  const params = new URLSearchParams(search);
  if (path === '/finanzas/reporte-esteban-munoz') return true;
  if (path === '/finanzas/reporte-david-celaya') return true;
  if (path === '/finanzas/creador-reporte-cuenta') return params.get('reporte') === 'emanuele-pilo-pais';
  return false;
}
