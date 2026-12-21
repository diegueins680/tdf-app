/**
 * Human (Spanish) names for the access codes the API uses for modules and roles.
 * Presentation only: access decisions never read these labels.
 */
const MODULE_LABELS: Readonly<Record<string, string>> = {
  admin: 'Administración',
  crm: 'Contactos',
  scheduling: 'Agenda del estudio',
  school: 'Escuela',
  invoicing: 'Pagos',
  packages: 'Paquetes',
  ops: 'Operaciones',
  label: 'Sello',
  internships: 'Pasantías',
};

const ROLE_LABELS: Readonly<Record<string, string>> = {
  admin: 'Administración',
  manager: 'Gerencia',
  studiomanager: 'Gerencia de estudio',
  'studio manager': 'Gerencia de estudio',
  reception: 'Recepción',
  accounting: 'Contabilidad',
  engineer: 'Ingeniería',
  teacher: 'Docente',
  student: 'Estudiante',
  webmaster: 'Webmaster',
  maintenance: 'Mantenimiento',
  intern: 'Pasante',
  artist: 'Artista',
  artista: 'Artista',
  fan: 'Fan',
  customer: 'Cliente',
  producer: 'Productor',
  livesessionsproducer: 'Producción de sesiones en vivo',
  'live sessions producer': 'Producción de sesiones en vivo',
  'a&r': 'A&R',
  vendor: 'Proveedor',
  readonly: 'Solo lectura',
  'strict-admin': 'Administración',
};

const lookup = (labels: Readonly<Record<string, string>>, code: string): string | null => {
  const key = code.trim().toLowerCase();
  return Object.prototype.hasOwnProperty.call(labels, key) ? labels[key]! : null;
};

/** Spanish name of a module code, or null when the code is unknown. */
export const moduleLabel = (code: string | null | undefined): string | null =>
  (code ? lookup(MODULE_LABELS, code) : null);

/** Spanish name of a role code; an unknown role is shown as received. */
export const roleLabel = (code: string): string => lookup(ROLE_LABELS, code) ?? code.trim();

/** "Fan, Artista": the account's roles for people, without internal codes. */
export const roleListLabel = (roles: readonly string[] | undefined): string =>
  Array.from(new Set((roles ?? []).map(roleLabel).filter((label) => label !== ''))).join(', ');

/**
 * Names the missing access for a locked destination ("Pagos", "Gerencia"), or null when
 * there is no human name for it.
 */
export const missingAccessLabel = (
  missingModule: string | null | undefined,
  missingRole: string | null | undefined,
): string | null => moduleLabel(missingModule) ?? (missingRole ? lookup(ROLE_LABELS, missingRole) : null);
