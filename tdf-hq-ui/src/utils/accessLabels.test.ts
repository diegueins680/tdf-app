import { missingAccessLabel, moduleLabel, roleLabel, roleListLabel } from './accessLabels';

describe('access labels', () => {
  it('names modules and roles for people', () => {
    expect(moduleLabel('invoicing')).toBe('Pagos');
    expect(moduleLabel('Scheduling')).toBe('Agenda del estudio');
    expect(moduleLabel('unknown-module')).toBeNull();
    expect(roleLabel('StudioManager')).toBe('Gerencia de estudio');
    expect(roleLabel('Curator')).toBe('Curator');
  });

  it('lists an account’s roles without codes or duplicates', () => {
    expect(roleListLabel(['Fan', 'Artist', 'artista'])).toBe('Fan, Artista');
    expect(roleListLabel(undefined)).toBe('');
  });

  it('prefers the module name and never leaks an unknown code', () => {
    expect(missingAccessLabel('invoicing', 'manager')).toBe('Pagos');
    expect(missingAccessLabel(null, 'strict-admin')).toBe('Administración');
    expect(missingAccessLabel('x-internal', undefined)).toBeNull();
    expect(missingAccessLabel(undefined, 'x-role')).toBeNull();
  });
});
