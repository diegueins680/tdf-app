import { buildCourseLinks } from './InstagramEntryLinks';

describe('Instagram entry course links', () => {
  it('never names a dated production edition, which goes stale once it starts', () => {
    const labels = buildCourseLinks(['produccion-musical-jun-2026', 'produccion-musical-dic-19-2026']).map((link) => link.label);
    expect(labels).toEqual(['Cursos de producción', 'Clases de prueba']);
    expect(labels.join(' ')).not.toMatch(/Jun 2026/);
  });

  it('keeps other configured courses as direct links', () => {
    const links = buildCourseLinks(['produccion-musical-jun-2026', 'bateria-guillermo-diaz-abr-2026']);
    expect(links.map((link) => link.label)).toEqual(['Cursos de producción', 'Clases de prueba', 'Bateria Guillermo Diaz Abr 2026']);
    expect(links[0]?.to).toBe('/curso/produccion-musical?utm_source=instagram&utm_medium=social&utm_campaign=instagram_public_links');
  });
});
