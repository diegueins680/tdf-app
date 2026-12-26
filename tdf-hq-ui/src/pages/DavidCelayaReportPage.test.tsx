import { jest } from '@jest/globals';
import { cleanup, render, screen } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';
import type { ReactNode } from 'react';

const getMock = jest.fn<(path: string, init?: RequestInit) => Promise<unknown>>();
class ApiError extends Error { status = 500; }
jest.unstable_mockModule('../api/client', () => ({ get: getMock, ApiError }));
jest.unstable_mockModule('../session/SessionContext', () => ({ useSession: () => ({ session: { partyId: 7 }, loading: false }) }));
jest.unstable_mockModule('../auth/authEvents', () => ({ getAuthSessionEpoch: () => 1 }));
jest.unstable_mockModule('../components/PageShell', () => ({
  default: ({ title, children }: { title: string; children: ReactNode }) => <main><h1>{title}</h1>{children}</main>,
}));
const { default: Page } = await import('./DavidCelayaReportPage');

const statement = {
  kind: 'reviewed-statement', cutoffDate: '2030-03-06', summary: 'Resumen de prueba', evidence: [], scope: 'Alcance de prueba',
};
// Synthetic figures; the real ones live only in the private report document.
const workLog = {
  personName: 'Titular de prueba', reportTitle: 'Reporte de cuenta', periodLabel: '1 de marzo de 2030', hourlyRateCents: 1_000,
  notes: 'Ejemplo sintético.', workBlocks: [{
    id: 'a', date: '2030-03-01', startTime: '10:00:00', endTime: '13:00:00', startPhotoLabel: 'Foto 1', endPhotoLabel: 'Foto 2',
    description: 'Bloque de prueba.', discountHours: 1, discountReason: 'Prueba.',
  }],
};
const mount = (view: string) => render(<MemoryRouter initialEntries={[`/finanzas/reporte-david-celaya${view}`]}><Page /></MemoryRouter>);

beforeEach(() => {
  getMock.mockReset();
  URL.createObjectURL = jest.fn(() => 'blob:synthetic');
  URL.revokeObjectURL = jest.fn();
});
afterEach(cleanup);

it('shows the work log that arrives with the private statement', async () => {
  getMock.mockResolvedValue({ ...statement, workLog });
  mount('?vista=jornadas');
  expect(await screen.findByText('Titular de prueba')).toBeTruthy();
  expect(getMock.mock.calls[0]?.[0]).toBe('/session/reports/david-celaya');
  expect(screen.getByText(/2h facturables netas, 2 capturas de evidencia/)).toBeTruthy();
  expect(screen.getAllByText('$20,00').length).toBeGreaterThan(0);
  expect(screen.getByRole('link', { name: 'Ver arriendo y servicios' })).toBeTruthy();
});

it('says that the work log is not loaded when the private document does not carry one', async () => {
  getMock.mockResolvedValue(statement);
  mount('?vista=jornadas');
  expect(await screen.findByText('Las jornadas de trabajo de esta cuenta todavía no están cargadas.')).toBeTruthy();
});

it('keeps the statement as the default view, without the work log figures', async () => {
  getMock.mockResolvedValue({ ...statement, workLog });
  mount('');
  expect(await screen.findByText('Resumen de prueba')).toBeTruthy();
  expect(screen.queryByText(/facturables netas/)).toBeNull();
  expect(screen.getByRole('link', { name: 'Ver jornadas de trabajo' })).toBeTruthy();
});
