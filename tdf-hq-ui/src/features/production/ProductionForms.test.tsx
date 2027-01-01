import { jest } from '@jest/globals';
import { act } from 'react';
import { createRoot } from 'react-dom/client';
import { fireEvent, within } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import type { Action } from '../../api/productions';

jest.unstable_mockModule('../../api/label', () => ({ Label: { listTracks: jest.fn() } }));
jest.unstable_mockModule('../../session/SessionContext', () => ({
  useSession: () => ({ session: { partyId: 1, roles: ['engineer'] } }),
}));
const { CreateProject } = await import('./ProductionForms');

// PM-PROJECT-001: a contest needs no songs and starts from the Batalla de Bandas stages.
it('creates a contest without songs from the Batalla de Bandas template', async () => {
  (globalThis as typeof globalThis & { IS_REACT_ACT_ENVIRONMENT: boolean }).IS_REACT_ACT_ENVIRONMENT = true;
  const save = jest.fn<(body: Action) => void>();
  const container = document.createElement('div'); document.body.append(container);
  const root = createRoot(container), ui = within(container);
  try {
    await act(async () => {
      root.render(<QueryClientProvider client={new QueryClient()}><CreateProject save={save} /></QueryClientProvider>);
    });
    const songs = ui.getByRole('textbox', { name: /Canciones, una por línea/ });
    expect(songs.matches(':required')).toBe(true);
    await act(async () => { fireEvent.change(ui.getByRole('combobox', { name: 'Tipo de proyecto' }), { target: { value: 'Concurso' } }); });
    expect(songs.matches(':required')).toBe(false);
    fireEvent.change(ui.getByRole('textbox', { name: /Nombre del proyecto/ }), { target: { value: 'Batalla de Bandas 2027' } });
    fireEvent.change(container.querySelector('input[name="delivery"]')!, { target: { value: '2027-02-21' } });
    await act(async () => { fireEvent.submit(container.querySelector('form')!); });
    expect(save).toHaveBeenCalledWith(expect.objectContaining({
      format: 'Concurso', delivery: '2027-02-21', songs: [],
      template: [
        { name: 'Postulaciones', days: 30 }, { name: 'Preselección', days: 2 }, { name: 'Competencia de fans', days: 5 },
        { name: 'Anuncio del ganador', days: 4 }, { name: 'Grabación del premio', days: 10 },
      ],
    }));
  } finally {
    await act(async () => { root.unmount(); }); container.remove();
  }
});

it('shows the template whose stages a project type change applies', async () => {
  (globalThis as typeof globalThis & { IS_REACT_ACT_ENVIRONMENT: boolean }).IS_REACT_ACT_ENVIRONMENT = true;
  const container = document.createElement('div'); document.body.append(container);
  const root = createRoot(container), ui = within(container);
  try {
    await act(async () => {
      root.render(<QueryClientProvider client={new QueryClient()}><CreateProject save={jest.fn<(body: Action) => void>()} /></QueryClientProvider>);
    });
    const template = container.querySelector<HTMLSelectElement>('select[aria-label="Plantilla de etapas"]')!;
    expect(template.value).toBe('Producción musical');
    await act(async () => { fireEvent.change(template, { target: { value: 'Evento' } }); });
    expect(template.value).toBe('Evento');
    await act(async () => { fireEvent.change(ui.getByRole('combobox', { name: 'Tipo de proyecto' }), { target: { value: 'Concurso' } }); });
    expect(template.value).toBe('Batalla de Bandas');
  } finally {
    await act(async () => { root.unmount(); }); container.remove();
  }
});
