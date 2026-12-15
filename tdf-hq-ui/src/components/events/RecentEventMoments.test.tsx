import { jest } from '@jest/globals';
import { act, cleanup, render, screen } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';

const listRecentMoments = jest.fn<(...args: unknown[]) => Promise<unknown[]>>();
jest.unstable_mockModule('../../api/socialEvents', () => ({ SocialEventsAPI: { listRecentMoments } }));
let apiBase = '';
jest.unstable_mockModule('../../config/apiBase', () => ({ resolveApiBase: () => apiBase }));
const { default: RecentEventMoments } = await import('./RecentEventMoments');

const start = Date.parse('2030-01-02T12:00:00Z');
const moment = {
  recentEventId: 'event-1', recentMomentId: 'moment-1', recentEventTitle: 'Synthetic event',
  recentPreviewUrl: null, recentPreviewKind: 'image', recentMomentCount: 1,
  // Just under the 24-hour "Nuevo" boundary when the page loads.
  recentPublishedAt: new Date(start - (24 * 3_600_000 - 30_000)).toISOString(),
};

afterEach(() => { cleanup(); jest.useRealTimers(); listRecentMoments.mockReset(); apiBase = ''; });

it('ages the Nuevo badge and relative time while polling returns the same feed', async () => {
  jest.useFakeTimers({ now: start });
  listRecentMoments.mockResolvedValue([moment]);
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  render(<QueryClientProvider client={client}><MemoryRouter><RecentEventMoments /></MemoryRouter></QueryClientProvider>);
  await act(async () => { await Promise.resolve(); });
  expect(await screen.findByText('Nuevo')).toBeTruthy();
  expect(screen.getByText(/Hace 23 h/)).toBeTruthy();
  await act(async () => { jest.advanceTimersByTime(61_000); await Promise.resolve(); });
  expect(listRecentMoments.mock.calls.length).toBeGreaterThan(1);
  expect(screen.queryByText('Nuevo')).toBeNull();
  expect(screen.getByText(/Hace 1 día/)).toBeTruthy();
  client.clear();
});

it('shows absolute previews when the API base is a same-origin prefix', async () => {
  apiBase = '/api';
  listRecentMoments.mockResolvedValue([{ ...moment, recentPublishedAt: new Date().toISOString(),
    recentPreviewUrl: 'https://media.example.test/moment.jpg' }]);
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  const { container } = render(<QueryClientProvider client={client}><MemoryRouter><RecentEventMoments /></MemoryRouter></QueryClientProvider>);
  await screen.findByText('Synthetic event');
  expect(container.querySelector('img')?.getAttribute('src')).toBe('https://media.example.test/moment.jpg');
  client.clear();
});
