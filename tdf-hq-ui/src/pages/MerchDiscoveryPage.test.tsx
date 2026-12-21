import { jest } from '@jest/globals';
import { cleanup, render, screen } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';

const capabilities = jest.fn<() => Promise<{ features: { storefronts: boolean; publicCatalog: boolean } }>>();
jest.unstable_mockModule('../api/merch', () => ({ Merch: { capabilities, storefronts: jest.fn(async () => []) } }));
jest.unstable_mockModule('../api/merchReputation', () => ({ MerchReputation: { store: jest.fn() } }));
jest.unstable_mockModule('../components/merch/MerchReputationSummary', () => ({ MerchReputationSummary: () => null }));
const { default: MerchDiscoveryPage } = await import('./MerchDiscoveryPage');

afterEach(cleanup);

it('gives the closed pilot a heading and a way to the open shop', async () => {
  capabilities.mockResolvedValue({ features: { storefronts: false, publicCatalog: false } });
  render(
    <QueryClientProvider client={new QueryClient({ defaultOptions: { queries: { retry: false } } })}>
      <MemoryRouter><MerchDiscoveryPage /></MemoryRouter>
    </QueryClientProvider>,
  );
  expect((await screen.findByRole('alert')).textContent).toContain('piloto cerrado');
  expect(screen.getByRole('heading', { level: 1, name: 'Merch de artistas' })).toBeTruthy();
  expect(screen.getByRole('link', { name: 'Ir a la tienda de TDF' }).getAttribute('href')).toBe('/marketplace');
});
