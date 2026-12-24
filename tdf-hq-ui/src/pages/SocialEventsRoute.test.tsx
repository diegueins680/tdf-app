/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { Suspense } from 'react';
import { render, screen } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';

jest.unstable_mockModule('./SocialEventsPage', () => ({ default: () => <p>events page</p> }));
jest.unstable_mockModule('./RefundApprovalsPage', () => ({ default: () => <p>refunds page</p> }));

const { default: SocialEventsRoute } = await import('./SocialEventsRoute');

const renderAt = (url: string) => render(
  <MemoryRouter initialEntries={[url]}>
    <Suspense fallback={null}><SocialEventsRoute /></Suspense>
  </MemoryRouter>,
);

describe('SocialEventsRoute', () => {
  it('shows the events page by default', async () => {
    renderAt('/social/eventos?city=Quito');
    expect(await screen.findByText('events page')).toBeTruthy();
  });

  it('shows refund approvals for vista=reembolsos', async () => {
    renderAt('/social/eventos?vista=reembolsos');
    expect(await screen.findByText('refunds page')).toBeTruthy();
  });
});
