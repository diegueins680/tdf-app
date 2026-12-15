import { jest } from '@jest/globals';
import { cleanup, render, screen } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';

jest.unstable_mockModule('../contexts/LocalePreferencesContext', () => ({ useLocalePreferences: () => ({ locale: 'es' }) }));
const { default: PublicReputationRightsPage } = await import('./PublicReputationRightsPage');

afterEach(cleanup);

function namesThePage(view: NonNullable<Parameters<typeof PublicReputationRightsPage>[0]['view']>, title: string) {
  it(`names the ${view} page in the tab and in its only first-level heading, and writes to the .net address`, () => {
    render(<MemoryRouter><PublicReputationRightsPage view={view} /></MemoryRouter>);
    const headings = screen.getAllByRole('heading', { level: 1 });
    expect(headings).toHaveLength(1);
    expect(headings[0]?.textContent).toBe(title);
    expect(document.title).toBe(`${title} · TDF Records`);
    expect(screen.getByRole('link', { name: 'privacidad@tdfrecords.net' }).getAttribute('href')).toBe('mailto:privacidad@tdfrecords.net');
    expect(document.body.innerHTML).not.toContain('tdfrecords.com');
  });
}

namesThePage('privacy', 'Privacidad y reputación');
namesThePage('appeal', 'Solicitudes de revisión de reputación');
namesThePage('calculation', 'Cómo se calcula la reputación contextual');
