import { act } from 'react';
import { createRoot } from 'react-dom/client';
import DonationPage from './DonationPage';

(globalThis as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT = true;

describe('DonationPage', () => {
  it('names the page with one h1 and explains the transfer without English jargon', async () => {
    const container = document.createElement('div');
    document.body.appendChild(container);
    const root = createRoot(container);
    await act(async () => { root.render(<DonationPage />); });
    try {
      expect(document.title).toBe('Donaciones · TDF Records');
      const headings = container.querySelectorAll('h1');
      expect(headings).toHaveLength(1);
      expect(headings[0]?.textContent).toBe('Apoya con Cardano (ADA)');
      expect(container.textContent).toContain('Revisa la comisión de la red antes de enviar.');
      expect(container.textContent).toContain('el identificador de la transacción');
      expect(container.textContent).not.toMatch(/\bfees\b|\bhash\b|\bwallet\b|\bMemo\b/i);
    } finally {
      await act(async () => { root.unmount(); });
      document.body.removeChild(container);
    }
  });
});
