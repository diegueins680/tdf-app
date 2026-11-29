import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';

import type { ConnectOnboardingLinkRequest, ConnectOnboardingLinkResponse } from '../api/admin';

(globalThis as typeof globalThis & { IS_REACT_ACT_ENVIRONMENT: boolean }).IS_REACT_ACT_ENVIRONMENT = true;

const createLinkMock =
  jest.fn<(artistId: number, payload: ConnectOnboardingLinkRequest) => Promise<ConnectOnboardingLinkResponse>>();

jest.unstable_mockModule('../api/admin', () => ({
  Admin: {
    createArtistConnectOnboardingLink: (artistId: number, payload: ConnectOnboardingLinkRequest) =>
      createLinkMock(artistId, payload),
  },
}));

const { default: ArtistConnectOnboardingDialog } = await import('./ArtistConnectOnboardingDialog');

const flushPromises = () => new Promise<void>((resolve) => setTimeout(resolve, 0));
const settle = async () => {
  await act(async () => {
    await flushPromises();
    await flushPromises();
  });
};

const onboardingUrl = 'https://connect.stripe.test/setup/e/acct_test_7/xyz';
const pageUrl = () => `${window.location.origin}${window.location.pathname}`;

async function renderDialog(onClose: () => void = () => undefined) {
  const container = document.createElement('div');
  document.body.appendChild(container);
  const queryClient = new QueryClient({ defaultOptions: { queries: { retry: false }, mutations: { retry: false } } });
  let root: Root | null = createRoot(container);
  await act(async () => {
    root?.render(
      <QueryClientProvider client={queryClient}>
        <ArtistConnectOnboardingDialog artist={{ artistId: 7, displayName: 'Banda Sur' }} onClose={onClose} />
      </QueryClientProvider>,
    );
    await flushPromises();
  });
  return async () => {
    await act(async () => {
      root?.unmount();
      await flushPromises();
    });
    root = null;
    queryClient.clear();
    container.remove();
  };
}

const text = () => document.body.textContent ?? '';
const button = (label: string) => {
  const match = Array.from(document.body.querySelectorAll<HTMLButtonElement>('button')).find(
    (candidate) => (candidate.textContent ?? '').trim() === label,
  );
  if (!match) throw new Error(`Button not found: ${label}`);
  return match;
};
const click = async (element: HTMLElement) => {
  await act(async () => {
    element.dispatchEvent(new MouseEvent('click', { bubbles: true }));
    await flushPromises();
  });
  await settle();
};
const countryInput = () => {
  const input = document.body.querySelector<HTMLInputElement>('[role="dialog"] input[aria-label="País de la cuenta"]');
  if (!input) throw new Error('Country input not found');
  return input;
};
const typeCountry = async (value: string) => {
  const valueSetter = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')?.set;
  if (!valueSetter) throw new Error('Input value setter not found');
  await act(async () => {
    valueSetter.call(countryInput(), value);
    countryInput().dispatchEvent(new Event('input', { bubbles: true }));
    await flushPromises();
  });
};

describe('ArtistConnectOnboardingDialog', () => {
  beforeEach(() => {
    createLinkMock.mockReset();
  });

  it('requests a link for Ecuador by default and reports a newly created account with open and copy actions', async () => {
    createLinkMock.mockResolvedValue({
      colAccountId: 'acct_test_7',
      colOnboardingUrl: onboardingUrl,
      colAccountCreated: true,
    });
    const writeText = jest.fn<(value: string) => Promise<void>>().mockResolvedValue(undefined);
    Object.defineProperty(navigator, 'clipboard', { configurable: true, value: { writeText } });
    const unmount = await renderDialog();

    try {
      expect(text()).toContain('Conectar pagos de Banda Sur');
      expect(countryInput().value).toBe('EC');
      await click(button('Generar enlace'));

      expect(createLinkMock).toHaveBeenCalledTimes(1);
      expect(createLinkMock).toHaveBeenCalledWith(7, {
        colRefreshUrl: pageUrl(),
        colReturnUrl: pageUrl(),
        colCountry: 'EC',
      });
      expect(text()).toContain('Se creó una cuenta de Stripe nueva (acct_test_7).');
      const openLink = Array.from(document.body.querySelectorAll<HTMLAnchorElement>('a')).find(
        (anchor) => (anchor.textContent ?? '').trim() === 'Abrir enlace',
      );
      expect(openLink?.getAttribute('href')).toBe(onboardingUrl);
      expect(openLink?.getAttribute('target')).toBe('_blank');
      expect(openLink?.getAttribute('rel')).toBe('noopener noreferrer');

      await click(button('Copiar enlace'));
      expect(writeText).toHaveBeenCalledWith(onboardingUrl);
      expect(text()).toContain('Enlace copiado.');
    } finally {
      await unmount();
    }
  });

  it('sends a typed country in upper case and says when the existing account was reused', async () => {
    createLinkMock.mockResolvedValue({
      colAccountId: 'acct_test_7',
      colOnboardingUrl: onboardingUrl,
      colAccountCreated: false,
    });
    const unmount = await renderDialog();

    try {
      await typeCountry('us');
      await click(button('Generar enlace'));

      expect(createLinkMock).toHaveBeenCalledWith(7, expect.objectContaining({ colCountry: 'US' }));
      expect(text()).toContain('Se reutilizó la cuenta de Stripe existente (acct_test_7).');
      expect(text()).not.toContain('Se creó una cuenta de Stripe nueva');
    } finally {
      await unmount();
    }
  });

  it('offers Ecuador and the United States as one-click countries', async () => {
    createLinkMock.mockResolvedValue({
      colAccountId: 'acct_test_7',
      colOnboardingUrl: onboardingUrl,
      colAccountCreated: true,
    });
    const unmount = await renderDialog();
    const chip = (label: string) => {
      const match = Array.from(document.body.querySelectorAll<HTMLElement>('[role="button"]')).find(
        (candidate) => (candidate.textContent ?? '').trim() === label,
      );
      if (!match) throw new Error(`Chip not found: ${label}`);
      return match;
    };

    try {
      await click(chip('Estados Unidos (US)'));
      expect(countryInput().value).toBe('US');
      await click(chip('Ecuador (EC)'));
      expect(countryInput().value).toBe('EC');
      await click(chip('Estados Unidos (US)'));
      await click(button('Generar enlace'));
      expect(createLinkMock).toHaveBeenCalledWith(7, expect.objectContaining({ colCountry: 'US' }));
    } finally {
      await unmount();
    }
  });

  it('blocks a country that is not two letters', async () => {
    const unmount = await renderDialog();

    try {
      await typeCountry('E');
      expect(text()).toContain('Escribe un código de país de 2 letras, por ejemplo EC o US.');
      expect(button('Generar enlace').disabled).toBe(true);
      await typeCountry('E1');
      expect(button('Generar enlace').disabled).toBe(true);
      expect(createLinkMock).not.toHaveBeenCalled();
    } finally {
      await unmount();
    }
  });

  it('shows the backend error text and lets the admin retry', async () => {
    createLinkMock.mockRejectedValueOnce(new Error('colRefreshUrl and colReturnUrl must be https URLs'));
    createLinkMock.mockResolvedValueOnce({
      colAccountId: 'acct_test_7',
      colOnboardingUrl: onboardingUrl,
      colAccountCreated: false,
    });
    const unmount = await renderDialog();

    try {
      await click(button('Generar enlace'));
      expect(text()).toContain('colRefreshUrl and colReturnUrl must be https URLs');
      expect(text()).not.toContain('Enlace de registro de Stripe');

      await click(button('Generar enlace'));
      expect(text()).not.toContain('colRefreshUrl and colReturnUrl must be https URLs');
      expect(text()).toContain('Se reutilizó la cuenta de Stripe existente (acct_test_7).');
    } finally {
      await unmount();
    }
  });

  it('clears the generated link when the dialog is closed', async () => {
    createLinkMock.mockResolvedValue({
      colAccountId: 'acct_test_7',
      colOnboardingUrl: onboardingUrl,
      colAccountCreated: true,
    });
    const onClose = jest.fn<() => void>();
    const unmount = await renderDialog(onClose);

    try {
      await click(button('Generar enlace'));
      expect(text()).toContain('Se creó una cuenta de Stripe nueva (acct_test_7).');
      await click(button('Cerrar'));
      expect(onClose).toHaveBeenCalledTimes(1);
      expect(text()).not.toContain('Se creó una cuenta de Stripe nueva');
      expect(button('Generar enlace')).toBeDefined();
    } finally {
      await unmount();
    }
  });
});
