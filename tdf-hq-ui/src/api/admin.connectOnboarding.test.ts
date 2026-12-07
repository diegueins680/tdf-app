import { jest } from '@jest/globals';

const postMock = jest.fn<(path: string, body: unknown) => Promise<unknown>>();

jest.unstable_mockModule('./client', () => ({
  API_BASE_URL: 'https://api.example.test',
  get: jest.fn(),
  post: postMock,
  put: jest.fn(),
  del: jest.fn(),
  patch: jest.fn(),
}));

const { Admin } = await import('./admin');

describe('Admin.createArtistConnectOnboardingLink', () => {
  it('posts to the party-keyed onboarding route with the request body unchanged', async () => {
    const response = {
      colAccountId: 'acct_test_9',
      colOnboardingUrl: 'https://connect.stripe.test/setup/e/acct_test_9/abc',
      colAccountCreated: true,
    };
    postMock.mockResolvedValue(response);
    const payload = {
      colRefreshUrl: 'https://tdf.example/label/artistas',
      colReturnUrl: 'https://tdf.example/label/artistas',
      colCountry: 'EC',
    };

    await expect(Admin.createArtistConnectOnboardingLink(42, payload)).resolves.toBe(response);
    expect(postMock).toHaveBeenCalledWith('/admin/artists/42/connect/onboarding-link', payload);
  });
});
