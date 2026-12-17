import { jest } from '@jest/globals';
import { fireEvent, render, screen } from '@testing-library/react';

const post = jest.fn<() => Promise<void>>();
const postEmpty = jest.fn<() => Promise<string>>();
jest.unstable_mockModule('../api/client', () => ({ post, postEmpty }));
const { default: CommunityReferralPanel } = await import('./CommunityReferralPanel');

test('requires explicit consent and confirms a referral only after server acceptance', async () => {
  render(<CommunityReferralPanel />);
  fireEvent.click(screen.getByText('Invitaciones de la comunidad'));
  fireEvent.change(await screen.findByLabelText('Código de quien te invitó'), { target: { value: ' sample ' } });
  const submit = screen.getByRole('button', { name: 'Registrar referido' });
  expect((submit as HTMLButtonElement).disabled).toBe(true);
  expect(post).not.toHaveBeenCalled();
  fireEvent.click(screen.getByRole('checkbox'));
  post.mockRejectedValueOnce(new Error('conflict')).mockResolvedValueOnce(undefined);
  fireEvent.click(submit);
  await screen.findByText(/No pudimos registrar/);
  expect(screen.queryByText('Registramos tu referido.')).toBeNull();
  fireEvent.click(submit);
  await screen.findByText('Registramos tu referido.');
  expect(post).toHaveBeenCalledWith('/community-referrals/claim', {
    referralToken: 'sample', consentToAttribution: true,
  });
  expect(postEmpty).not.toHaveBeenCalled();
});
