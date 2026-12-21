import { jest } from '@jest/globals';
import { cleanup, fireEvent, render } from '@testing-library/react';

const post = jest.fn<(path: string, body: unknown) => Promise<unknown>>();
jest.unstable_mockModule('../../api/client', () => ({ get: jest.fn(), post, put: jest.fn(), patch: jest.fn(), del: jest.fn(), postForm: jest.fn() }));
jest.unstable_mockModule('../../config/apiBase', () => ({ resolveApiBase: () => 'https://api.test' }));
const { premiereEntry, usePremiereEngagement } = await import('./premiereEngagement');
afterEach(() => { cleanup(); post.mockReset(); });

function Player({ signedIn, shown }: { signedIn: boolean; shown: boolean }) {
  const handlers = usePremiereEngagement({ edition: 'spacetrip-2027', entry: 7 }, signedIn, shown);
  // eslint-disable-next-line jsx-a11y/media-has-caption -- Test double for the premiere player.
  return <audio data-testid="player" {...handlers} />;
}

function play(player: HTMLMediaElement, seconds: number) {
  Object.defineProperty(player, 'paused', { configurable: true, value: false });
  Object.defineProperty(player, 'seeking', { configurable: true, value: false });
  let now = 0;
  Object.defineProperty(player, 'currentTime', { configurable: true, get: () => now });
  fireEvent.playing(player);
  for (let step = 0; step < seconds; step++) { now += 1; fireEvent.timeUpdate(player); }
}

it('reads the contest entry that a published premiere stores', () => {
  expect(premiereEntry({ tdfNative: { state: 'ready', contest: { edition: 'spacetrip-2027', entry: 7 } } }))
    .toEqual({ edition: 'spacetrip-2027', entry: 7 });
  expect(premiereEntry({ tdfNative: { state: 'ready' } })).toBeUndefined();
  expect(premiereEntry({ tdfNative: { contest: { edition: '', entry: 7 } } })).toBeUndefined();
  expect(premiereEntry({ tdfNative: { contest: { edition: 'spacetrip-2027', entry: '7' } } })).toBeUndefined();
  expect(premiereEntry(undefined)).toBeUndefined();
});

it('counts the return and one listen after 30 seconds for the same entry', () => {
  post.mockResolvedValue({ saved: true });
  const { getByTestId } = render(<Player signedIn shown />);
  expect(post).toHaveBeenCalledWith('/contests/spacetrip-2027/visit', { entry: 7 });
  play(getByTestId('player') as HTMLMediaElement, 29);
  expect(post).toHaveBeenCalledTimes(1);
  play(getByTestId('player') as HTMLMediaElement, 3);
  expect(post).toHaveBeenLastCalledWith('/contests/spacetrip-2027/listen', { entry: 7 });
  play(getByTestId('player') as HTMLMediaElement, 40);
  expect(post).toHaveBeenCalledTimes(2);
});

it('reports nothing for a visitor who is not signed in', () => {
  const { getByTestId } = render(<Player signedIn={false} shown />);
  play(getByTestId('player') as HTMLMediaElement, 40);
  expect(post).not.toHaveBeenCalled();
});
