import { jest } from '@jest/globals';
const get = jest.fn<() => Promise<unknown>>();
const post = jest.fn<() => Promise<unknown>>();
const put = jest.fn<() => Promise<unknown>>();
jest.unstable_mockModule('./client', () => ({ get, post, put }));
const { SocialV2 } = await import('./socialV2');
const state = { partyId: 2, revision: 1, following: false, requested: true, incoming: false,
  connected: false, blocked: false, muted: false, dismissed: false };
beforeEach(() => { jest.clearAllMocks(); });
it('sends only own authenticated intent and explicit revision/request identity', async () => {
  post.mockResolvedValue(state);
  expect(await SocialV2.command(2, 'request', 0, 'retry-key')).toEqual(state);
  expect(post).toHaveBeenCalledWith('/social/v2/relationships/2', {
    operation: 'request', expectedRevision: 0, requestKey: 'retry-key',
  });
});
it('sends the privacy choice only when the owner changes it', async () => {
  put.mockResolvedValue({ discoverable: true, personalized: false, revision: 4, private: true });
  expect(await SocialV2.preferences({ discoverable: true, personalized: false, private: true }, 3))
    .toEqual({ discoverable: true, personalized: false, revision: 4, private: true });
  expect(put).toHaveBeenLastCalledWith('/social/v2/preferences', {
    discoverable: true, personalized: false, private: true, expectedRevision: 3,
  });
  await SocialV2.preferences({ discoverable: true, personalized: false }, 4);
  expect(put).toHaveBeenLastCalledWith('/social/v2/preferences', {
    discoverable: true, personalized: false, expectedRevision: 4,
  });
});
it('reads the follow request state and the owner approval command', async () => {
  const waiting = { ...state, followRequested: true, followRequestIncoming: false, followedBy: false, private: true };
  get.mockResolvedValue(waiting);
  expect(await SocialV2.relationship(2)).toEqual(waiting);
  post.mockResolvedValue({ ...state, followedBy: true });
  await SocialV2.command(2, 'approve', 1, 'approve-key');
  expect(post).toHaveBeenCalledWith('/social/v2/relationships/2', {
    operation: 'approve', expectedRevision: 1, requestKey: 'approve-key',
  });
  get.mockResolvedValue({ ...state, followRequested: 'yes' });
  await expect(SocialV2.relationship(2)).rejects.toThrow();
});
it('reads the profile of a server without private profiles', async () => {
  get.mockResolvedValue({ discoverable: false, personalized: true, revision: 0, relationships: [] });
  const profile = await SocialV2.me();
  expect(profile.private).toBeUndefined();
  expect(profile.followRequests).toBeUndefined();
});

test('a follow request is read with only the fields the contract requires', async () => {
  const mine = { discoverable: false, personalized: true, revision: 0, relationships: [] };
  const followRequests = [{ partyId: 11, revision: 6, displayName: 'Mar' }];
  get.mockResolvedValue({ ...mine, followRequests });
  await expect(SocialV2.me()).resolves.toMatchObject({ followRequests });
  get.mockResolvedValue({ ...mine, followRequests: [{ partyId: 11, revision: 6 }] });
  await expect(SocialV2.me()).rejects.toThrow();
});
it('rejects unsafe IDs and cursors before transport', async () => {
  await expect(SocialV2.relationship(Number.MAX_SAFE_INTEGER + 1)).rejects.toThrow();
  await expect(SocialV2.following('1&actor=3')).rejects.toThrow();
  expect(get).not.toHaveBeenCalled();
});
it('does not round the bigint cursor through JavaScript numbers', async () => {
  get.mockResolvedValue({ items: [], nextCursor: null });
  await SocialV2.following('9007199254740993');
  expect(get).toHaveBeenCalledWith('/social/v2/following?limit=20&cursor=9007199254740993');
});
it('rejects a malformed server permission state', async () => {
  get.mockResolvedValue({ ...state, connected: 'true' });
  await expect(SocialV2.relationship(2)).rejects.toThrow();
});
it('rejects an unknown explanation instead of displaying arbitrary server text', async () => {
  get.mockResolvedValue({ personalized: true, items: [{ partyId: 2, displayName: 'A', reason: 'private_purchase', relationship: state }] });
  await expect(SocialV2.discover()).rejects.toThrow();
});
it('rejects an oversized discovery page before validating its elements', async () => {
  // The wire contract allows at most 50 entries. Reading even the first
  // element of an oversized page regresses the Zod collection-size fix.
  const readPartyId = jest.fn(() => 2);
  const item = { get partyId() { return readPartyId(); }, displayName: 'A',
    reason: 'public_profile', relationship: state };
  get.mockResolvedValue({ personalized: true, items: Array(51).fill(item) });
  await expect(SocialV2.discover()).rejects.toMatchObject({
    issues: [expect.objectContaining({ code: 'too_big', path: ['items'], maximum: 50 })],
  });
  expect(readPartyId).not.toHaveBeenCalled();
});
it('still validates every element of a discovery page at the size limit', async () => {
  const item = { partyId: 2, displayName: 'A', reason: 'public_profile', relationship: state };
  const page = { personalized: true, items: Array(50).fill(item) };
  get.mockResolvedValue(page);
  await expect(SocialV2.discover()).resolves.toEqual(page);
  get.mockResolvedValue({ ...page, items: [...page.items.slice(1), { ...item, partyId: 0 }] });
  await expect(SocialV2.discover()).rejects.toThrow();
});
it('sends opt-out independently of profile discoverability', async () => {
  put.mockResolvedValue({ discoverable: true, personalized: false, revision: 3 });
  await SocialV2.preferences({ discoverable: true, personalized: false }, 2);
  expect(put).toHaveBeenCalledWith('/social/v2/preferences', {
    discoverable: true, personalized: false, expectedRevision: 2,
  });
});
