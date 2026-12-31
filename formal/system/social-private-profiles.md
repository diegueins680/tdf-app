# Private profiles and follow approval

Requirement `SOCIAL-PRIVATE-PROFILE-001`. Requested by the owner on 2026-12-31:
profiles are public by default; anyone follows a public profile and receives its
content in their feed; the owner of a private profile approves each follow.

The owner decided on 2026-12-31:

1. **People only.** An account with an artist profile is always public. Venue and
   brand pages are not social accounts and are not affected.
2. **Name and photo.** Someone who is not an approved follower of a private profile
   sees its name and photo and can ask to follow it. Bio, city, posts and event
   activity are withheld.
3. **Existing followers stay** when a profile becomes private. The owner can remove
   any of them.
4. **Built on the canonical social graph** (`social_v2_*`), which is off in production
   by default (`SOCIAL_V2_ENABLED` and `social_v2_runtime.enabled`). This change does
   not switch it on. The older "friends" follow (`party_follow`) and the artist follow
   (`fan_follow`) keep their behaviour.

Decided by the implementer and reported to the owner, not asked beforehand:

- Making a private profile public approves the requests that were waiting, because a
  public profile has nobody left to approve them. Rejected requests are not restored.
- A mutual connection (both consents) reads the whole profile, like an approved
  follower.
- A private person's posts in an artist's club do not appear in the feed of someone
  who follows only the artist. The club page itself is not changed.

## State

For two distinct live accounts `a < b`, the pair row holds, per side `x`:
`follow_x` (x follows the other) and `follow_request_x` (x asked and waits). Each
account `p` holds `private_profile(p)`. Define

    private(p) = private_profile(p) and p has no artist profile.

Invariants, kept by a trigger on every write of the pair row, whoever writes it:

- I1. `follow_x` and `follow_request_x` are never both true.
- I2. A pair with a block on either side has no waiting request.

## Transitions

`POST /social/v2/relationships/{partyId}` with the actor taken from the session. All
of them run under the locks, revision check, replay rule and rate limit that
`social_v2_mutate` already had.

| Operation | By | Effect |
|---|---|---|
| `follow` | follower | Target not private, or already followed: `follow := true`. Target private and not yet followed: `follow_request := true`. |
| `unfollow` | follower | `follow := false`, `follow_request := false` (also withdraws a waiting request). |
| `approve` | owner | Needs the other side's waiting request, else `no_request` (409). Then that side's `follow := true`, `follow_request := false`. |
| `reject` | owner | The other side's `follow_request := false`. Nothing else. |
| `remove` | owner | The other side's `follow := false`, `follow_request := false`. |
| `block` | either | As before, and no request is left (I2). |

`PUT /social/v2/preferences` accepts an optional `private`. Absent, the stored choice
is kept and the statement is the one released before this change. `true` is refused
(`invalid`, 400) for an account with an artist profile. Changing from private to
public sets `follow := true` for every waiting request of a pair without a block.
Changing from public to private changes no pair row.

Closing social participation clears follows and requests in both directions.

## Reads

- **Feed** (`GET /social/v2/following`): the previous rule, and additionally a post
  whose author is private is returned only to the author and to accounts whose
  `follow` toward the author is true. A waiting request is not a follow.
- **Profile** (`GET /social/profiles`, `/social/profiles/{partyId}`): the previous
  eligibility. For a private target, bio and city are returned only when
  `open(viewer, target)`: the viewer is the target, follows it, or is mutually
  connected with it, and no block exists. Name and photo are returned as before.
- **Event activity** (`GET /social-events/profiles/{partyId}/rsvp-feed` and
  `GET /social-events/directory-profiles/{slug}/rsvp-feed`): the previous rule and `open(viewer, target)`. On a database
  without this migration the previous rule stands alone.
- **Own state** (`GET /social/v2/me`): `private`, `privateAllowed` and up to 50
  `followRequests`, oldest first. Every relationship state, including those in
  `GET /social/v2/discover`, carries `followRequested`, `followRequestIncoming`,
  `followedBy` and `private` (the target is private), so a client can tell a
  follow that is immediate from one that needs approval.

## Compatibility

Additive. The four-argument `social_v2_preferences` is kept and never changes the
privacy choice, so a server released before this change keeps working after the
migration. A server with this change on a database without the migration works for
every request that does not send `private`. New response fields are optional in the
contract. Mobile has no canonical social screens and is not changed.

## Not covered

Before the canonical graph is switched on for users, these still need the same rule
or an explicit decision (see `docs/social/policy.md`, "Do not activate new privacy
controls until…"):

- Follower and following lists of another person, and mutual counts in suggestions.
- The club page, where a private member's posts stay visible to the club.
- The music neighbourhood map and the listener chart, which have their own sharing
  switches.
- Notifications to the owner when a request arrives and to the follower when it is
  approved. Requests are shown on the community page only.
- The older "friends" follow, which has no approval step. After activation the
  canonical pair governs and that writer is retired (410) for governed pairs.
- Mobile screens.

## Verification

`scripts/test-social-private-profiles-sql.py` applies the real foundation,
read-model, profile-read and block-revocation migrations and this migration (twice)
on PostgreSQL 16, with the other tables reduced to the columns read, and checks
each rule above. Tested, not proved: there is no model of these transitions.
