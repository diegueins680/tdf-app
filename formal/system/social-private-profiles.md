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
  who follows only the artist.
- Inside the club they stay visible to the club. A post in an artist's club is
  addressed to that club, not to the author's followers; hiding it there would
  break the club's conversations. The author shows there with name and photo, which
  a private profile shows to everyone.
- Notices carry no name, like chat notices: "Nueva solicitud para seguirte" and
  "Solicitud aprobada". The names are on the list the notice opens.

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
Changing from public to private changes no pair row. Going public takes the owner's
account row, which the server's session wrapper already holds, and then only those
waiting requesters' account rows that are free. It never waits for a requester's
row, so it cannot wait on a relationship command that holds the requester and waits
for the owner. A requester whose row is busy at that moment, or whose request
arrives after the rows are taken, is approved as well, without the notice.

A directory block (`interaction_sever_follows`) clears follows without setting the
pair's block flags; it now clears a waiting request too, so going public later does
not turn it into a follow.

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
- **Neighbourhood map** (`GET /social/v2/neighborhood`): the previous rule, and a
  follow that starts or ends at a private profile is drawn, and counted as shared,
  only for a viewer with `open(viewer, that profile)`. The sharing switch of both
  ends still applies. Each item carries `private` and `followRequested`.
- **Listener chart**: the database function returns a private owner's shared chart
  to the owner and to viewers with `open(viewer, owner)`; a signed-out viewer reads
  the chart of a public owner only. The server reads another person's chart only
  through the signed-out endpoint (`GET /music/listeners/{partyId}/top-songs`), so
  today a private owner's chart is shown to the owner alone.
- **Photo wall** (`GET /social/profiles/{partyId}/photos`): the previous rule, and
  additionally `open(viewer, wall owner)` and `open(viewer, author)` for each post.
  Posting on a wall (`POST` on the same path) needs `open(actor, wall owner)`.
- **Own state** (`GET /social/v2/me`): `private`, `privateAllowed` and up to 50
  `followRequests`, oldest first. Every relationship state, including those in
  `GET /social/v2/discover`, carries `followRequested`, `followRequestIncoming`,
  `followedBy` and `private` (the target is private), so a client can tell a
  follow that is immediate from one that needs approval.

## Notices

A trigger after every write of the pair row keeps the inbox (`notification`) in step
with the requests, whoever writes the row:

| Change | Notice |
|---|---|
| A request starts waiting | To the owner: type `social.follow.request`, target `social_follow_request` with the requester's id. Opens the request list. |
| A waiting request becomes a follow (approval, or the profile going public) | To the follower: type `social.follow.approved`, target `party_profile` with the owner's id. The owner's request notice is removed. |
| A request is withdrawn, rejected, blocked or closed | The owner's request notice is removed. Nobody is told. |
| An approved follow ends | The follower's approval notice is removed. |

In-app inbox only: no push and no email. Where the installation keeps an allowlist of
notification types, the migration admits the two new types; without that a refused
notice would cancel the follow.

## Other follow surfaces

- **The older "friends" follow** (`party_follow`). Its writers answer 410 for every
  pair once the canonical graph has been activated (`social_v2_dm_required` reads the
  activation latch), and privacy can be chosen only while that graph is enabled. So a
  private profile cannot receive an older follow. Rows written before activation
  stay as history; they grant no read of a private profile: the feed and profile
  reads do not use them, and event activity also requires `open(viewer, target)`.
- **Follower lists of another person.** No endpoint returns them: `/social/followers`,
  `/social/following` and `/social/friends` are the caller's own lists. The count
  suggestions of the older graph stop at activation. Discover gives no reason drawn
  from who follows whom. The one surface that drew other people's follows was the
  neighbourhood map, covered above.

## Clients

- Web community page: privacy switch, request list with approve and reject, request
  wording on Discover and on the neighbourhood map.
- Mobile (TDF-mobile #328, on current mobile main): the community tab has the
  privacy switch, the request list with approve and reject, and the request, cancel,
  approve, reject and remove actions; the one-tap follow reports a request; the
  neighbourhood map has the request wording; a request notice opens the community
  tab. The mobile commit pinned by this repository is far behind mobile main and
  carries only the generated API types and notification routing.

## Compatibility

Additive. The four-argument `social_v2_preferences` is kept and never changes the
privacy choice, so a server released before this change keeps working after the
migration. A server with this change on a database without the migration works for
every request that does not send `private`. New response fields are optional in the
contract.

## Not covered

- A signed-in read of another person's listener chart. Until it exists, an approved
  follower does not see a private owner's chart, although the database rule admits
  them.
- A complete list of one's followers. The account summary returns the 50 most
  recent relationships. An older follower is removed from that follower's own
  profile page on the web, which shows the removal control to the owner; the
  mobile app has no such control on a profile yet.
- Push or email for the two notices. They reach the in-app inbox only.
- The mobile screens were tested with Jest and not tried on a device.
- The event-activity rule is wired in the server handler and has no automated test
  of its own. The predicate it calls is tested here.

## Verification

`scripts/test-social-private-profiles-sql.py` applies the real foundation,
read-model, profile-read and block-revocation migrations and this migration (twice)
on PostgreSQL 16, with the other tables reduced to the columns read, and checks
each rule above, the notices, the chart, the map, the photo wall, a directory
block, a follow that overlaps a change of privacy in two sessions, and going
public while another session holds a requester's account row. The notification table keeps its
reference to the account, as in production. Tested, not proved: there is no model of these transitions.
