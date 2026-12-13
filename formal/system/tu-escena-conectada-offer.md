# Tu Escena Conectada: what the campaign offers

Status: specified and implemented, 2026-12-13. Bounded model checking and bounded runs of the
code; not a proof. Requirements: CAMP-TEC-OFFER-001, CAMP-TEC-OUTREACH-001,
CAMP-TEC-FOLLOWUP-001. Authority: AUTHORITY-102.

Tu Escena Conectada invites musicians, fans and the people who sustain the scene in Ecuador to
TDF by Instagram message. This document states what an invitation offers, how invitations may
be sent, how TDF answers afterwards and what is charged. The owner approved the list of claims
on 2026-12-13 after it was derived from the messages sent since October 2026, the sign-up
pages and the operating instructions.

## 1. What a person is offered (CAMP-TEC-OFFER-001)

| Segment | Offer | Address opens | A new account lands on |
| --- | --- | --- | --- |
| Artist or band | Start an artist profile, gather the links to its music, explore other projects | Sign-up with artist intent | `/artista/crear`, where the account creates its profile without waiting for approval |
| Fan | Discover profiles and follow artists | Sign-up with fan intent | `/fans` |
| DJ or producer | Explore profiles and releases, follow artists | Sign-up with professional intent | `/fans` |
| Musician without a verified role | Explore profiles and releases, follow a first project | General sign-up | `/fans` |
| Venue, collective or media outlet | Create the profile of the space, collective or outlet to connect with artists and audience | General sign-up | `/mis-clasificados`, where it creates and publishes an organisation or venue profile |
| Earlier conversation with TDF | Open an account and help test the platform and the mobile app | General sign-up, and the mobile guide at `/app` | `/fans` |

Rules that hold for every segment:

- The account, the artist profile and the organisation profile are free. The campaign service
  includes 5 GB free. Section 4 covers what is charged.
- The mobile app is offered for testing. An invitation or an answer may say it will be
  published soon and ask for help testing it; it never offers a download.
- An address is on `https://www.tdfrecords.net`, path `/login` or `/app`, and carries
  `utm_source=instagram`, `utm_medium=dm`, `utm_campaign=tu_escena_conectada_piloto` and a
  `utm_content` label that names the segment. The label never names the person.
- A message starts with a greeting to the person, ends with `— TDF Records` and never carries
  the line "Si no te interesa…", which was retired on 2026-10-12.
- The `roles` parameter of an address is a hint about intent. It grants nothing. The artist
  role is self-granted by the existing policy `artist.self-service.artist` when the person
  creates the profile (AUTH-ARTIST-INVITE-001 covers the separate personal invitation links).
- An invitation promises no plays, bookings, reach, courses, marketplace, tips or events.

Implementation: `ops/hetzner/tu_escena_offer.py` holds the addresses, the message bodies and
`violations`, which says why a drafted invitation may not be sent.
`formal/campaign/offer-links.json` is the published list of addresses; the Python tests keep
it equal to the rules and the web tests (`tdf-hq-ui/src/utils/loginRouting.test.ts`) take a
new account through every published address to the page in the table.

Open: collectives and media outlets use the existing organisation profile kind; the directory
has no kind of their own. The public directory filter by kind covers person, artist, band and
project only.

## 2. How invitations are sent (CAMP-TEC-OUTREACH-001)

- At most 20 profiles are reached in one day in Quito, across every operator and session.
- Invitations start between 08:00 and 23:00 in Quito.
- A profile is invited once. After the invitation TDF writes to it only in reply.
- A profile that declined, or whose account refuses the message, is never invited again. This
  also keeps the promise made by the invitations sent before 2026-10-12.
- An attempt whose outcome is unknown is checked against the thread before anything else is
  sent to that profile. A reservation left from an earlier day counts as unknown.
- A refusal shown at once gives its place in the day back. A profile that was reached keeps
  its place even if it declines later.

Model: `formal/campaign/OutreachAdmission.tla` with seven controls. Implementation: the ledger
`ops/hetzner/tu_escena_outreach.py`, whose decision and write are one SQLite transaction.
`formal/campaign/outreach_refinement.py` requires the ledger and the model to have the same
reachable states and transitions under the model's bounds.

Outside what is verified: operators write and send the messages by hand in Instagram. The
ledger records what they report and refuses a step that breaks a rule; it cannot see a
message sent without consulting it. Checking identity, relevance, language and age before
writing is the operator's work.

## 3. How TDF answers (CAMP-TEC-FOLLOWUP-001)

The service `ops/hetzner/tu_escena_followup.py` answers only:

- an explicit question in Spanish about registering or about the app,
- once per message, within 24 hours of it and between 08:00 and 23:00 in Quito,
- in a thread that holds a campaign invitation from TDF,
- with the help of the segment that invitation was for,
- unless the person asked to stop, a member of the team already answered, or an earlier
  answer to this person has an unknown outcome.

The service reads the whole thread before answering, so an older request to stop is found and
the original invitation keeps deciding which help applies. A thread too long to read whole
gets no automatic answer.

Prices, commercial questions, other subjects and unclear messages are noted in the contact for
the team. A request to stop closes the follow-up for that person.

Model: `formal/campaign/FollowUp.tla` with eight controls.
`formal/campaign/followup_conformance.py` runs the service code through every sequence of the
model's environment actions within its bounds and checks the same rules, then breaks each
guard and requires the matching rule to fail.

## 4. What is charged

The account, the artist profile and the organisation profile are free, and the campaign
service includes 5 GB free. The owner decided on 2026-12-13 to create and offer paid plans.
They are specified and built in a separate change; until it lands nothing is sold.

## Evidence

`bash scripts/verify-event-operations-formal.sh` runs the two models, their 15 controls, the
two runs of the code and the unit tests of the rules. `formal/campaign/README.md` records
tool versions, bounds and state counts.
