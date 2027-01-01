# Tu Escena Conectada: what the campaign offers

Status: specified and implemented, 2026-12-13. Bounded model checking and bounded runs of the
code; not a proof. Requirements: CAMP-TEC-OFFER-001, CAMP-TEC-OUTREACH-001,
CAMP-TEC-FOLLOWUP-001, CAMP-PLAN-001. Authority: AUTHORITY-102.

Tu Escena Conectada invites musicians, fans and the people who sustain the scene in Ecuador to
TDF by Instagram message. This document states what an invitation offers, how invitations may
be sent, how TDF answers afterwards and what is charged. The owner approved the list of claims
on 2026-12-13 after it was derived from the messages sent since October 2026, the sign-up
pages and the operating instructions.

On 2026-12-26 one segment was added for the call for applications of Batalla de Bandas 2027,
an edition of the music contests (EVENT-MUSIC-CONTEST-001): the same account, ledger, limit
and hours carry the invitation to apply. The wording of that invitation awaits the owner's
approval. Nothing in the earlier segments changed.

## 1. What a person is offered (CAMP-TEC-OFFER-001)

| Segment | Offer | Address opens | A new account lands on |
| --- | --- | --- | --- |
| Artist or band | Start an artist profile, gather the links to its music, explore other projects | Sign-up with artist intent | `/artista/crear`, where the account creates its profile without waiting for approval |
| Fan | Discover profiles and follow artists | Sign-up with fan intent | `/fans` |
| DJ or producer | Explore profiles and releases, follow artists | Sign-up with professional intent | `/fans` |
| Musician without a verified role | Explore profiles and releases, follow a first project | General sign-up | `/fans` |
| Venue, collective or media outlet | Create the profile of the space, collective or outlet to connect with artists and audience | General sign-up | `/mis-clasificados`, where it creates and publishes an organisation or venue profile |
| Earlier conversation with TDF | Open an account and help test the platform and the mobile app | General sign-up, and the mobile guide at `/app` | `/fans` |
| Band invited to Batalla de Bandas 2027 | Apply to the free call with one original song until 2 February 2027 | The contest page, public and without sign-up parameters | `/concursos/batalla-de-bandas-2027`: the page offers the login to a visitor who is not signed in and the login returns to it |

Rules that hold for every segment:

- The account, the artist profile and the organisation profile are free. The campaign service
  includes 5 GB free. Paid plans are in section 4.
- The mobile app is offered for testing. An invitation or an answer may say it will be
  published soon and ask for help testing it; it never offers a download.
- An address is on `https://www.tdfrecords.net`, path `/login` or `/app`, and carries
  `utm_source=instagram`, `utm_medium=dm`, `utm_campaign=tu_escena_conectada_piloto` and a
  `utm_content` label that names the segment. The label never names the person. The contest
  address alone has the path `/concursos/batalla-de-bandas-2027` and
  `utm_campaign=batalla_de_bandas_2027`, with the labels `batalla_a` and `batalla_b`.
- A message starts with a greeting to the person, ends with `— TDF Records` and never carries
  the line "Si no te interesa…", which was retired on 2026-10-12.
- The `roles` parameter of an address is a hint about intent. It grants nothing. The artist
  role is self-granted by the existing policy `artist.self-service.artist` when the person
  creates the profile (AUTH-ARTIST-INVITE-001 covers the separate personal invitation links).
- An invitation promises no plays, bookings, reach, courses, marketplace, tips or events.
  The contest invitation names the prize the call gives the winning band (a live session
  recorded at the studio in Quito: up to 5 songs, audio and video, mixing and mastering) and
  promises it to no one it invites.
- The contest invitation is valid while the call takes applications. From 2027-02-03 00:00
  in Quito a draft checked for that segment is refused (`convocatoria_cerrada`). The other
  segments have no end.

Implementation: `ops/hetzner/tu_escena_offer.py` holds the addresses, the message bodies and
`violations`, which says why a drafted invitation may not be sent.
`formal/campaign/offer-links.json` is the published list of addresses; the Python tests keep
it equal to the rules and the web tests (`tdf-hq-ui/src/utils/loginRouting.test.ts`) take a
new account through every published address to the page in the table.

Open: collectives and media outlets use the existing organisation profile kind; the directory
has no kind of their own. The public directory filter by kind covers person, artist, band and
project only.

Open: the contest address leads to the edition `batalla-de-bandas-2027`, which is published
separately from these rules. The rules do not check that the page exists or that the dates
of the edition match the date written here and in the invitation; whoever starts the
invitations confirms both.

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
- A contest invitation is an invitation like any other: it takes one of the same 20 places,
  starts in the same hours, and a profile invited in any segment is not invited again in
  another. The ledger refuses to reserve one from 2027-02-03 00:00 in Quito
  (`convocatoria_cerrada`), before any other rule is read. A reservation made before that
  moment is confirmed, refused or reconciled as usual.

Model: `formal/campaign/OutreachAdmission.tla` with seven controls. Implementation: the ledger
`ops/hetzner/tu_escena_outreach.py`, whose decision and write are one SQLite transaction.
`formal/campaign/outreach_refinement.py` requires the ledger and the model to have the same
reachable states and transitions under the model's bounds. The model has no segments: its
rules apply to every invitation. The end of the contest segment is not in the model; it only
removes reservations the model allows, and the unit tests cover it.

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

A contest invitation is not a campaign invitation for this service: it has no automatic help
for the contest, so a thread that holds only that invitation gets no automatic answer and
the team replies.

Model: `formal/campaign/FollowUp.tla` with eight controls.
`formal/campaign/followup_conformance.py` runs the service code through every sequence of the
model's environment actions within its bounds and checks the same rules, then breaks each
guard and requires the matching rule to fail.

## 4. What is charged (CAMP-PLAN-001)

| Plan | USD per 30 days | Space | Active campaigns | Exported minutes per month |
| --- | ---: | ---: | ---: | ---: |
| Free | 0 | 5 GB | 1 | 15 |
| Artist | 9 | 25 GB | 3 | 60 |
| Pro | 19 | 100 GB | 10 | 180 |
| Team | 49 | 500 GB | 25 | 600 |

- A paid plan is bought for 1 to 12 periods of 30 days, paid by bank transfer with the code
  the request shows. There is no automatic charge and no renewal.
- The buyer submits the bank's reference. An administrator other than the buyer confirms the
  payment and approves, or declines with a reason. A decision is final.
- Approval creates one grant. A further period of the same plan starts when the paid one ends.
  A higher plan applies at once.
- When a grant ends the account is on the free plan again. Nothing stored is removed; new
  uploads wait until the account is within its allowance.
- Plans are on sale only where payment instructions are configured
  (`PLAN_PAYMENT_INSTRUCTIONS`). Without them the request is refused.

Model: `formal/campaign/PlanGrant.tla` with five controls. Implementation:
`services/campaign-platform/plans.py` and the quota in `domain.py`.
`formal/campaign/plan_conformance.py` runs that code through every sequence of the model's
actions within its bounds, then removes one guard at a time from the source.

Outside what is verified: whether a transfer arrived is the administrator's judgement. No
invoice is issued by this flow. The unified checkout of the main backend is not used: it has
no route for subscriptions on any provider, and bank transfer there is one-time only.

## Evidence

`bash scripts/verify-event-operations-formal.sh` runs the three models, their 20 controls, the
three runs of the code and the unit tests of the rules. `formal/campaign/README.md` records
tool versions, bounds and state counts.
