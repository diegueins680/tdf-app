# Event research ingestion

This workflow stores evidence-backed web research separately from published social events. It is intended for Ecuador event discovery where many official ticketing sources expose HTML, social posts, queue pages, or other material that the automated structured-feed cron must not scrape.

## Safety boundary

- Every route under `/social-events/event-research` requires strict administrator access.
- Candidate upserts never create or publish a `social_event`.
- Before explicit pilot approval, the database permits at most 20 active items shared by research and structured discovery across all runs. A linked candidate and its canonical event count once. Discarding an unlinked candidate frees one slot; records are retained. The 2026-09-27 boundary migration enforces this across both writers.
- Pilot approval is an explicit `POST /social-events/event-research/pilot/approve` with a durable reference. It is append-audited and cannot be silently replaced with a different reference.
- `web` discovery sources are registry entries for manual research only. They require an HTTPS official URL and must remain disabled, so the structured-feed cron never treats HTML as a feed.
- A candidate records its IANA timezone, primary source, evidence list, verification time, confidence, source-owned fields, and the complete normalized payload.

## Idempotent batch flow

### Event artwork

Collect the official poster alongside each event's schedule and ticket link. Save the organizer, venue or ticketing page in the research evidence. Check the artwork itself against the event, city and performance. A tour carousel can contain multiple cities, and a ticketing page can advertise a site-wide logo in its sharing metadata.

For a new event with a stable HTTPS image URL and confirmed permission, include the following object in `erCandidatePayload` before materialization:

```json
{"image":{"url":"https://organizer.example/posters/event.jpg","permission":"confirmed"}}
```

For an expiring media URL, retain the original file and its source post. After materialization, the event owner can upload that file under the event's cover image in the editor or send it as multipart field `file` to `POST /social-events/events/{id}/image`. Use the same workflow to fill an empty cover on an already linked event. Check the canonical ID, title and current cover before uploading. An existing correct cover can be reused.

Before closing a published batch, read each `GET /directory/events/{id}` without a session, fetch its `imageUrl`, and verify that it serves the intended artwork. Check eligible cards in Comunidad → Próximos eventos. If an official poster is unavailable or its use is unresolved, list the affected event as artwork pending in the run report.

### Batch steps

1. Read `GET /social-events/event-research/pilot` and the latest runs. `erPilotActiveCandidates` reports the shared research/discovery identity count used by the database guard, retaining the existing response field for compatibility. Do not start a new unapproved pilot if 20 active identities already exist. A linked research candidate and imported event consume one slot; suppressed references do not count unless another active reference still represents that event.
2. `POST /social-events/event-research/runs` with a stable run key such as `ecuador-events-2026-08-16`. Reusing the key returns the existing run.
3. Process bounded source batches. `PUT /social-events/event-research/candidates` uses `(provider, externalId)` as its unique key.
4. Commit the last confirmed source position with `PUT /social-events/event-research/runs/{runId}`. A retry with the same content creates neither a candidate duplicate nor a duplicate change entry.
5. Close the run as `completed` or `failed`. A completed run cannot be reopened; exact candidate retries remain readable and materially different writes are rejected.
6. Audit the result through `GET /social-events/event-research/changes?run_id=...`.

The content hash excludes run identity, verification timestamp, and evidence consultation timestamps. A later verification of unchanged source content is recorded as `verified`; a changed normalized payload is recorded as `updated`, with before and after values.

## Materialization after pilot approval

`POST /social-events/event-research/candidates/{candidateId}/materialize` is the only supported bridge from a research candidate to a social event. Start a dedicated research run and send its id with `{"erMaterializationRunId":"3","erMaterializationPublish":true}` for a pilot candidate or an individually approved revision. The candidate must be a `high`-confidence `draft` with official-sale evidence, a confirmed start, venue, city, timezone, event type, and at least one lineup artist. `event_end_unconfirmed` is the sole permitted publication blocker; the event end remains null instead of being inferred. The first write requires the supplied run to remain `running`; checkpoint and close it after each confirmed batch.

To approve one candidate outside the original pilot, a strict administrator reviews its evidence and sends `erMaterializationPublish: true` and `erApprovedPublicationHash` equal to the reviewed candidate’s `erCandidateContentHash` in the same request. The server checks the hash under the candidate lock. The materialization audit snapshot records `publicationApprovedByPartyId` alongside the candidate content hash. A retry of that revision returns the original audit receipt. A changed revision or an existing link without that approval returns HTTP 409. The pilot approval, high-confidence draft, lineup, sale evidence and visibility requirements still apply.

The operation locks the pilot and candidate, verifies publication eligibility, resolves or creates provider-linked venue and artist entities, reuses an unambiguous matching event when present, inserts the provider event reference, links the candidate, and appends the `materialized` audit change in one transaction. A newly created event is owned by the authenticated strict administrator that initiated materialization, so later manual corrections remain manageable; reused events keep their existing owner and gain only missing confirmed lineup links. Until a structured provider exposes its native entity IDs, materialization records deterministic `event-research:*` venue and artist references. A later discovery refresh attaches the provider's native ID to the same entity only when the same-provider synthetic reference and normalized identity resolve uniquely; venue matching additionally requires city and a confirmed country. Ambiguity aborts the transaction instead of guessing or creating duplicates. Unpublished materializations store a `materialization_draft:` provider status; discovery refreshes preserve that publication hold and do not rewrite the held event even when global auto-publication is enabled. Provider/external identity and the candidate/event audit key make retries return the existing link. Once linked, replays do not overwrite event fields, so later manual edits are preserved; a later publish request for a still-private linked event returns a conflict instead of silently claiming success. After an administrator makes the event public through the normal event workflow, replaying with `publish=true` releases the provider hold.

Ambiguous entity matches, broken references, unapproved pilots, medium/low confidence, review candidates, unknown blockers, cancellations, postponements, and explicit availability outside supported sale states return a conflict without committing partial entities. Fully sold-out candidates also remain in review until the catalog defines a public sold-out lifecycle state; partially sold-out sales remain `on_sale`. Image metadata is copied only when the candidate payload explicitly marks permission as `confirmed`; price tiers are not synthesized when capacity or tier quantities are unknown.

### How discovery treats individually approved sales

A future, public `on_sale` listing can keep its publication outside the current city list.
Discovery checks the linked high-confidence draft and its published materialization receipt
against the event, provider, external ID, performance time, sale URL and reviewed revision.
A matching draft refresh records the sighting without overwriting the event or its artwork.
This grants no automatic publication permission and cannot restore a hidden event.

BuenPlan supplies a national feed. On successful completion, discovery also checks sales
before the city and lookahead filters. An exact active sale resets consecutive misses
even outside the import window. Two consecutive complete inventories without that sale
retire its reference, including in cities outside the subscription list. Unpublished holds,
suppression and expiry still apply. No migration or configuration change is needed.

## Confidence

`high` is accepted only when the start time, venue, city, direct purchase URL, and an `official_sale` evidence item are present. End times remain optional unless the official source confirms them. `medium` and `low` candidates may preserve incomplete or contradictory information in review, but still require an official HTTPS source and at least one evidence item containing the primary source URL.

## Schema rollout and rollback

Apply `tdf-hq/sql/2026-08-16_event_research_ingestion.sql` before deploying code that uses these routes. The reverse migration is `tdf-hq/sql/2026-08-16_event_research_ingestion.down.sql`. The isolated regression script is:

```sh
./scripts/test-event-research-ingestion-migration.sh
```

It verifies the seven disabled source seeds, the accumulated cap, retry idempotency, discard-and-replace behavior, rollback, and clean reapplication.
