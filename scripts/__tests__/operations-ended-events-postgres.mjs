// OPS-WORKER-001 at the PostgreSQL boundary: an event that has ended no longer
// needs production coordination. The capture trigger only fires when the event
// row changes, so before this sweep its work item stayed open forever (in
// production on 2026-12-01: 105 of 263 open items, none ever opened, burying
// the customer requests). The sweep SQL is read from TDF.Operations.Worker
// itself, so this test runs exactly what the worker runs each tick.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { readFileSync } from 'node:fs';
import { disposablePostgresUrl } from '../lib/disposable-postgres-url.mjs';

const db = process.env.TDF_OPERATIONS_WORKER_DATABASE_URL;
disposablePostgresUrl(db, { ci: process.env.CI === 'true' });
const args = [db, '-X', '-qAt', '-v', 'ON_ERROR_STOP=1'];
const run = sql => spawnSync('psql', args, { input: sql, encoding: 'utf8' });
const pass = (sql, label) => { const r = run(sql); assert.equal(r.status, 0, `${label}: ${r.stderr}`); return r.stdout.trim(); };

// The Haskell string literal, with its line gaps (`\` … `\`) removed.
const source = readFileSync(new URL('../../tdf-hq/src/TDF/Operations/Worker.hs', import.meta.url), 'utf8');
const literal = source.match(/^closeEndedEventsSql =\n((?:.*\n)+?)\n/m);
assert.ok(literal, 'closeEndedEventsSql must be defined in TDF.Operations.Worker');
const sweep = literal[1].split('\n').map(line => line.trim()).filter(Boolean)
  .map(line => line.replace(/^"/, '').replace(/^\\/, '').replace(/\\$/, '').replace(/"$/, ''))
  .join('');
assert.match(sweep, /^SELECT count\(recorded\)::bigint FROM \(\s+SELECT operations_record_event\('event\.ended'/);
assert.ok(!sweep.includes('\\'), 'no Haskell escapes may remain in the extracted SQL');

const worker = 'tdf-hq-operations-worker';
// The worker's order: sweep first, then the outbox batch, in one transaction.
const tick = `BEGIN; SET CONSTRAINTS ALL IMMEDIATE;
SELECT 'closed:'||(${sweep.replace(/^SELECT /, '(SELECT ').replace(/$/, ')')});
SELECT 'batch:'||processed||','||failed||','||dead_lettered FROM operations_process_outbox_batch(250, '${worker}');
COMMIT;`;
const drain = label => {
  for (let i = 0; i < 20; i += 1) {
    const out = pass(tick, `${label} #${i}`);
    if (/^closed:0\nbatch:0,/.test(out)) return;
  }
  assert.fail(`${label}: the sweep did not settle`);
};
const item = id => pass(`SELECT status||','||coalesce(resolved_at = (SELECT coalesce(end_time, start_time + interval '1 day') FROM social_event WHERE id=${id}), false)
  FROM operations_work_item WHERE correlation_key='social_event:${id}';`, `item ${id}`);
const endedEvents = id => pass(`SELECT count(*) FROM operations_domain_event WHERE event_type='event.ended' AND aggregate_id='${id}';`, `ended events ${id}`);

try {
  pass(`UPDATE operations_outbox SET next_attempt_at = now() + interval '1 day' WHERE status = 'pending';`, 'park existing rows');
  // Any active, effective, published event type satisfies the catalog trigger.
  const eventType = pass(`SELECT item.id FROM event_type item
    JOIN catalog_definition catalog ON catalog.id=item.catalog_id AND catalog.code='event-types' AND catalog.active
    JOIN workflow_state state ON state.id=item.workflow_state_id AND state.workflow_id=catalog.workflow_id AND state.code='published' AND state.active
    WHERE item.active AND item.deprecated_at IS NULL
      AND (item.effective_from IS NULL OR item.effective_from<=CURRENT_DATE)
      AND (item.effective_until IS NULL OR item.effective_until>=CURRENT_DATE)
    ORDER BY item.id LIMIT 1;`, 'event type');
  assert.match(eventType, /^[0-9a-f-]{36}$/, 'the migrated fixture must hold a published event type');
  const lifecycleState = pass(`SELECT state.id FROM workflow_state state
    JOIN workflow_definition workflow ON workflow.id=state.workflow_id AND workflow.active AND workflow.code='social-event-lifecycle'
    WHERE state.active ORDER BY (state.code='published') DESC, state.id LIMIT 1;`, 'lifecycle state');
  assert.match(lifecycleState, /^[0-9a-f-]{36}$/, 'the migrated fixture must hold the social event lifecycle');
  const newEvent = (title, starts, ends) => pass(`INSERT INTO social_event(title, start_time, end_time, event_type_id, workflow_state_id)
    VALUES ('${title}', ${starts}, ${ends}, '${eventType}', '${lifecycleState}') RETURNING id;`, `insert ${title}`);
  const upcoming = newEvent('Synthetic upcoming', `now() + interval '2 days'`, `now() + interval '2 days 3 hours'`);
  const finished = newEvent('Synthetic finished', `now() + interval '3 days'`, `now() + interval '3 days 3 hours'`);
  const openEnded = newEvent('Synthetic without end', `now() + interval '4 days'`, 'NULL');
  drain('project the new events');
  for (const id of [upcoming, finished, openEnded]) assert.equal(item(id), 'new,false', `event ${id} opens a coordination item`);

  // Time passes: these changes do not record anything themselves (the capture
  // trigger ignores an event that has already ended), which is the bug.
  pass(`UPDATE social_event SET start_time = now() - interval '5 hours', end_time = now() - interval '2 hours' WHERE id=${finished};
    UPDATE social_event SET start_time = now() - interval '2 days' WHERE id=${openEnded};`, 'events end');
  assert.equal(pass(`SELECT count(*) FROM operations_outbox o JOIN operations_domain_event e ON e.id=o.event_id
    WHERE o.status='pending' AND e.aggregate_type='social_event' AND e.aggregate_id='${finished}';`, 'nothing queued'), '0');

  drain('sweep ended events');
  assert.equal(item(finished), 'resolved,true', 'an ended event resolves at its end time');
  assert.equal(item(openEnded), 'resolved,true', 'an event without end time resolves a day after it starts');
  assert.equal(item(upcoming), 'new,false', 'an upcoming event stays open');
  // The closing entry is dated at the event's end, so it sorts before the
  // entry that opened the item; look it up by type.
  assert.equal(pass(`SELECT string_agg(body_es, ';') FROM operations_work_item_event WHERE event_type='event.ended' AND work_item_id=
    (SELECT id FROM operations_work_item WHERE correlation_key='social_event:${finished}');`, 'history'),
    'El evento ya terminó; se cerró automáticamente.', 'the item history says why it closed');
  assert.equal(pass(`SELECT title_es FROM operations_work_item WHERE correlation_key='social_event:${finished}';`, 'title'),
    'Evento requiere coordinación de producción', 'the item keeps its title');

  // Idempotent: later ticks record nothing more for an item already resolved,
  // and an edit to an ended event does not reopen it.
  drain('later ticks');
  pass(`UPDATE social_event SET venue_id = NULL, end_time = end_time - interval '1 minute' WHERE id=${finished};`, 'edit ended event');
  drain('after an edit');
  assert.equal(endedEvents(finished), '1');
  assert.equal(endedEvents(openEnded), '1');
  assert.equal(endedEvents(upcoming), '0');
  assert.equal(item(finished).split(',')[0], 'resolved');
} finally {
  pass(`UPDATE operations_outbox SET next_attempt_at = now() WHERE status = 'pending' AND next_attempt_at > now() + interval '23 hours';`, 'cleanup');
}
console.log('operations-ended-events-postgres: ok');
