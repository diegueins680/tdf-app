#!/bin/sh
set -eu
repo_root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
. "$repo_root/scripts/lib/postgres-test-database.sh"
tdf_test_db_init tdf_event_memory_source_moderation_test
batch=$(mktemp)
definition=$(mktemp)
cleanup_source() { rm -f "$batch" "$definition"; tdf_test_db_cleanup; }
trap cleanup_source EXIT INT TERM
tdf_test_psql -f "$repo_root/scripts/__tests__/fixtures/production-schema-20260814.sql" >/dev/null
tdf_test_psql -f "$repo_root/scripts/__tests__/fixtures/catalog-production-source-fixture.sql" >/dev/null
# Exercise the historical evidence-free rollback before installing its guarded
# authorization successor. The final canonical batch is exercised afterwards.
node --input-type=module - "$repo_root" > "$batch" <<'JS'
import fs from 'node:fs/promises';
import path from 'node:path';
import { createHash } from 'node:crypto';
import { pathToFileURL } from 'node:url';
const root=process.argv[2];
const { buildMigrationBatchSql, expandMigrationIncludes }=await import(pathToFileURL(path.join(root,'scripts/lib/production-release.mjs')));
const manifest=JSON.parse(await fs.readFile(path.join(root,'scripts/production-migrations.json'),'utf8'));
const repair=manifest.migrations.findIndex(entry=>entry.id==='2026-10-25_event_memory_source_authorization');
const prefix=repair<0?manifest.migrations:manifest.migrations.slice(0,repair);
// The current schema guard also requires independent storage identity prerequisites.
// Keep the later EventMemory authorization/privacy migrations outside this bootstrap.
const storagePrerequisites=[
 '2026-11-04_content_storage','2026-11-04_content_storage_drive',
 '2026-11-04_content_storage_deletion','2026-11-04_content_storage_accounting',
 '2026-11-04_content_storage_delete_capacity','2026-11-06_content_storage_security',
 '2026-11-07_content_storage_identity_guards'
];
for(const id of storagePrerequisites) {
 const entry=manifest.migrations.find(entry=>entry.id===id);
 if(!entry) throw new Error(`Missing canonical storage prerequisite: ${id}`);
 if(!prefix.some(existing=>existing.id===id)) prefix.push(entry);
}
// Keep the historical event-memory functions while satisfying the unchanged
// current runtime guard with the independent, actual featured-track migration.
// Its manifest entry supplies the canonical SQL and checksum; no dummy schema.
const prerequisites=manifest.migrations.filter(entry=>
 ['2026-10-30_artist_featured_track','2026-11-06_music_media_health','2026-11-06_music_legacy_source_compatibility','2026-11-07_music_featured_source_health','2026-11-07_artist_featured_identity_guard','2026-11-21_music_audio_measurement','2026-12-01_music_contest','2026-12-02_music_neighborhood','2026-12-02_listener_charts','2026-12-15_music_contest_open_call','2026-12-16_fan_identity_verification','2026-12-17_music_contest_fan_score','2026-12-18_music_contest_jury'].includes(entry.id)&&!prefix.some(prior=>prior.id===entry.id));
const migrations=await Promise.all([...prefix,...prerequisites].map(async entry=>{
 const content=await expandMigrationIncludes({...entry,content:await fs.readFile(path.join(root,entry.path),'utf8')},p=>fs.readFile(path.join(root,p),'utf8'));
 return {...entry,content,checksum:createHash('sha256').update(content).digest('hex')};
}));
// The prefix ends before 2026-11-01_social_sync_account_delivery_designation (AUTHORITY-094)
// and before 2026-11-08_marketplace_offers (ADR 0134) and
// 2026-11-12_marketplace_agreements (ADR 0135).
process.stdout.write(buildMigrationBatchSql(migrations,{sourceCommit:'0'.repeat(40),socialDesignationIncluded:false,marketplaceOffersIncluded:false,marketplaceAgreementsIncluded:false,marketplaceAgreementPaymentsIncluded:false,directorySemanticSearchIncluded:false,artistSocialPublicationIncluded:false})+'\n');
JS
tdf_test_psql -f "$batch" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_moderation.sql" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_moderation.sql" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/test/integration/event_memory_source_moderation.sql" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_moderation_rollback.sql" >/dev/null
tdf_test_psql -qAtc "SELECT bool_and(pg_get_functiondef(signature::regprocedure)=definition) FROM event_memory_moderation_authority" | grep -qx t
tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_moderation.sql" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/test/integration/event_memory_source_moderation.sql" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_authorization.sql" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_authorization.sql" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/test/integration/event_memory_source_null_organizer.sql" >/dev/null
tdf_test_psql -qAtc "SELECT pg_get_functiondef('public.event_memory_source_context(uuid,bigint)'::regprocedure)" > "$definition"
tdf_test_psql >/dev/null <<'SQL'
DO $$ DECLARE original text; changed text; BEGIN
 original:=pg_get_functiondef('public.event_memory_source_context(uuid,bigint)'::regprocedure);
 changed:=replace(original,E'\nDECLARE m event_moment',E'\n-- Synthetic unreviewed successor\nDECLARE m event_moment');
 ASSERT changed<>original;
 EXECUTE changed;
END $$;
SQL
if tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_authorization.sql" >/dev/null 2>&1; then
 echo 'Unknown successor was unexpectedly overwritten by the authorization repair' >&2; exit 1
fi
tdf_test_psql -f "$definition" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_authorization.sql" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/test/integration/event_memory_source_moderation.sql" >/dev/null
if tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_moderation.sql" >/dev/null 2>&1; then
 echo 'Unsafe predecessor unexpectedly replaced the authorization repair' >&2; exit 1
fi
if tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_moderation_rollback.sql" >/dev/null 2>&1; then
 echo 'Unsafe predecessor rollback unexpectedly removed the authorization repair' >&2; exit 1
fi
tdf_test_psql -f "$repo_root/tdf-hq/test/integration/event_memory_source_null_organizer.sql" >/dev/null
node "$repo_root/scripts/render-production-migration-batch.mjs" > "$batch"
tdf_test_psql -f "$batch" >/dev/null
tdf_test_psql -f "$batch" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/test/integration/event_memory_source_null_organizer.sql" >/dev/null
source_oid=$(tdf_test_psql -qAtc "SELECT 'public.event_memory_source_command(bigint,uuid,uuid,jsonb)'::regprocedure::oid")
tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_permission_locks.sql" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_permission_locks.sql" >/dev/null
test "$source_oid" = "$(tdf_test_psql -qAtc "SELECT 'public.event_memory_source_command(bigint,uuid,uuid,jsonb)'::regprocedure::oid")"
if tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_authorization.sql" >/dev/null 2>&1; then
 echo 'Nullable-authority repair unexpectedly removed its permission-lock successor' >&2; exit 1
fi
tdf_test_psql -qAtc "SELECT pg_get_functiondef('public.event_memory_source_command(bigint,uuid,uuid,jsonb)'::regprocedure)" > "$definition"
tdf_test_psql >/dev/null <<'SQL'
DO $$ DECLARE original text; changed text; BEGIN
 original:=pg_get_functiondef('public.event_memory_source_command(bigint,uuid,uuid,jsonb)'::regprocedure);
 changed:=replace(original,E'\nDECLARE t interaction_target',E'\n-- Synthetic unreviewed successor\nDECLARE t interaction_target');
 ASSERT changed<>original;
 EXECUTE changed;
END $$;
SQL
if tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_permission_locks.sql" >/dev/null 2>&1; then
 echo 'Permission-lock repair unexpectedly overwrote an unknown successor' >&2; exit 1
fi
tdf_test_psql -f "$definition" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/sql/2026-10-25_event_memory_source_permission_locks.sql" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/test/integration/event_memory_source_moderation.sql" >/dev/null
tdf_test_psql -f "$repo_root/tdf-hq/test/integration/event_memory_source_null_organizer.sql" >/dev/null
python3 "$repo_root/scripts/test-event-memory-source-permissions.py" --database-url "$TDF_TEST_DATABASE_URL"
printf '%s\n' 'Source moderation: historical rollback, NULL authorization, permission-revocation interleavings and guarded successors passed'
