#!/bin/sh
# ART-PROFILE-PHOTOS-001: rehearses 2026-12-05_artist_profile_photo on a
# disposable database built from the production schema fixture and the
# registered migration batch. Needs a loopback PostgreSQL (PGHOST, PGPORT, PGUSER).
set -eu
repo_root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
test_database="tdf_artist_profile_photo_test_$$"
export PGHOST="${PGHOST:-127.0.0.1}"
case "$PGHOST" in 127.0.0.1|localhost) ;; *) echo 'Use a loopback PostgreSQL' >&2; exit 2 ;; esac
cleanup() { dropdb --if-exists "$test_database" >/dev/null; }
createdb "$test_database"
trap cleanup EXIT INT TERM
run() { psql -X -q -v ON_ERROR_STOP=1 -d "$test_database" "$@"; }
value() { psql -X -At -v ON_ERROR_STOP=1 -d "$test_database" -c "$1"; }
refused() { if psql -X -q -v ON_ERROR_STOP=1 -d "$test_database" -c "$1" >/dev/null 2>&1; then echo "Accepted: $1" >&2; exit 1; fi; }
migration="$repo_root/tdf-hq/sql/2026-12-05_artist_profile_photo.sql"
rollback="$repo_root/tdf-hq/sql/2026-12-05_artist_profile_photo_rollback.sql"

run -f "$repo_root/scripts/__tests__/fixtures/production-schema-20260814.sql" >/dev/null
run -f "$repo_root/scripts/__tests__/fixtures/catalog-production-source-fixture.sql" >/dev/null
node "$repo_root/scripts/render-production-migration-batch.mjs" | run >/dev/null
# Idempotent whether or not the registered batch already applied it.
run -f "$migration" >/dev/null
run -f "$migration" >/dev/null

test "$(value "SELECT count(*) FROM identity_known_party_reference WHERE table_name='artist_profile_photo' AND column_name='artist_party_id'")" = 1
test "$(value "SELECT count(*) FROM pg_trigger WHERE tgrelid='artist_profile_photo'::regclass AND tgname='identity_archive_reference_guard'")" = 1

artist=$(value "INSERT INTO party(display_name,is_org,created_at) VALUES ('Synthetic photo artist',FALSE,now()) RETURNING id" | head -n 1)
other=$(value "INSERT INTO party(display_name,is_org,created_at) VALUES ('Synthetic photo neighbour',FALSE,now()) RETURNING id" | head -n 1)
hash_a=$(printf 'a%.0s' $(seq 1 64))
hash_b=$(printf 'b%.0s' $(seq 1 64))
path="artists/$artist/photos/00000000-0000-4000-8000-000000000001.jpg"
insert() { echo "INSERT INTO artist_profile_photo(artist_party_id,public_url,storage_path,content_hash,mime_type,byte_size,created_at) VALUES ($1,'https://assets.example/$2','$2','$3','$4',$5,now())"; }

run -c "$(insert "$artist" "$path" "$hash_a" image/jpeg 1024)"
# The same content twice for one artist is refused; another artist may hold it.
refused "$(insert "$artist" "artists/$artist/photos/00000000-0000-4000-8000-000000000002.jpg" "$hash_a" image/jpeg 1024)"
run -c "$(insert "$other" "artists/$other/photos/00000000-0000-4000-8000-000000000003.png" "$hash_a" image/png 10485760)"
# Closed media types, size bounds, hash shape and server-made storage paths.
refused "$(insert "$artist" "artists/$artist/photos/00000000-0000-4000-8000-000000000004.jpg" "$hash_b" image/gif 1024)"
refused "$(insert "$artist" "artists/$artist/photos/00000000-0000-4000-8000-000000000004.jpg" "$hash_b" image/jpeg 0)"
refused "$(insert "$artist" "artists/$artist/photos/00000000-0000-4000-8000-000000000004.jpg" "$hash_b" image/jpeg 10485761)"
refused "$(insert "$artist" "artists/$artist/photos/00000000-0000-4000-8000-000000000004.jpg" "not-a-hash" image/jpeg 1024)"
refused "$(insert "$artist" "artists/$artist/photos/../../secret.jpg" "$hash_b" image/jpeg 1024)"
refused "$(insert 999999999 "artists/999999999/photos/00000000-0000-4000-8000-000000000005.jpg" "$hash_b" image/jpeg 1024)"
# A party that owns photos cannot be deleted from under them.
refused "DELETE FROM party WHERE id=$artist"
test "$(value "SELECT count(*) FROM artist_profile_photo")" = 2

# A populated gallery refuses the rollback and keeps its rows.
if run -f "$rollback" >/dev/null 2>&1; then echo 'Rollback ran over stored photos' >&2; exit 1; fi
test "$(value "SELECT count(*) FROM artist_profile_photo")" = 2
run -c "DELETE FROM artist_profile_photo"
run -f "$rollback" >/dev/null
run -f "$rollback" >/dev/null
test "$(value "SELECT to_regclass('artist_profile_photo') IS NULL")" = t
test "$(value "SELECT count(*) FROM identity_known_party_reference WHERE table_name='artist_profile_photo'")" = 0
test "$(value "SELECT count(*) FROM identity_known_party_reference")" -gt 200
run -f "$migration" >/dev/null
test "$(value "SELECT count(*) FROM identity_known_party_reference WHERE table_name='artist_profile_photo'")" = 1
echo 'artist profile photo migration rehearsal passed'
