#!/usr/bin/env python3
"""Execute the shipped SQL projection against a disposable migrated PostgreSQL DB.
No production data, credentials, or HTTP fixtures are used. Fixtures roll back.
"""
import json
import os
from pathlib import Path
import re
import subprocess
import sys
from urllib.parse import urlparse

root = Path(__file__).resolve().parents[1]
emit_sql = sys.argv[1:2] == ['--emit-sql']
if sys.argv[1:] and (not emit_sql or len(sys.argv) > 3):
    raise SystemExit('Usage: test-community-search.py [--emit-sql [full-source-revision]]')
if emit_sql and len(sys.argv) == 3:
    revision = sys.argv[2]
    assert re.fullmatch(r'[0-9a-f]{40}', revision), 'Immutable source revision required'

def read_source(path):
    if emit_sql and len(sys.argv) == 3:
        return subprocess.check_output(['git', 'show', revision + ':' + path], cwd=root, text=True)
    return (root / path).read_text()

source = read_source('tdf-hq/src/TDF/Server/Directory.hs')
# Historical revisions kept the filter fragments in the handler or predate them.
if 'directoryTaxonomyFacetsSql' in source and not re.search(r'^directoryTaxonomyFacetsSql\s*=', source, re.M):
    source += '\n' + read_source('tdf-hq/src/TDF/Taxonomy/Filter.hs')
if not emit_sql:
    url = os.environ['TDF_DISCOVERY_TEST_DATABASE_URL']
    parsed = urlparse(url)
    assert (parsed.hostname in ('127.0.0.1', 'localhost') or (os.environ.get('CI') == 'true' and parsed.hostname == 'postgres')) and parsed.path.endswith('_test'), 'Disposable loopback _test database required'

def expression(name):
    start = name + (' sponsoredOnly' if name == 'searchSql' else '') + ' ='
    block = source.split(start, 1)[1].split('\n\n', 1)[0]
    block = block.replace('(if sponsoredOnly then "TRUE " else "FALSE ")', '"FALSE "')
    tokens = re.findall(r'"(?:[^"\\]|\\.)*"|\b(?:searchDocumentsSql|directoryVisibleEventDocumentClause|directoryDerivedListingDedupClause|directorySourceProfileSql|directoryFilterClause|directoryTaxonomyClause|directoryTaxonomyFacetsSql|directoryEntityTypeClause|directorySearchInputSql|directoryPageOrder)\b', block)
    return ''.join(json.loads(token) if token.startswith('"') else expression(token) for token in tokens)

sql = expression('searchSql')
if emit_sql:
    print(json.dumps({'search': sql, 'facets': expression('facetsSql')}))
    raise SystemExit(0)

fixture = """
BEGIN;
INSERT INTO party(id,display_name,is_org,created_at) VALUES
(990001,'Lúna',false,now()),(990002,'Luna Extended',false,now()),(990003,'Hidden Luna',false,now()),(990004,'Fixture Banda',true,now()),(990005,'Fixture Proyecto',true,now()),(990006,'Ana',false,now()),(990007,'Linked Hidden Luna',false,now());
INSERT INTO artist_profile(artist_party_id,slug,bio,city,created_at) VALUES
(990001,'luna-fixture','Ambient music project','Quito',now()),
(990002,'luna-extended-fixture','Music','Quito',now()),
(990003,'hidden-luna-fixture','Private directory identity','Quito',now()),
(990007,'linked-hidden-luna-fixture','Private legacy link identity','Quito',now());
INSERT INTO directory_profile(id,subject_party_id,profile_kind,public_name,slug,profile_status,visibility,moderation_status)
VALUES ('aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa',990003,'artist','Hidden Luna','private-luna-fixture','draft','private','allowed'),
('bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb',990002,'artist','Luna Extended','canonical-luna-fixture','published','public','allowed');
INSERT INTO directory_profile(id,subject_party_id,profile_kind,public_name,slug,profile_status,visibility,moderation_status) VALUES
('cccccccc-cccc-4ccc-8ccc-cccccccccccc',990004,'band','Fixture Banda','fixture-banda','published','public','allowed'),
('dddddddd-dddd-4ddd-8ddd-dddddddddddd',990005,'project','Fixture Proyecto','fixture-proyecto','published','public','allowed');
INSERT INTO directory_profile(id,subject_party_id,profile_kind,public_name,slug,bio,profile_status,visibility,moderation_status) VALUES ('eeeeeeee-eeee-4eee-8eee-eeeeeeeeeeee',990006,'artist','Ana','ana-fixture','productor','published','public','allowed');
INSERT INTO directory_legacy_link(profile_id,legacy_kind,legacy_id,source_table)
SELECT 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa','artist_profile',id::text,'artist_profile'
FROM artist_profile WHERE artist_party_id=990007;
INSERT INTO party(id,display_name,is_org,created_at) VALUES (990008,'Fotoluz',false,now()),(990009,'Fotoluz Extended',false,now()),(990010,'Fotoluz Blank',false,now());
INSERT INTO artist_profile(artist_party_id,slug,bio,city,hero_image_url,created_at) VALUES
(990008,'fotoluz-fixture','Music','Quito',NULL,now()),
(990009,'fotoluz-extended-fixture','Music','Quito','https://cdn.example.test/fotoluz.jpg',now()),
(990010,'fotoluz-blank-fixture','Music','Quito','  ',now());
SELECT directory_refresh_profile_search(id) FROM directory_profile WHERE subject_party_id BETWEEN 990002 AND 990006;
"""

def uuid_array(values):
    return '{' + ','.join(values) + '}'

def query(q='', entity=None, kind=None, cursor=None, limit=20, facets=False, changes='', intent=None,
          countries=(), regions=(), cities=(), genres=()):
    # Positional inputs: q, entity_type, city, latitude, longitude, radius, profession, service,
    # instrument, genre, remote_only, available_only, date_from, date_to, profile_kind, intent (ADR 0134),
    # the TAX-FILTER-001 country, region, city and genre arrays, then the suppressed status, cursor and limit.
    params = [q, entity, None, None, None, None, None, None, None, None, None, None, None, None, kind, intent,
              uuid_array(countries), uuid_array(regions), uuid_array(cities), uuid_array(genres),
              'suppressed', cursor, limit]
    if facets: params = params[:-2] + ['suppressed']  # the taxonomy facet base repeats the visibility clause
    chunks = (expression('facetsSql') if facets else sql).split('?')
    assert len(chunks) == len(params) + 1
    def quote(value):
        if value is None: return 'NULL'
        if isinstance(value, int): return str(value)
        return "'" + value.replace("'", "''") + "'"
    rendered = chunks[0] + ''.join(quote(value) + chunk for value, chunk in zip(params, chunks[1:]))
    result = subprocess.run(['psql', url, '-X', '-qAt', '-v', 'ON_ERROR_STOP=1'], input=fixture + changes + rendered + ';\nROLLBACK;', text=True, capture_output=True)
    if result.returncode:
        raise AssertionError(result.stderr)
    return [json.loads(line) for line in result.stdout.splitlines() if line.startswith('{')]

for value in ['luna', 'LÚNA', '  lúNa  ', 'lun']:
    rows = query(value, 'artist')
    assert any(row['title'] == 'Lúna' for row in rows), rows
    if value != 'lun': assert rows[0]['title'] == 'Lúna', rows
    assert not any(row['id'] == 'artist-990003' for row in rows), rows
    assert not any(row['id'] == 'artist-990007' for row in rows), rows
    assert next(row for row in rows if row['title'] == 'Lúna')['canonicalPath'] == '/artista/990001'
print('PASS: case/accent/whitespace/partial matching; exact before prefix; canonical identity; private subject and legacy-link fallback denied')
assert not query("'; DROP TABLE party; --", 'artist')
assert not query('zzzxqqv999', 'artist')
assert not query('Luna', 'event')
assert not query('Luna', 'profile', 'band')
assert query('Luna', 'profile', 'artist')
first = query('Luna', 'artist', limit=1)
second = query('Luna', 'artist', cursor=first[0]['cursor'], limit=1)
assert len(first) == len(second) == 1 and first[0]['id'] != second[0]['id']
print('PASS: parameter text, empty result, entity and profile-kind filters, bounded cursor pagination')

assert len([row for row in query('Luna') if row['title'] == 'Luna Extended']) == 1
assert query('Fixture Banda', 'artist', 'band')[0]['profileKind'] == 'band'
assert query('Fixture Proyecto', 'artist', 'project')[0]['profileKind'] == 'project'
print('PASS: canonical deduplication, published bands and musical projects')

assert not query('Luna', 'artist', intent='offering'), 'intent filter must not match profiles without an intent'
assert query('Luna', 'artist', intent=None)
print('PASS: ADR 0134 intent filter is bound and leaves profile results untouched when unset')

browse = query('', 'artist', limit=50)
pictured = [bool((row.get('imageUrl') or '').strip()) for row in browse]
assert pictured == sorted(pictured, reverse=True), [(row['title'], row.get('imageUrl')) for row in browse]
titles = [row['title'] for row in browse]
assert titles.index('Fotoluz Extended') < titles.index('Fotoluz') < titles.index('Fotoluz Blank'), titles
paged, cursor = [], None
for _ in range(len(browse)):
    step = query('', 'artist', cursor=cursor, limit=1)
    paged.append(step[0]['id']); cursor = step[0]['cursor']
assert paged == [row['id'] for row in browse], (paged, browse)
named = [row['title'] for row in query('Fotoluz', 'artist')]
assert named[:2] == ['Fotoluz', 'Fotoluz Extended'], named
assert all(0 <= row['score'] <= 1 for row in browse)
print('PASS: pictured results first when browsing, stable across cursor pages; a picture never outranks a better name match')

facets = query('Luna', 'artist', facets=True)[0]
assert facets['total'] == len(query('Luna', 'artist')), facets
assert facets['entityTypes']['artist'] >= facets['total'], facets
print('PASS: shared artist facet totals and category counts')

assert any(row['title'] == 'Ana' for row in query('productro', 'artist')), 'Directory biography typo tolerance regressed'
print('PASS: existing non-title directory typo matching is preserved')

# Arbitrary newly created artists use persisted media, without a seeded slug map.
for image in ['https://cdn.example.test/first-artist.jpg', 'https://cdn.example.test/replacement.jpg', None]:
    value = 'NULL' if image is None else "'" + image + "'"
    changes = "UPDATE artist_profile SET hero_image_url='https://cdn.example.test/original.jpg' WHERE artist_party_id=990001;\n"
    changes += f"UPDATE artist_profile SET hero_image_url={value} WHERE artist_party_id=990001;\n"
    row = next(row for row in query('Luna', 'profile', changes=changes) if row['id'] == 'artist-990001')
    assert row['imageUrl'] == image, row
    assert row['canonicalPath'] == '/artista/990001', row

# A linked public directory identity follows canonical media updates too.
link = """
INSERT INTO directory_legacy_link(profile_id,legacy_kind,legacy_id,source_table)
SELECT 'bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb','artist_profile',id::text,'artist_profile'
FROM artist_profile WHERE artist_party_id=990002;
"""
for image in ['https://cdn.example.test/linked-artist.jpg', None]:
    value = 'NULL' if image is None else "'" + image + "'"
    changes = link + f"UPDATE artist_profile SET hero_image_url={value} WHERE artist_party_id IN (990002,990003,990007);\n"
    rows = query('Luna', 'profile', changes=changes)
    row = next(row for row in rows if row['title'] == 'Luna Extended')
    assert row['imageUrl'] == image, row
    assert not any(row['id'] in ('artist-990003', 'artist-990007') for row in rows), rows
print('PASS: arbitrary artist images, replacement/removal, linked preview refresh and private-image suppression')

# TAX-FILTER-001: shared location and genre filters on community search.
def ids(statement):
    result = subprocess.run(['psql', url, '-X', '-qAt', '-v', 'ON_ERROR_STOP=1', '-c', statement], text=True, capture_output=True)
    if result.returncode:
        raise AssertionError(result.stderr)
    return result.stdout.split()

latin, cumbia, rock = (ids(f"SELECT id FROM genre WHERE code='{code}'")[0] for code in ('latin', 'cumbia', 'rock'))
ecuador = ids("SELECT id FROM country_reference WHERE alpha2='EC'")[0]
pichincha, guayas = (ids(f"SELECT id FROM subdivision_reference WHERE code='{code}'")[0] for code in ('EC-P', 'EC-G'))
quito, guayaquil = (ids(f"SELECT id FROM city_reference WHERE code='{code}'")[0] for code in ('quito-ec-p', 'guayaquil-ec-g'))
taxonomy = f"""
UPDATE artist_profile SET city='Guayaquil', country_code='EC' WHERE artist_party_id=990008;
UPDATE artist_profile SET city=NULL WHERE artist_party_id=990010;
INSERT INTO artist_profile_genre_membership(artist_party_id,genre_id,sort_order,created_at) VALUES
(990001,'{cumbia}',0,now()),(990009,'{rock}',0,now()),(990008,'{latin}',0,now());
"""
def titles(**kwargs):
    return {row['title'] for row in query('', 'artist', limit=50, changes=taxonomy, **kwargs)}

assert {'Lúna', 'Fotoluz'} <= titles(genres=[latin]) and 'Fotoluz Extended' not in titles(genres=[latin]), 'a parent genre must include its subgenres'
assert titles(genres=[cumbia]) == {'Lúna'}, titles(genres=[cumbia])
unknown_genre = '88cefd3d-a9ee-4d9a-8e78-4ba1b149cddb'
assert not titles(genres=[unknown_genre]), 'a shared link with an unavailable genre must not return unrelated artists'
assert titles(genres=[unknown_genre, cumbia]) == {'Lúna'}, 'a known genre still matches alongside an unavailable selection'
assert titles(genres=[cumbia, rock]) == {'Lúna', 'Fotoluz Extended'}, 'genres are ORed'
assert 'Fotoluz' in titles(regions=[guayas]) and 'Lúna' not in titles(regions=[guayas]), 'region comes from the city'
assert 'Lúna' in titles(cities=[quito, guayaquil]) and 'Fotoluz' in titles(cities=[quito, guayaquil]), 'cities are ORed'
assert titles(genres=[cumbia], cities=[guayaquil]) == set(), 'dimensions are ANDed'
assert 'Fotoluz Blank' not in titles(countries=[ecuador]) and 'Fotoluz Blank' not in titles(regions=[pichincha]), 'items without a location are hidden'
assert 'Fotoluz Blank' in titles(), 'no filter keeps every item'
facets = query('', 'artist', facets=True, changes=taxonomy, cities=[quito])[0]['taxonomy']
genre_counts = {item['id']: item['count'] for item in facets['genres']}
city_counts = {item['id']: item['count'] for item in facets['cities']}
assert genre_counts.get(latin) == 1 and genre_counts.get(cumbia) == 1, 'genre counts apply the city filter and roll up to the parent'
assert city_counts.get(guayaquil) == 1 and city_counts.get(quito, 0) >= 1, 'city counts ignore the city selection itself'
print('PASS: TAX-FILTER-001 genre closure, OR within / AND across, region from city, missing values hidden, facet counts')

# A checked name in a non-Latin script must also pass the storage constraint.
assert ids("""BEGIN;
INSERT INTO party(id, display_name, is_org, created_at) VALUES (990001, 'Genre fixture', false, now());
INSERT INTO genre_suggestion(suggested_by_party_id, submitted_name, name_es, name_en, normalized_key)
VALUES (990001, '日本ロック', '日本ロック', 'Japanese rock', '日本ロック') RETURNING normalized_key;
ROLLBACK;""") == ['日本ロック']
print('PASS: international genre suggestion persists with its validated key')
