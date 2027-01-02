#!/usr/bin/env python3
"""SOCIAL-PRIVATE-PROFILE-001: run tdf-hq/sql/2026-12-31_social_private_profiles.sql on
PostgreSQL and check the rules of formal/system/social-private-profiles.md.

The database gets the real social foundation, read-model, profile-read and block
revocation migrations and the new migration (applied twice). The other tables are
reduced to the columns the functions read.
The notification, listener chart and neighbourhood tables are reduced the same way.

Usage: test-social-private-profiles-sql.py DATABASE_URL   (a disposable, empty database)
"""
import itertools
import json
import subprocess
import sys
import threading
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
SQL = ROOT / 'tdf-hq/sql'
MIGRATION = SQL / '2026-12-31_social_private_profiles.sql'

ANA, BETO, CARO, DANI, ARTIST, ORG, EVA = 1, 2, 3, 4, 5, 6, 7
GABI, HUGO, INES, JUAN, KIKO = 8, 9, 10, 11, 12
KEYS = itertools.count(1)

SCHEMA = """
CREATE TABLE party(id bigint PRIMARY KEY, display_name text NOT NULL, is_org boolean NOT NULL DEFAULT false);
CREATE TABLE user_credential(id bigint PRIMARY KEY, party_id bigint REFERENCES party(id), active boolean NOT NULL DEFAULT true);
CREATE TABLE artist_profile(artist_party_id bigint PRIMARY KEY REFERENCES party(id));
CREATE TABLE fan_profile(fan_party_id bigint PRIMARY KEY REFERENCES party(id), display_name text,
  avatar_url text, bio text, city text);
CREATE TABLE fan_club(id bigint PRIMARY KEY, artist_party_id bigint REFERENCES party(id));
CREATE TABLE fan_club_post(id bigint PRIMARY KEY, club_id bigint REFERENCES fan_club(id),
  fan_party_id bigint REFERENCES party(id), parent_id bigint, title text, content text NOT NULL,
  is_hidden boolean NOT NULL DEFAULT false, created_at timestamptz NOT NULL);
CREATE TABLE fan_follow(fan_party_id bigint, artist_party_id bigint, PRIMARY KEY(fan_party_id, artist_party_id));
CREATE TABLE party_follow(follower_party_id bigint, following_party_id bigint);
CREATE TABLE fan_club_officer(club_id bigint, fan_party_id bigint);
CREATE TABLE fan_profile_genre_membership(fan_party_id bigint, genre_id text);
CREATE TABLE artist_profile_genre_membership(artist_party_id bigint, genre_id text);
CREATE TABLE notification(id bigserial PRIMARY KEY, recipient_party_id bigint NOT NULL REFERENCES party(id), notif_type text NOT NULL,
  title text NOT NULL, body text NOT NULL, target_type text, target_id bigint, target_key text,
  is_read boolean NOT NULL, created_at timestamptz NOT NULL,
  -- Some installations keep an allowlist of types; the migration has to extend it.
  CONSTRAINT notification_notif_type_check CHECK (notif_type IN ('chat.message')));
-- What the photo wall reads of an upload, reduced.
CREATE TABLE content_storage_upload(id uuid PRIMARY KEY, owner_party_id bigint, destination text, visibility text,
  status text, media_type text);
-- What the listener chart and the neighbourhood map read, reduced.
CREATE TABLE music_shared_listener_chart(party_id bigint PRIMARY KEY);
CREATE TABLE music_playback_event(party_id bigint, recording_id bigint, eligible_play boolean, occurred_at timestamptz);
CREATE FUNCTION music_profile_recordings(owner bigint, recording bigint, territory text) RETURNS TABLE(item jsonb)
  LANGUAGE sql STABLE AS $$ SELECT jsonb_build_object('recordingId',recording) $$;
CREATE TABLE music_neighborhood_profile(party_id bigint PRIMARY KEY, style text, offers text, seeks text,
  share_edges boolean NOT NULL DEFAULT false, use_listening boolean NOT NULL DEFAULT false);
CREATE TABLE music_neighborhood_model(mode text PRIMARY KEY, genres_weight double precision, mutual_weight double precision);
CREATE TABLE music_favorite(party_id bigint, recording_id bigint);
CREATE TABLE music_playback_history(party_id bigint, recording_id bigint, play_count integer);
CREATE TABLE music_release_track(recording_id bigint, release_version_id bigint);
CREATE TABLE music_public_release(release_version_id bigint, artist_party_id bigint);
CREATE FUNCTION interaction_actor_live(p bigint) RETURNS boolean LANGUAGE sql STABLE AS $$ SELECT true $$;
CREATE FUNCTION interaction_blocked(a bigint, b bigint) RETURNS boolean LANGUAGE sql STABLE AS $$ SELECT false $$;
CREATE FUNCTION music_neighborhood_overlap(a text, b text) RETURNS integer LANGUAGE sql IMMUTABLE AS $$ SELECT 0 $$;
"""

PEOPLE = """
INSERT INTO party VALUES (1,'Ana',false),(2,'Beto',false),(3,'Caro',false),(4,'Dani',false),
  (5,'La Banda',false),(6,'Sello',true),(7,'Eva',false);
INSERT INTO user_credential SELECT id,id,true FROM party;
INSERT INTO artist_profile VALUES (5);
INSERT INTO fan_profile VALUES (2,'Beto B','https://img.example/beto.jpg','Bajista','Quito'),
  (1,'Ana A','https://img.example/ana.jpg','Baterista','Cuenca');
INSERT INTO fan_club VALUES (1,5);
INSERT INTO fan_club_officer VALUES (1,1),(1,2),(1,3);
INSERT INTO fan_follow VALUES (4,5);
INSERT INTO fan_club_post VALUES
  (1,1,5,NULL,'banda','post of the artist',false,'2026-01-01'),
  (2,1,2,NULL,'beto','post of Beto',false,'2026-01-02'),
  (3,1,1,NULL,'ana','post of Ana',false,'2026-01-03');
UPDATE social_v2_runtime SET enabled=true;
"""


def psql(url, script):
    done = subprocess.run(['psql', url, '-X', '-q', '-A', '-t', '-v', 'ON_ERROR_STOP=1'],
                          input=script, text=True, capture_output=True)
    if done.returncode != 0:
        raise SystemExit(f'psql failed:\n{done.stderr[-4000:]}')
    return done.stdout.strip()


def sever_function():
    """The block path of the 2026-12-10 migration calls it; take the released text."""
    text = (SQL / '2026-09-29_interaction_review_repairs.sql').read_text()
    start = text.index('CREATE OR REPLACE FUNCTION interaction_sever_follows(')
    return text[start:text.index('$$;', start) + 3]


class World:
    def __init__(self, url):
        self.url = url

    def value(self, expression):
        return json.loads(psql(self.url, f'SELECT ({expression})::jsonb::text;'))

    def state(self, actor, target):
        return self.value(f'social_v2_relationship({actor},{target})')

    def command(self, actor, target, op):
        revision = self.value(f'social_v2_state({actor},{target})')['revision']
        return self.value(f"social_v2_mutate({actor},{target},'{op}',{revision},'k{next(KEYS)}')")

    def me(self, actor):
        return self.value(f'social_v2_me({actor})')

    def privacy(self, actor, private):
        me = self.me(actor)
        return self.value(f"social_v2_preferences({actor},{str(me['discoverable']).lower()},"
                          f"{str(me['personalized']).lower()},{private},{me['revision']})")

    def feed(self, actor):
        psql(self.url, 'SELECT social_v2_publish_batch();')
        return [item['postId'] for item in self.value(f'social_v2_feed({actor},NULL,50)')['items']]

    def profile(self, actor, target):
        row = psql(self.url, "SELECT coalesce(json_agg(p),'[]') FROM "
                             f'social_v2_profiles({actor},ARRAY[{target}]::bigint[]) p;')
        return json.loads(row)

    def pair(self, a, b):
        return self.value('SELECT to_jsonb(p) FROM social_v2_pair p WHERE '
                          f'p.party_a={min(a, b)} AND p.party_b={max(a, b)}')


    def notices(self, recipient):
        """The follow notices in a person's inbox: (type, target type, target id)."""
        rows = self.value("SELECT coalesce(jsonb_agg(jsonb_build_array(notif_type,target_type,target_id) ORDER BY id),"
                          f"'[]') FROM notification WHERE recipient_party_id={recipient}")
        return [tuple(row) for row in rows]

    def chart(self, owner, viewer):
        return self.value(f"SELECT coalesce(music_listener_chart({owner},{viewer},'EC')->'published','null')")

    def wall(self, viewer, target):
        """The captions a viewer reads on a profile's photo wall."""
        return self.value("SELECT coalesce(jsonb_agg(item->'caption' ORDER BY item->'id'),'[]') FROM "
                          f"profile_photo_wall({viewer},{target},NULL,'https://files.example') item")

    def neighbours(self, actor, focus):
        graph = self.value(f"music_neighborhood({actor},{focus},'collaborator')")
        return {item['partyId']: item for item in graph['items']}


def together(url, first, second):
    """Run two sessions that overlap: the second starts while the first holds its
    transaction open, so it has to wait for the locks the first one took."""
    out = {}
    held = threading.Thread(target=lambda: out.update(first=psql(
        url, f'BEGIN; SELECT ({first})::text; SELECT pg_sleep(1.5); COMMIT;')))
    held.start()
    time.sleep(0.5)
    out['second'] = json.loads(psql(url, f'SELECT ({second})::jsonb::text;'))
    held.join()
    return out['second']


def expect(label, actual, wanted):
    if actual != wanted:
        raise SystemExit(f'FAILED {label}: got {actual!r}, wanted {wanted!r}')
    print(f'ok  {label}')


def flags(state, *names):
    return {name: state[name] for name in names}


def main():
    if len(sys.argv) != 2:
        raise SystemExit(__doc__)
    url = sys.argv[1]
    psql(url, SCHEMA)
    for name in ('2026-09-14_social_v2_foundation.sql', '2026-09-14_social_v2_read_models.sql'):
        psql(url, (SQL / name).read_text())
    # The durable activation latch of the DM boundary, which the profile read needs.
    psql(url, 'ALTER TABLE social_v2_runtime ADD COLUMN activated_once boolean NOT NULL DEFAULT false;')
    psql(url, (SQL / '2026-09-15_social_v2_profile_reads.sql').read_text())
    psql(url, sever_function())
    psql(url, (SQL / '2026-12-10_social_block_follow_revocation.sql').read_text())
    psql(url, (SQL / '2026-12-04_profile_photo_wall.sql').read_text())
    psql(url, PEOPLE)
    w = World(url)

    # A follow made before the migration keeps its meaning after it.
    w.command(CARO, BETO, 'follow')
    before = w.pair(BETO, CARO)
    psql(url, MIGRATION.read_text())
    psql(url, MIGRATION.read_text())
    expect('the migration keeps the stored follow', flags(w.pair(BETO, CARO), 'follow_a', 'follow_b'),
           flags(before, 'follow_a', 'follow_b'))

    # Public by default: anyone follows at once.
    me = w.me(BETO)
    expect('a profile is public by default', (me['private'], me['privateAllowed']), (False, True))
    expect('following a public profile needs no approval',
           flags(w.command(ANA, CARO, 'follow'), 'following', 'followRequested', 'private'),
           {'following': True, 'followRequested': False, 'private': False})
    expect('a public author reaches the feed of a follower', w.feed(CARO), [2])

    # Beto goes private. The follower he already had stays.
    expect('the owner makes the profile private', w.privacy(BETO, 'true')['private'], True)
    expect('the earlier server call keeps the choice',
           (w.value(f"social_v2_preferences({BETO},false,true,{w.me(BETO)['revision']})").get('error'),
            w.me(BETO)['private']), (None, True))
    expect('existing followers stay', w.state(CARO, BETO)['following'], True)
    expect('an existing follower still gets the posts', w.feed(CARO), [2])

    # A new follow waits for the owner.
    expect('following a private profile becomes a request',
           flags(w.command(ANA, BETO, 'follow'), 'following', 'followRequested', 'private'),
           {'following': False, 'followRequested': True, 'private': True})
    expect('a waiting request delivers nothing', w.feed(ANA), [])
    expect('the owner sees the request', [r['partyId'] for r in w.me(BETO)['followRequests']], [ANA])
    expect('the owner sees it on the relationship', w.state(BETO, ANA)['followRequestIncoming'], True)
    expect('name and photo only before approval', w.profile(ANA, BETO),
           [{'profile_id': BETO, 'party_name': 'Beto', 'profile_name': 'Beto B',
             'avatar_url': 'https://img.example/beto.jpg', 'bio': None, 'city': None}])
    expect('the owner reads the whole profile', w.profile(BETO, BETO)[0]['bio'], 'Bajista')
    expect('a public profile is whole for anyone', w.profile(BETO, ANA)[0]['city'], 'Cuenca')

    # Only the owner approves.
    expect('the requester cannot approve the request', w.command(ANA, BETO, 'approve'), {'error': 'no_request'})
    expect('approval makes the follow',
           flags(w.command(BETO, ANA, 'approve'), 'followedBy', 'followRequestIncoming'),
           {'followedBy': True, 'followRequestIncoming': False})
    expect('an approved follower gets the posts', w.feed(ANA), [2])
    expect('an approved follower reads the whole profile', w.profile(ANA, BETO)[0]['bio'], 'Bajista')
    expect('no request is left for the owner', w.me(BETO)['followRequests'], [])
    expect('approval without a request is refused', w.command(BETO, DANI, 'approve'), {'error': 'no_request'})

    # The owner removes a follower.
    expect('the owner removes a follower', w.command(BETO, CARO, 'remove')['followedBy'], False)
    expect('a removed follower gets no more posts', w.feed(CARO), [])
    expect('a removed follower reads name and photo only', w.profile(CARO, BETO)[0]['bio'], None)

    # Reject and withdraw.
    w.command(CARO, BETO, 'follow')
    expect('rejection leaves no follow and no request',
           flags(w.command(BETO, CARO, 'reject'), 'followedBy', 'followRequestIncoming'),
           {'followedBy': False, 'followRequestIncoming': False})
    w.command(CARO, BETO, 'follow')
    expect('unfollow withdraws a waiting request',
           flags(w.command(CARO, BETO, 'unfollow'), 'following', 'followRequested'),
           {'following': False, 'followRequested': False})

    # Discover tells a follow that needs approval from an immediate one.
    psql(url, f'UPDATE social_v2_preference SET discoverable=true WHERE party_id={BETO};'
              f'INSERT INTO social_v2_preference(party_id,discoverable) VALUES ({EVA},true)'
              ' ON CONFLICT(party_id) DO UPDATE SET discoverable=true;')
    found = {item['partyId']: item['relationship']['private']
             for item in w.value(f'social_v2_discover({DANI},50)')['items']}
    expect('Discover marks the private profile', found, {BETO: True, EVA: False})

    # A fan of the artist does not read a private member's posts through the club.
    expect('a private author is absent from a stranger feed', w.feed(DANI), [3, 1])

    # A block leaves no request behind, whoever writes the pair row.
    w.command(DANI, BETO, 'follow')
    w.command(BETO, DANI, 'block')
    expect('a block clears the request', flags(w.pair(BETO, DANI), 'follow_request_a', 'follow_request_b'),
           {'follow_request_a': False, 'follow_request_b': False})
    w.command(EVA, BETO, 'follow')
    psql(url, f'UPDATE social_v2_pair SET block_a=true WHERE party_a={BETO} AND party_b={EVA};')
    expect('a block written elsewhere clears it too', w.pair(BETO, EVA)['follow_request_b'], False)
    psql(url, f'UPDATE social_v2_pair SET block_a=false WHERE party_a={BETO} AND party_b={EVA};')

    # Going public approves whoever was waiting, and nobody else.
    w.command(EVA, BETO, 'follow')
    w.command(CARO, BETO, 'follow')
    w.command(BETO, CARO, 'reject')
    expect('the owner makes the profile public', w.privacy(BETO, 'false')['private'], False)
    expect('going public approves the waiting request', w.state(EVA, BETO)['following'], True)
    expect('going public does not restore a rejected one', w.state(CARO, BETO)['following'], False)
    expect('going public does not cross a block', w.pair(BETO, DANI)['follow_b'], False)

    # People only.
    expect('an artist cannot be private', w.privacy(ARTIST, 'true'), {'error': 'invalid'})
    expect('an artist is told so', w.me(ARTIST)['privateAllowed'], False)
    w.privacy(ANA, 'true')
    psql(url, f'INSERT INTO artist_profile VALUES ({ANA});')
    expect('a person who becomes an artist is public', w.me(ANA)['private'], False)
    expect('and is followed at once', w.command(DANI, ANA, 'follow')['following'], True)
    psql(url, f'DELETE FROM artist_profile WHERE artist_party_id={ANA};')

    # Closing social participation withdraws requests in both directions.
    w.privacy(CARO, 'true')
    w.command(EVA, CARO, 'follow')
    expect('the request waits', w.pair(CARO, EVA)['follow_request_b'], True)
    psql(url, f'SELECT social_v2_close({EVA});')
    expect('closing withdraws it', w.pair(CARO, EVA)['follow_request_b'], False)

    # The inbox: the owner hears of a request, the follower of its approval, and
    # a notice does not outlive what it says.
    psql(url, "INSERT INTO party VALUES (8,'Gabi',false),(9,'Hugo',false),(10,'Ines',false),(11,'Juan',false);"
              'INSERT INTO user_credential SELECT id,id,true FROM party WHERE id>=8;'
              'DELETE FROM notification;')
    w.privacy(GABI, 'true')
    w.command(INES, GABI, 'follow')
    request, approval = ('social.follow.request', 'social_follow_request'), ('social.follow.approved', 'party_profile')
    expect('the owner is told of the request', w.notices(GABI), [request + (INES,)])
    expect('the requester is told nothing yet', w.notices(INES), [])
    w.command(INES, GABI, 'unfollow')
    expect('a withdrawn request takes its notice with it', w.notices(GABI), [])
    w.command(INES, GABI, 'follow')
    w.command(GABI, INES, 'approve')
    expect('an approved request leaves the owner inbox', w.notices(GABI), [])
    expect('the follower is told of the approval', w.notices(INES), [approval + (GABI,)])
    w.command(GABI, INES, 'remove')
    expect('a removed follower loses the approval notice', w.notices(INES), [])
    w.command(HUGO, GABI, 'follow')
    w.command(GABI, HUGO, 'reject')
    expect('a rejected request leaves no notice', (w.notices(GABI), w.notices(HUGO)), ([], []))
    w.command(HUGO, GABI, 'follow')
    w.command(GABI, HUGO, 'block')
    expect('a block removes the request notice', w.notices(GABI), [])
    w.command(GABI, HUGO, 'unblock')
    w.command(HUGO, GABI, 'follow')
    w.privacy(GABI, 'false')
    expect('going public tells the waiting requester', (w.notices(GABI), w.notices(HUGO)), ([], [approval + (GABI,)]))
    w.command(JUAN, GABI, 'follow')
    expect('a follow of a public profile sends no notice', (w.notices(GABI), w.notices(JUAN)), ([], []))
    w.command(JUAN, GABI, 'unfollow')
    w.command(HUGO, GABI, 'unfollow')

    # The shared listener chart of a private owner is for the viewers it admits.
    psql(url, f'INSERT INTO music_shared_listener_chart VALUES ({GABI});')
    expect('a public chart is read signed out', w.chart(GABI, 'NULL'), True)
    w.privacy(GABI, 'true')
    w.command(INES, GABI, 'follow')
    w.command(GABI, INES, 'approve')
    expect('the owner reads the own chart', w.chart(GABI, GABI), True)
    expect('an approved follower reads the chart', w.chart(GABI, INES), True)
    expect('a stranger does not', w.chart(GABI, HUGO), None)
    expect('a signed-out viewer does not', w.chart(GABI, 'NULL'), None)

    # The neighbourhood map: a follow that ends at a private profile is drawn
    # for the viewers that profile admits, and a suggestion says it needs approval.
    psql(url, 'INSERT INTO social_v2_preference(party_id,discoverable) SELECT id,true FROM party WHERE id>=8'
              ' ON CONFLICT(party_id) DO UPDATE SET discoverable=true;'
              "INSERT INTO music_neighborhood_profile(party_id,offers,share_edges) SELECT id,'bajo',true"
              ' FROM party WHERE id>=8;')
    expect('a stranger does not see who follows a private profile', GABI in w.neighbours(HUGO, INES), False)
    suggestion = flags(w.neighbours(HUGO, HUGO)[GABI], 'edge', 'private', 'followRequested')
    expect('the map says the profile needs approval', suggestion,
           {'edge': False, 'private': True, 'followRequested': False})
    w.command(HUGO, GABI, 'follow')
    expect('and that the request is waiting', w.neighbours(HUGO, HUGO)[GABI]['followRequested'], True)
    w.command(GABI, HUGO, 'approve')
    expect('an approved follower sees it', w.neighbours(HUGO, INES)[GABI]['edge'], True)
    w.privacy(GABI, 'false')
    expect('everyone sees it once the profile is public', w.neighbours(JUAN, INES)[GABI]['edge'], True)

    # A follow that overlaps a change of privacy waits for it and obeys it.
    me = w.me(GABI)
    revision = w.value(f'social_v2_state({JUAN},{GABI})')['revision']
    crossed = together(url, f"social_v2_preferences({GABI},true,true,true,{me['revision']})",
                       f"social_v2_mutate({JUAN},{GABI},'follow',{revision},'k{next(KEYS)}')")
    expect('a follow that meets the change to private waits for approval',
           flags(crossed, 'following', 'followRequested'), {'following': False, 'followRequested': True})
    w.command(JUAN, GABI, 'unfollow')
    w.privacy(GABI, 'false')
    me = w.me(GABI)
    revision = w.value(f'social_v2_state({JUAN},{GABI})')['revision']
    after = together(url, f"social_v2_mutate({JUAN},{GABI},'follow',{revision},'k{next(KEYS)}')",
                     f"social_v2_preferences({GABI},true,true,true,{me['revision']})")
    expect('the change to private that meets a follow goes through', after['private'], True)
    expect('and the follow made while public stays', w.state(JUAN, GABI)['following'], True)

    # The photo wall: a private profile's wall, and a private author's photos on
    # any wall, are for the viewers that profile admits.
    photo = '00000000-0000-4000-8000-00000000000{}'
    psql(url, f"INSERT INTO party VALUES ({KIKO},'Kiko',false);"
              f'INSERT INTO user_credential VALUES ({KIKO},{KIKO},true);'
              "INSERT INTO content_storage_upload VALUES "
              f"('{photo.format(1)}',{GABI},'tdf','public','completed','image/jpeg'),"
              f"('{photo.format(2)}',{GABI},'tdf','public','completed','image/jpeg'),"
              f"('{photo.format(3)}',{INES},'tdf','public','completed','image/png'),"
              f"('{photo.format(4)}',{KIKO},'tdf','public','completed','image/png');"
              "INSERT INTO profile_photo_post(profile_id,author_id,request_id,caption,file_ids) VALUES "
              f"({GABI},{GABI},'{photo.format(5)}','own wall',ARRAY['{photo.format(1)}']::uuid[]),"
              f"({JUAN},{GABI},'{photo.format(6)}','on a public wall',ARRAY['{photo.format(2)}']::uuid[]);")
    expect('the owner reads the own photo wall', w.wall(GABI, GABI), ['own wall'])
    expect('an approved follower reads it', w.wall(INES, GABI), ['own wall'])
    expect('a stranger reads nothing on a private wall', w.wall(KIKO, GABI), [])
    expect('a private author is absent from a public wall for a stranger', w.wall(KIKO, JUAN), [])
    expect('and present for a follower', w.wall(INES, JUAN), ['on a public wall'])

    def post(actor, target, key, upload):
        return w.value(f"SELECT to_jsonb(profile_photo_post_create({actor},{target},'{photo.format(key)}',"
                       f"'hola',ARRAY['{photo.format(upload)}']::uuid[]))")
    expect('a stranger does not post on a private wall', post(KIKO, GABI, 7, 4), -1)
    expect('an approved follower does', post(INES, GABI, 8, 3) > 0, True)

    # A directory block severs follows without the pair's block flags: the
    # waiting request and its notice go too, and going public does not revive it.
    psql(url, 'DELETE FROM notification;')
    w.command(KIKO, GABI, 'follow')
    expect('the request waits with its notice', (w.pair(GABI, KIKO)['follow_request_b'], w.notices(GABI)),
           (True, [request + (KIKO,)]))
    psql(url, f'SELECT interaction_sever_follows({GABI},{KIKO});')
    expect('a directory block clears the request and its notice',
           (w.pair(GABI, KIKO)['follow_request_b'], w.notices(GABI)), (False, []))
    w.privacy(GABI, 'false')
    expect('going public does not turn it into a follow', w.state(KIKO, GABI)['following'], False)

    # The server's session wrapper holds the owner's account row before going
    # public runs, and a relationship command holds the lower account while it
    # waits for the higher one. Going public therefore never waits for a
    # requester's row: a requester held by another session is approved at once,
    # without the notice, and one whose row is free is approved and told.
    w.privacy(KIKO, 'true')
    w.command(JUAN, KIKO, 'follow')
    w.command(GABI, KIKO, 'follow')
    me = w.me(KIKO)
    done = {}
    holder = threading.Thread(target=lambda: psql(
        url, f'BEGIN; SELECT id FROM party WHERE id={JUAN} FOR UPDATE; SELECT pg_sleep(3); COMMIT;'))
    public = threading.Thread(target=lambda: done.update(result=json.loads(psql(
        url, f"BEGIN; SELECT id FROM party WHERE id={KIKO} FOR UPDATE;"
             f" SELECT (social_v2_preferences({KIKO},true,true,false,{me['revision']}))::jsonb::text; COMMIT;"
    ).splitlines()[-1])))
    holder.start()
    time.sleep(0.5)
    public.start()
    public.join()
    expect('going public does not wait for a requester held elsewhere', holder.is_alive(), True)
    holder.join()
    expect('and it goes through', done['result']['private'], False)
    expect('the held requester is approved without the notice',
           (w.state(JUAN, KIKO)['following'], w.notices(JUAN)), (True, []))
    expect('the free requester is approved and told',
           (w.state(GABI, KIKO)['following'], w.notices(GABI)), (True, [approval + (KIKO,)]))
    print('private profiles: all checks passed')


if __name__ == '__main__':
    main()
