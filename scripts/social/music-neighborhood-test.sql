-- Run with psql -X -v ON_ERROR_STOP=1 on an empty disposable database.
CREATE TABLE party(id bigint PRIMARY KEY, display_name text, is_org boolean DEFAULT false);
CREATE TABLE user_credential(id bigint PRIMARY KEY, party_id bigint, active boolean DEFAULT true);
CREATE TABLE music_favorite(party_id bigint,recording_id int);
CREATE TABLE music_playback_history(party_id bigint,recording_id int,play_count int);
CREATE TABLE music_release_track(recording_id int,release_version_id int);
CREATE TABLE music_public_release(release_version_id int,artist_party_id bigint);
CREATE TABLE artist_profile(artist_party_id bigint PRIMARY KEY);
CREATE TABLE fan_profile_genre_membership(fan_party_id bigint,genre_id int);
CREATE TABLE artist_profile_genre_membership(artist_party_id bigint,genre_id int);
\ir ../../tdf-hq/sql/2026-09-14_social_v2_foundation.sql
CREATE TABLE identity_party_archive(party_id bigint);
CREATE TABLE directory_profile(id int,subject_party_id bigint);
CREATE TABLE directory_profile_block(blocker_profile_id int,blocked_profile_id int);
CREATE OR REPLACE FUNCTION interaction_actor_live(actor bigint) RETURNS boolean
LANGUAGE sql STABLE AS $$
 SELECT social_v2_live(actor)
   AND NOT EXISTS(SELECT 1 FROM identity_party_archive a WHERE a.party_id=actor)
$$;
CREATE OR REPLACE FUNCTION interaction_blocked(a bigint,b bigint) RETURNS boolean
LANGUAGE sql STABLE AS $$
 SELECT a IS NOT NULL AND b IS NOT NULL AND a<>b AND (
   EXISTS(SELECT 1 FROM social_v2_pair p WHERE p.party_a=least(a,b) AND p.party_b=greatest(a,b)
     AND (p.block_a OR p.block_b))
   OR EXISTS(SELECT 1 FROM directory_profile_block x
     JOIN directory_profile p ON p.id=x.blocker_profile_id
     JOIN directory_profile q ON q.id=x.blocked_profile_id
     WHERE (p.subject_party_id=a AND q.subject_party_id=b)
        OR (p.subject_party_id=b AND q.subject_party_id=a)))
$$;
\ir ../../tdf-hq/sql/2026-12-02_music_neighborhood.sql
INSERT INTO party SELECT n,'Person '||n,false FROM generate_series(1,12) n;
INSERT INTO user_credential SELECT n,n,true FROM generate_series(1,12) n;
UPDATE social_v2_runtime SET enabled=true WHERE singleton;
INSERT INTO social_v2_preference(party_id,discoverable) SELECT id,true FROM party;
INSERT INTO artist_profile VALUES(2),(3);
INSERT INTO fan_profile_genre_membership VALUES(1,43);
INSERT INTO artist_profile_genre_membership VALUES(2,43);
SELECT music_neighborhood_save(id,'','','',true,false) FROM party;
SELECT music_neighborhood_save(1,'Dub','Batería','Producción',true,false);
SELECT music_neighborhood_save(4,'Dub','Producción','Batería',true,false);
SELECT music_neighborhood_save(5,'Jazz','Batería','',true,false);
DO $$
BEGIN
  ASSERT music_neighborhood(1,1,'artist')#>>'{items,0,partyId}'='2';
  ASSERT music_neighborhood(1,1,'collaborator')#>>'{items,0,partyId}'='4';
  ASSERT music_neighborhood(4,4,'collaborator')#>>'{items,0,partyId}'='1';
END $$;
INSERT INTO social_v2_pair(party_a,party_b,follow_a)
SELECT actor,peer,true FROM (VALUES(1),(3)) a(actor) CROSS JOIN generate_series(7,12) peer;
INSERT INTO social_v2_pair(party_a,party_b,follow_a) VALUES(1,2,true),(2,5,true);
DO $$
DECLARE result jsonb; hidden jsonb;
BEGIN
  result := music_neighborhood(1,1,'artist');
  ASSERT result#>>'{items,0,partyId}'='2';
  ASSERT EXISTS(SELECT FROM jsonb_array_elements(result->'items') n WHERE n->>'partyId'='3' AND n->>'mutual'='6');
  ASSERT music_neighborhood(1,2,'artist')#>>'{items,0,partyId}'='5';
  ASSERT social_v2_mutate(1,5,'follow',0,'music-journey')->>'following'='true';
  UPDATE music_neighborhood_profile SET share_edges=false WHERE party_id=5;
  ASSERT music_neighborhood(1,2,'artist')->'items'='[]'::jsonb;
  UPDATE music_neighborhood_profile SET share_edges=false WHERE party_id=3;
  hidden := music_neighborhood(1,1,'artist');
  DELETE FROM social_v2_pair WHERE party_a=3;
  ASSERT hidden=music_neighborhood(1,1,'artist');
  UPDATE social_v2_preference SET discoverable=false WHERE party_id=2;
  ASSERT music_neighborhood(1,2,'artist')->>'error'='unavailable';
  UPDATE social_v2_pair SET block_b=true,follow_a=false WHERE party_a=1 AND party_b=5;
  ASSERT music_neighborhood(1,5,'artist')->>'error'='unavailable';
  ASSERT music_neighborhood(5,1,'artist')->>'error'='unavailable';
  INSERT INTO directory_profile VALUES(10,1),(40,4);
  INSERT INTO directory_profile_block VALUES(40,10);
  ASSERT music_neighborhood(1,4,'collaborator')->>'error'='unavailable';
  ASSERT music_neighborhood(4,1,'collaborator')->>'error'='unavailable';
  UPDATE social_v2_preference SET personalized=false WHERE party_id=1;
  ASSERT NOT EXISTS(SELECT FROM jsonb_array_elements(music_neighborhood(1,1,'collaborator')->'items') n WHERE (n->>'fit')::int>0 OR (n->>'mutual')::int>0);
END $$;

-- Exercise listening consent independently from declared taste and fit precedence with installed weights.
DELETE FROM directory_profile_block;
UPDATE social_v2_preference SET personalized=true,discoverable=true;
INSERT INTO music_favorite VALUES(1,31);
INSERT INTO music_release_track VALUES(31,32);
INSERT INTO music_public_release VALUES(32,2);
INSERT INTO artist_profile_genre_membership VALUES(3,43);
DELETE FROM fan_profile_genre_membership;
DO $$
BEGIN
  ASSERT NOT EXISTS(SELECT FROM jsonb_array_elements(music_neighborhood(1,1,'artist')->'items') n WHERE (n->>'listening')::boolean);
  UPDATE music_neighborhood_profile SET use_listening=true WHERE party_id=1;
  ASSERT EXISTS(SELECT FROM jsonb_array_elements(music_neighborhood(1,1,'artist')->'items') n WHERE n->>'partyId'='3' AND (n->>'listening')::boolean);
  INSERT INTO music_neighborhood_model VALUES('artist',1,10);
  UPDATE social_v2_preference SET discoverable=false WHERE party_id=2;
  ASSERT NOT EXISTS(SELECT FROM jsonb_array_elements(music_neighborhood(1,1,'artist')->'items') n WHERE (n->>'listening')::boolean);
END $$;
