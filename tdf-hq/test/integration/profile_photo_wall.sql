\set ON_ERROR_STOP on
CREATE TABLE party(id bigint PRIMARY KEY,is_org boolean,display_name text);
CREATE TABLE user_credential(id bigint PRIMARY KEY,party_id bigint,active boolean);
CREATE TABLE fan_profile(fan_party_id bigint PRIMARY KEY,display_name text);
\i tdf-hq/sql/2026-09-14_social_v2_foundation.sql
\i tdf-hq/sql/2026-11-04_content_storage.sql
\i tdf-hq/sql/2026-12-04_profile_photo_wall.sql
INSERT INTO party VALUES (1,false,'Autora'),(2,false,'Perfil'),(3,false,'Visitante');
INSERT INTO user_credential SELECT id,id,true FROM party;
INSERT INTO content_storage_account(party_id) VALUES(1);
INSERT INTO content_storage_upload(id,owner_party_id,request_key,fingerprint,byte_size,destination,visibility,file_name,media_type,sha256,status,lease_id,lease_until,completed_at)
SELECT gen_random_uuid(),1,lpad(i::text,64,'0'),repeat('a',64),100,'tdf','public',i||'.jpg','image/jpeg',repeat('a',64),'completed',gen_random_uuid(),now(),now() FROM generate_series(1,6) i;
DO $$
DECLARE photos uuid[]; k uuid:=gen_random_uuid(); first_id bigint; entry jsonb;
BEGIN
 SELECT array_agg(id ORDER BY file_name) INTO photos FROM content_storage_upload;
 first_id:=profile_photo_post_create(1,2,k,'Fotos del encuentro',photos);
 ASSERT first_id>0;
 ASSERT profile_photo_post_create(1,2,k,'Fotos del encuentro',photos)=first_id;
 ASSERT profile_photo_post_create(1,2,k,'distinto',photos)=-3;
 ASSERT profile_photo_post_create(3,2,gen_random_uuid(),'archivo ajeno',photos)=-2;
 SELECT item INTO STRICT entry FROM profile_photo_wall(3,2,NULL,'https://media.test') item;
 ASSERT entry->>'authorName'='Autora' AND jsonb_array_length(entry->'photos')=6;
 ASSERT entry->'photos'->>0='https://media.test/content/'||photos[1]||'.jpg';
 ASSERT NOT EXISTS(SELECT FROM profile_photo_wall(3,2,first_id,'https://media.test'));
 INSERT INTO social_v2_pair(party_a,party_b,block_b) VALUES(1,2,true);
 ASSERT profile_photo_post_create(1,2,gen_random_uuid(),'blocked',photos)=-1;
 ASSERT NOT EXISTS(SELECT FROM profile_photo_wall(3,2,NULL,'https://media.test'));
END $$;
