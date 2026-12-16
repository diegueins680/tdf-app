BEGIN;

CREATE TABLE IF NOT EXISTS music_neighborhood_profile (
  party_id bigint PRIMARY KEY REFERENCES party(id) ON DELETE CASCADE,
  style text NOT NULL CHECK (length(style)<=64),
  offers text NOT NULL CHECK (length(offers)<=64),
  seeks text NOT NULL CHECK (length(seeks)<=64),
  share_edges boolean NOT NULL DEFAULT false,
  use_listening boolean NOT NULL DEFAULT false
);

-- Optional per-mode coefficients from the offline evaluation. Empty uses baseline.
CREATE TABLE IF NOT EXISTS music_neighborhood_model (
  mode text PRIMARY KEY CHECK (mode IN ('artist','collaborator')),
  genres_weight double precision NOT NULL CHECK (genres_weight BETWEEN 0 AND 10),
  mutual_weight double precision NOT NULL CHECK (mutual_weight BETWEEN 0 AND 10)
);

CREATE OR REPLACE FUNCTION music_neighborhood_overlap(a text,b text) RETURNS integer
LANGUAGE sql IMMUTABLE AS $$
  SELECT count(*)::int FROM (
    SELECT lower(trim(tag)) FROM unnest(string_to_array(a,',')) tag WHERE trim(tag)<>''
    INTERSECT
    SELECT lower(trim(tag)) FROM unnest(string_to_array(b,',')) tag WHERE trim(tag)<>''
  ) matches
$$;

CREATE OR REPLACE FUNCTION music_neighborhood_save(actor bigint, style_in text, offers_in text, seeks_in text, share_in boolean, listen_in boolean)
RETURNS jsonb LANGUAGE plpgsql AS $$
BEGIN
  IF NOT EXISTS (SELECT FROM social_v2_runtime WHERE enabled) THEN RETURN '{"error":"disabled"}'; END IF;
  IF NOT interaction_actor_live(actor) THEN RETURN '{"error":"unavailable"}'; END IF;
  IF greatest(length(style_in),length(offers_in),length(seeks_in))>64 THEN RETURN '{"error":"invalid"}'; END IF;
  INSERT INTO music_neighborhood_profile VALUES(actor,trim(style_in),trim(offers_in),trim(seeks_in),share_in,listen_in)
  ON CONFLICT(party_id) DO UPDATE SET style=excluded.style, offers=excluded.offers,
    seeks=excluded.seeks, share_edges=excluded.share_edges,use_listening=excluded.use_listening;
  RETURN '{"saved":true}';
END $$;

CREATE OR REPLACE FUNCTION music_neighborhood(actor bigint, focus bigint, mode text)
RETURNS jsonb LANGUAGE plpgsql STABLE AS $$
DECLARE personal boolean;
BEGIN
  IF NOT EXISTS (SELECT FROM social_v2_runtime WHERE enabled) THEN RETURN '{"error":"disabled"}'; END IF;
  IF mode NOT IN ('artist','collaborator') THEN RETURN '{"error":"invalid"}'; END IF;
  IF NOT interaction_actor_live(actor) THEN RETURN '{"error":"unavailable"}'; END IF;
  SELECT coalesce((SELECT personalized FROM social_v2_preference WHERE party_id=actor),true) INTO personal;
  RETURN (WITH visible AS MATERIALIZED (
    SELECT p.id,p.display_name, coalesce(n.share_edges,false) AS shares,n.style,n.offers,
      social_v2_pair_json(actor,p.id,r) AS relationship
    FROM social_v2_preference s JOIN party p ON p.id=s.party_id
    LEFT JOIN music_neighborhood_profile n ON n.party_id=p.id
    LEFT JOIN social_v2_pair r ON r.party_a=least(actor,p.id) AND r.party_b=greatest(actor,p.id)
    WHERE p.id<>actor AND s.discoverable AND NOT s.closed AND interaction_actor_live(p.id) AND NOT interaction_blocked(actor,p.id)
      AND NOT coalesce(CASE WHEN actor=r.party_a THEN r.mute_a OR r.dismiss_a ELSE r.mute_b OR r.dismiss_b END,false)
  ), edges AS MATERIALIZED (
    -- Only the viewer sees their own outgoing edges without joint publication consent.
    SELECT e.src,e.dst FROM social_v2_pair p
    CROSS JOIN LATERAL (VALUES(p.party_a,p.party_b,p.follow_a),(p.party_b,p.party_a,p.follow_b)) e(src,dst,follows)
    JOIN visible dest ON dest.id=e.dst LEFT JOIN visible src ON src.id=e.src
    WHERE e.follows AND NOT interaction_blocked(e.src,e.dst)
      AND (e.src=actor OR (src.shares AND dest.shares))
  ), mutuals AS (
    SELECT b.src,count(*) AS total FROM edges a JOIN edges b ON b.dst=a.dst
    WHERE personal AND a.src=actor AND b.src<>actor GROUP BY b.src
  ), recordings AS (
    SELECT recording_id FROM music_favorite WHERE party_id=actor
    UNION SELECT recording_id FROM music_playback_history WHERE party_id=actor AND play_count>=2
  ), listening_artists AS (
    SELECT DISTINCT pub.artist_party_id FROM music_neighborhood_profile me
    JOIN recordings ON true JOIN music_release_track track USING(recording_id)
    JOIN music_public_release pub ON pub.release_version_id=track.release_version_id
    JOIN visible source ON source.id=pub.artist_party_id
    WHERE me.party_id=actor AND personal AND me.use_listening AND mode='artist'
  ), listening_genres AS (
    SELECT DISTINCT g.genre_id FROM listening_artists a JOIN artist_profile_genre_membership g USING(artist_party_id)
  ), candidates AS (
    SELECT v.*, (outgoing.dst IS NOT NULL) AS edge,
      personal AND music_neighborhood_overlap(me.seeks,v.offers)>0 AS skill,
      CASE WHEN personal THEN (music_neighborhood_overlap(me.style,v.style) + (SELECT count(*)
        FROM fan_profile_genre_membership f JOIN artist_profile_genre_membership g USING(genre_id)
        WHERE f.fan_party_id=actor AND g.artist_party_id=v.id)) ELSE 0 END AS genres,
      coalesce(m.total,0) AS mutual,
      EXISTS(SELECT FROM listening_genres l JOIN artist_profile_genre_membership g USING(genre_id) WHERE g.artist_party_id=v.id) AS listening,
      EXISTS(SELECT FROM artist_profile ap WHERE ap.artist_party_id=v.id) AS artist
    FROM visible v LEFT JOIN edges outgoing ON outgoing.src=focus AND outgoing.dst=v.id
    LEFT JOIN mutuals m ON m.src=v.id LEFT JOIN music_neighborhood_profile me ON me.party_id=actor
    WHERE v.id<>focus
  ), scored AS (
    SELECT *, (CASE WHEN mode='collaborator' AND skill THEN 3 ELSE 0 END + least(2,genres + listening::int)) AS fit
    FROM candidates WHERE (focus=actor OR edge) AND
      (edge OR CASE WHEN mode='artist' THEN artist ELSE coalesce(offers,'')<>'' END)
  ), weighted AS (
    SELECT s.*,coalesce(m.genres_weight*least(s.genres,5)/5.0 + m.mutual_weight*least(s.mutual,10)/10.0,0) AS learned
    FROM scored s LEFT JOIN music_neighborhood_model m ON m.mode=$3 AND personal
  ), ranked AS (
    SELECT *,row_number() OVER (PARTITION BY edge ORDER BY fit DESC,learned DESC,mutual DESC,md5(id::text||current_date::text),id) AS pos FROM weighted
  )
  SELECT CASE WHEN focus<>actor AND NOT EXISTS(SELECT FROM visible WHERE id=focus)
    THEN '{"error":"unavailable"}'::jsonb ELSE jsonb_build_object(
    'center',(SELECT display_name FROM party WHERE id=focus),
    'preferences',(SELECT jsonb_build_object('style',style,'offers',offers,'seeks',seeks,'shareEdges',share_edges,'useListening',use_listening)
      FROM music_neighborhood_profile WHERE party_id=actor),
    'items',coalesce((SELECT jsonb_agg(jsonb_build_object('partyId',id,'displayName',display_name,
      'edge',edge,'fit',fit,'mutual',mutual,'genre',genres>0,'listening',listening,'skill',coalesce(skill,false) AND mode='collaborator',
      'following',(relationship->>'following')::boolean,'revision',(relationship->>'revision')::bigint)
      ORDER BY fit DESC,learned DESC,mutual DESC,pos,id) FROM ranked WHERE pos<=10),'[]'::jsonb)) END);
END $$;
REVOKE ALL ON FUNCTION music_neighborhood(bigint,bigint,text), music_neighborhood_save(bigint,text,text,text,boolean,boolean) FROM PUBLIC;
COMMIT;
