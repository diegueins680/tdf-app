BEGIN;
SET LOCAL lock_timeout = '10s';

-- Membership in this table is explicit consent to publish a rolling chart.
CREATE TABLE IF NOT EXISTS music_shared_listener_chart (
  party_id bigint PRIMARY KEY REFERENCES party(id) ON DELETE CASCADE
);

-- Return only stable references and public playback metadata. The asset
-- endpoint reauthorizes the selected rendition when the player opens it.
CREATE OR REPLACE FUNCTION music_profile_recordings(
  artist_filter bigint, recording_filter uuid, territory text
) RETURNS TABLE (recording_id uuid, published_at timestamptz, release_id uuid,
                 disc_number integer, track_number integer, item jsonb)
LANGUAGE sql STABLE AS $$
  SELECT DISTINCT ON (r.id) r.id, p.published_at, p.id, t.disc_number, t.track_number,
    jsonb_build_object('trackId',t.id,'recordingId',r.id,'releaseId',p.id,
      'releaseVersionId',p.release_version_id,'title',r.canonical_title,
      'displayArtist',COALESCE(NULLIF(t.display_artist,''),p.display_artist),
      'durationMs',r.duration_ms,'sources',delivery.sources)
  FROM music_public_release p
  JOIN music_release_track t ON t.release_version_id=p.release_version_id
  JOIN music_recording r ON r.id=t.recording_id
  JOIN LATERAL (
    SELECT jsonb_agg(jsonb_build_object('assetId',a.id,'role',a.asset_role,
      'mediaType',a.media_type,'technicalMetadata',jsonb_strip_nulls(jsonb_build_object(
        'loudness_lufs',CASE WHEN jsonb_typeof(a.technical_metadata->'loudness_lufs')='number'
          THEN a.technical_metadata->'loudness_lufs' END,
        'bitrate_kbps',CASE WHEN jsonb_typeof(a.technical_metadata->'bitrate_kbps')='number'
          THEN a.technical_metadata->'bitrate_kbps' END)))
      ORDER BY a.asset_role,a.id) AS sources
    FROM music_asset a
    WHERE a.release_version_id=p.release_version_id AND a.recording_id=r.id
      AND a.asset_role IN ('stream_audio','preview_audio')
      AND music_public_asset_accessible(a.id,territory)
    HAVING count(*) > 0
  ) delivery ON TRUE
  WHERE (artist_filter IS NULL OR p.artist_party_id=artist_filter)
    AND (recording_filter IS NULL OR r.id=recording_filter)
  ORDER BY r.id,p.published_at DESC,p.id,t.disc_number,t.track_number,t.id
$$;

CREATE OR REPLACE FUNCTION music_artist_profile_songs(artist bigint, territory text, page_offset integer)
RETURNS SETOF jsonb LANGUAGE sql STABLE AS $$
  SELECT r.item FROM music_profile_recordings(artist,NULL,territory) r
  LEFT JOIN music_artist_featured_track f ON f.artist_party_id=artist
  ORDER BY (r.recording_id=f.recording_id) DESC NULLS LAST,r.published_at DESC,
           r.release_id,r.disc_number,r.track_number,r.recording_id
  LIMIT 50 OFFSET page_offset
$$;

-- NULL means the public resource is absent. The private handler supplies its
-- authenticated principal as BOTH arguments; the public handler supplies NULL.
CREATE OR REPLACE FUNCTION music_listener_chart(owner_id bigint, viewer_id bigint, territory text)
RETURNS jsonb LANGUAGE sql STABLE AS $$
  WITH visibility AS (
    SELECT EXISTS (SELECT FROM music_shared_listener_chart s WHERE s.party_id=owner_id) AS shared
  )
  SELECT jsonb_build_object('published',shared,'songs',COALESCE((
    SELECT jsonb_agg(item || jsonb_build_object('playCount',plays)
                     ORDER BY plays DESC,last_play DESC,recording_id)
    FROM (
      SELECT r.item,counts.* FROM (
        SELECT e.recording_id,count(*) AS plays,max(e.occurred_at) AS last_play
        FROM music_playback_event e
        WHERE e.party_id=owner_id AND e.eligible_play
          AND e.occurred_at > CURRENT_TIMESTAMP - interval '720 hours'
          AND e.occurred_at <= CURRENT_TIMESTAMP
        GROUP BY e.recording_id
      ) counts
      JOIN LATERAL music_profile_recordings(NULL,counts.recording_id,territory) r ON TRUE
      ORDER BY plays DESC,last_play DESC,counts.recording_id LIMIT 10
    ) ranked
  ),'[]'::jsonb))
  FROM visibility WHERE owner_id=viewer_id OR shared
$$;
COMMIT;
