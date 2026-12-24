BEGIN;
CREATE TABLE profile_photo_post (
  id bigserial PRIMARY KEY,
  profile_id bigint NOT NULL REFERENCES party(id),
  author_id bigint NOT NULL REFERENCES party(id),
  request_id uuid NOT NULL,
  caption text NOT NULL CHECK (length(caption) <= 1000),
  file_ids uuid[] NOT NULL CHECK (cardinality(file_ids) BETWEEN 1 AND 12),
  created_at timestamptz NOT NULL DEFAULT now(),
  removed boolean NOT NULL DEFAULT false,
  UNIQUE(author_id, request_id)
);
CREATE INDEX profile_photo_wall_recent ON profile_photo_post(profile_id,id DESC) WHERE NOT removed;

CREATE FUNCTION profile_photo_post_create(actor bigint, target bigint, request uuid, body text, photos uuid[])
RETURNS bigint LANGUAGE plpgsql AS $$
DECLARE existing profile_photo_post; accepted int; new_id bigint;
BEGIN
  IF NOT social_v2_allowed(actor,target) THEN RETURN -1; END IF;
  IF request IS NULL OR body IS NULL OR length(body)>1000 OR photos IS NULL OR
     cardinality(photos) NOT BETWEEN 1 AND 12 OR
     (SELECT count(DISTINCT f) FROM unnest(photos) f) <> cardinality(photos) THEN RETURN -2; END IF;
  -- The handler holds the actor and target locks inside the authenticated write.
  SELECT * INTO existing FROM profile_photo_post WHERE author_id=actor AND request_id=request;
  IF FOUND THEN
    IF existing.profile_id=target AND existing.caption=body AND existing.file_ids=photos AND NOT existing.removed
      THEN RETURN existing.id; END IF;
    RETURN -3;
  END IF;
  SELECT count(*) INTO accepted FROM (
    SELECT id FROM content_storage_upload WHERE id=ANY(photos) AND owner_party_id=actor AND
      destination='tdf' AND visibility='public' AND status='completed' AND
      media_type IN ('image/jpeg','image/png','image/webp','image/gif') ORDER BY id FOR SHARE
  ) ready;
  IF accepted<>cardinality(photos) THEN RETURN -2; END IF;
  INSERT INTO profile_photo_post(profile_id,author_id,request_id,caption,file_ids)
    VALUES(target,actor,request,body,photos) RETURNING id INTO new_id;
  RETURN new_id;
END $$;

CREATE FUNCTION profile_photo_wall(viewer bigint,target bigint,before_id bigint,asset_base text)
RETURNS SETOF jsonb LANGUAGE sql STABLE AS $$
  SELECT jsonb_build_object('id',p.id,'authorId',p.author_id,'authorName',coalesce(nullif(f.display_name,''),a.display_name),
    'caption',p.caption,'createdAt',p.created_at,'photos',media.urls)
  FROM profile_photo_post p JOIN party a ON a.id=p.author_id
  LEFT JOIN fan_profile f ON f.fan_party_id=a.id
  CROSS JOIN LATERAL (
    SELECT jsonb_agg(asset_base || '/content/' || u.id::text ||
      CASE u.media_type WHEN 'image/jpeg' THEN '.jpg' WHEN 'image/png' THEN '.png'
        WHEN 'image/webp' THEN '.webp' WHEN 'image/gif' THEN '.gif' END ORDER BY item.ord) urls
    FROM unnest(p.file_ids) WITH ORDINALITY item(id,ord)
    JOIN content_storage_upload u ON u.id=item.id AND u.owner_party_id=p.author_id
      AND u.destination='tdf' AND u.visibility='public' AND u.status='completed'
  ) media
  WHERE p.profile_id=target AND NOT p.removed AND (before_id IS NULL OR p.id<before_id)
    AND social_v2_allowed(viewer,target) AND social_v2_allowed(viewer,p.author_id)
    AND social_v2_allowed(target,p.author_id) AND media.urls IS NOT NULL
  ORDER BY p.id DESC LIMIT 20
$$;
COMMIT;
