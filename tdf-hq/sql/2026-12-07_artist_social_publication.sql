ALTER TABLE public.social_sync_post
  ADD COLUMN IF NOT EXISTS source_public boolean NOT NULL DEFAULT false;

CREATE INDEX IF NOT EXISTS social_sync_public_artist_recent
    ON public.social_sync_post (artist_party_id, fetched_at DESC, id DESC)
    WHERE source_public AND permalink IS NOT NULL;
