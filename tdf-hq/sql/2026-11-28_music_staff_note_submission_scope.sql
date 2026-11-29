-- MEDIA-MUSIC-RELEASE-001: staff-only editorial notes do not block submission.
--
-- music_check_submission reports open_change_requests while any editorial
-- comment on the version is open. Staff-only notes are internal: the artist
-- team can neither read nor resolve them (#514), so an open one would stop a
-- submission the artist has no means to unblock. Only comments the artist
-- team can see count from now on. Staff-only notes keep their own state and
-- remain visible to, and resolvable by, strict administrators.
--
-- The earlier definition is kept under a new name and wrapped, as the party
-- details, preview range and resource graph migrations did, so every other
-- check is unchanged. Safe to run again.

BEGIN;

SET LOCAL lock_timeout = '10s';

DO $$ BEGIN
  IF to_regprocedure('music_check_submission_before_staff_note_scope(uuid)') IS NULL THEN
    ALTER FUNCTION music_check_submission(UUID) RENAME TO music_check_submission_before_staff_note_scope;
  END IF;
END $$;

CREATE OR REPLACE FUNCTION music_check_submission(version_id UUID)
RETURNS TABLE(field_path TEXT,error_code TEXT,message TEXT) LANGUAGE SQL STABLE AS $$
  SELECT checks.field_path,checks.error_code,checks.message
  FROM music_check_submission_before_staff_note_scope(version_id) checks
  WHERE checks.error_code<>'open_change_requests'
     OR EXISTS (SELECT 1 FROM music_editorial_comment note
       WHERE note.release_version_id=version_id
         AND note.resolution_state='open'
         AND note.visibility<>'staff_only');
$$;

COMMIT;
