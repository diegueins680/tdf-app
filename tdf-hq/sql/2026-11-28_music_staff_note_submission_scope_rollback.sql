-- Rollback for 2026-11-28_music_staff_note_submission_scope.sql
-- (MEDIA-MUSIC-RELEASE-001). Restores the check that counts every open
-- editorial comment, including staff-only notes.

BEGIN;

SET LOCAL lock_timeout = '10s';

DROP FUNCTION music_check_submission(UUID);
ALTER FUNCTION music_check_submission_before_staff_note_scope(UUID) RENAME TO music_check_submission;

COMMIT;
