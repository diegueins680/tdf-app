BEGIN;
CREATE TABLE IF NOT EXISTS trial_request_follow_up (
    request_id bigint NOT NULL REFERENCES trial_request(id) ON DELETE CASCADE,
    author_id bigint NOT NULL REFERENCES party(id),
    entry_key uuid NOT NULL,
    body text NOT NULL CHECK (length(trim(body)) BETWEEN 1 AND 2000),
    created_at timestamptz NOT NULL DEFAULT CURRENT_TIMESTAMP,
    PRIMARY KEY (request_id, author_id, entry_key)
);
COMMIT;
