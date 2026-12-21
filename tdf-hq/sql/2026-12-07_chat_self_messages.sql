-- A personal thread has the same active participant in both DM slots.
-- Always apply the write guard to it, including before social activation.
BEGIN;
SET LOCAL lock_timeout = '5s';
SET LOCAL statement_timeout = '30s';

CREATE OR REPLACE FUNCTION social_v2_dm_required(a bigint,b bigint) RETURNS boolean
LANGUAGE sql STABLE AS $$
  SELECT a=b OR coalesce((SELECT activated_once FROM social_v2_runtime WHERE singleton),true)
    OR EXISTS(SELECT 1 FROM social_v2_pair WHERE party_a=least(a,b) AND party_b=greatest(a,b))
    OR EXISTS(SELECT 1 FROM social_v2_preference WHERE party_id IN (a,b) AND closed)
$$;
CREATE OR REPLACE FUNCTION social_v2_dm_allowed(a bigint,b bigint) RETURNS boolean
LANGUAGE sql STABLE AS $$
  SELECT CASE WHEN a=b THEN social_v2_live(a) ELSE social_v2_allowed(a,b) AND EXISTS(
    SELECT 1 FROM social_v2_pair WHERE party_a=least(a,b) AND party_b=greatest(a,b)
      AND consent_a AND consent_b AND NOT block_a AND NOT block_b) END
$$;

CREATE OR REPLACE FUNCTION social_v2_chat_open(actor bigint,other bigint,legacy_admin boolean)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE a bigint := least(actor,other); b bigint := greatest(actor,other);
  thread chat_thread%ROWTYPE; last_message chat_message%ROWTYPE; name text;
BEGIN
  IF actor IS NULL OR other IS NULL OR actor<=0 OR other<=0 THEN
    RETURN '{"error":"invalid"}'::jsonb;
  END IF;
  PERFORM id FROM party WHERE id IN (a,b) ORDER BY id FOR UPDATE;
  PERFORM id FROM user_credential WHERE party_id IN (a,b) ORDER BY id FOR UPDATE;
  SELECT display_name INTO name FROM party WHERE id=other;
  IF name IS NULL THEN RETURN '{"error":"unavailable"}'::jsonb; END IF;
  IF NOT social_v2_chat_can_send(actor,other,legacy_admin) THEN RETURN '{"error":"forbidden"}'::jsonb; END IF;
  INSERT INTO chat_thread(dm_party_a,dm_party_b,created_at,updated_at)
    VALUES(a,b,clock_timestamp(),clock_timestamp()) ON CONFLICT(dm_party_a,dm_party_b) DO NOTHING;
  SELECT * INTO thread FROM chat_thread WHERE dm_party_a=a AND dm_party_b=b;
  SELECT * INTO last_message FROM chat_message WHERE thread_id=thread.id ORDER BY id DESC LIMIT 1;
  RETURN jsonb_build_object('result',jsonb_build_object('ctThreadId',thread.id,'ctOtherPartyId',other,
    'ctOtherDisplayName',name,'ctLastMessage',last_message.body,'ctLastMessageAt',last_message.created_at,
    'ctUpdatedAt',thread.updated_at));
END $$;

CREATE OR REPLACE FUNCTION chat_message_notify_recipient() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE recipient bigint; notice bigint;
BEGIN
  SELECT CASE WHEN NEW.sender_party_id=t.dm_party_a THEN t.dm_party_b ELSE t.dm_party_a END
    INTO recipient FROM chat_thread t
    WHERE t.id=NEW.thread_id AND NEW.sender_party_id IN (t.dm_party_a,t.dm_party_b);
  IF recipient IS NULL THEN RAISE EXCEPTION 'chat_notification_invalid_participant'; END IF;
  IF recipient=NEW.sender_party_id THEN RETURN NEW; END IF;
  -- Minimized content: no private message text, sender name or email in the inbox.
  INSERT INTO notification(recipient_party_id,notif_type,title,body,target_type,target_key,is_read,created_at)
    VALUES(recipient,'chat.message','Nuevo mensaje','Tienes un mensaje nuevo en TDF.',
      'chat_thread',NEW.thread_id::text,false,NEW.created_at) RETURNING id INTO notice;
  INSERT INTO chat_message_notification(message_id,notification_id) VALUES(NEW.id,notice);
  INSERT INTO chat_delivery_outbox(notification_id,message_id,recipient_party_id,thread_id,channel,due_at)
    VALUES (notice,NEW.id,recipient,NEW.thread_id,'push',now()),
           (notice,NEW.id,recipient,NEW.thread_id,'email',now() + interval '10 minutes');
  RETURN NEW;
END $$;

COMMIT;
