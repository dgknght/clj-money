ALTER TABLE public.mailbox ADD COLUMN folders text;
ALTER TABLE public.mailbox ADD COLUMN folder_states text;
-- the folders are edn, like the allowed senders; the poll state of the one
-- folder is forgotten, so the next check reads its unread messages
UPDATE public.mailbox
SET folders = '["' || replace(replace(folder, '\', '\\'), '"', '\"') || '"]';
ALTER TABLE public.mailbox ALTER COLUMN folders SET NOT NULL;
ALTER TABLE public.mailbox DROP COLUMN folder;
ALTER TABLE public.mailbox DROP COLUMN uid_validity;
ALTER TABLE public.mailbox DROP COLUMN last_uid;
