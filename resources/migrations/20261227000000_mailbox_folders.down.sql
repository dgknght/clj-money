ALTER TABLE public.mailbox ADD COLUMN folder character varying(255) NOT NULL DEFAULT 'INBOX';
ALTER TABLE public.mailbox ADD COLUMN uid_validity bigint;
ALTER TABLE public.mailbox ADD COLUMN last_uid bigint;
ALTER TABLE public.mailbox DROP COLUMN folders;
ALTER TABLE public.mailbox DROP COLUMN folder_states;
