CREATE SEQUENCE public.bank_import_id_seq
    START WITH 1 INCREMENT BY 1 NO MINVALUE NO MAXVALUE CACHE 1;
ALTER SEQUENCE public.bank_import_id_seq OWNER TO ddl_user;
CREATE TABLE public.bank_import (
    id integer NOT NULL,
    account_id integer NOT NULL,
    status character varying(20) NOT NULL DEFAULT 'pending',
    plan text,
    error text,
    created_at timestamp with time zone DEFAULT now() NOT NULL,
    updated_at timestamp with time zone DEFAULT now() NOT NULL
);
ALTER TABLE public.bank_import OWNER TO ddl_user;
ALTER SEQUENCE public.bank_import_id_seq
    OWNED BY public.bank_import.id;
ALTER TABLE ONLY public.bank_import
    ALTER COLUMN id SET DEFAULT
    nextval('public.bank_import_id_seq'::regclass);
ALTER TABLE ONLY public.bank_import
    ADD CONSTRAINT bank_import_pkey PRIMARY KEY (id);
CREATE INDEX ix_bank_import_account_id
    ON public.bank_import USING btree (account_id);
ALTER TABLE ONLY public.bank_import
    ADD CONSTRAINT fk_bank_import_account
    FOREIGN KEY (account_id) REFERENCES public.account(id) ON DELETE CASCADE;
GRANT SELECT,INSERT,DELETE,UPDATE ON TABLE public.bank_import TO app_user;
GRANT SELECT,UPDATE ON SEQUENCE public.bank_import_id_seq TO app_user;
