CREATE SEQUENCE public.passkey_id_seq
    START WITH 1 INCREMENT BY 1 NO MINVALUE NO MAXVALUE CACHE 1;
ALTER SEQUENCE public.passkey_id_seq OWNER TO ddl_user;
CREATE TABLE public.passkey (
    id integer NOT NULL,
    user_id integer NOT NULL,
    name character varying(100) NOT NULL,
    credential_id text NOT NULL,
    public_key text NOT NULL,
    user_handle character varying(100) NOT NULL,
    signature_count bigint NOT NULL,
    last_used_at timestamp with time zone,
    created_at timestamp with time zone DEFAULT now() NOT NULL,
    updated_at timestamp with time zone DEFAULT now() NOT NULL
);
ALTER TABLE public.passkey OWNER TO ddl_user;
ALTER SEQUENCE public.passkey_id_seq
    OWNED BY public.passkey.id;
ALTER TABLE ONLY public.passkey
    ALTER COLUMN id SET DEFAULT
    nextval('public.passkey_id_seq'::regclass);
ALTER TABLE ONLY public.passkey
    ADD CONSTRAINT passkey_pkey PRIMARY KEY (id);
CREATE UNIQUE INDEX uk_passkey_credential_id
    ON public.passkey USING btree (credential_id);
CREATE INDEX ix_passkey_user_id
    ON public.passkey USING btree (user_id);
CREATE INDEX ix_passkey_user_handle
    ON public.passkey USING btree (user_handle);
ALTER TABLE ONLY public.passkey
    ADD CONSTRAINT fk_passkey_user
    FOREIGN KEY (user_id) REFERENCES public."user"(id) ON DELETE CASCADE;
GRANT SELECT,INSERT,DELETE,UPDATE ON TABLE public.passkey TO app_user;
GRANT SELECT,UPDATE ON SEQUENCE public.passkey_id_seq TO app_user;
