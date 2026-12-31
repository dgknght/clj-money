-- These values are now derived from the lot items. The columns are kept, for
-- now, but are no longer written.
ALTER TABLE public.lot ALTER COLUMN shares_purchased DROP NOT NULL;
ALTER TABLE public.lot ALTER COLUMN purchase_price DROP NOT NULL;
