-- Bring the columns up-to-date with the lot items, as they aren't
-- maintained while this migration is applied
UPDATE public.lot l
SET shares_purchased = s.purchased,
    shares_owned = s.owned,
    purchase_price = s.price
FROM (
  SELECT lot.id,
         COALESCE(SUM(i.shares) FILTER (WHERE i.action IN ('buy', 'receive')), 0) AS purchased,
         COALESCE(SUM(CASE WHEN i.action IN ('buy', 'receive') THEN i.shares ELSE -i.shares END), 0) AS owned,
         COALESCE(MAX(i.price) FILTER (WHERE i.action IN ('buy', 'receive')), 0) AS price
  FROM public.lot lot
  LEFT JOIN public.lot_item i ON i.lot_id = lot.id
  GROUP BY lot.id
) s
WHERE s.id = l.id;
ALTER TABLE public.lot ALTER COLUMN shares_purchased SET NOT NULL;
ALTER TABLE public.lot ALTER COLUMN purchase_price SET NOT NULL;
