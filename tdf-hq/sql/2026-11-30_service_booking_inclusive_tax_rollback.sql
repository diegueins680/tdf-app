-- Reinterpreting tax-inclusive booking prices as additive could overcharge
-- customers or misstate tax. Retain the columns when rolling back binaries:
-- older writers are fenced by the tax mode guard and keep additive policies.
DO $$ BEGIN
 RAISE EXCEPTION 'Inclusive booking tax is forward-only; do not remove purchased tax mode or rewrite financial history';
END $$;
