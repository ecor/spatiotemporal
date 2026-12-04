-- =============================================================================
-- Summary tables of ts (materialized views), used by the HoloViz app
-- (inst/holoviz-bd) to start quickly with hundreds of millions of rows in ts.
--
--   ts_summary_availability : values per variable, station and year
--                             (n = valid values, n_rows = all rows, first/last time)
--   ts_summary_attrvalue    : rows per variable and attrvalue
--
-- They are NOT updated automatically: after loading new data, refresh them
-- from R with stdb_refresh_summaries(con) (also called by write_db_to_postgres()),
-- or with
--   REFRESH MATERIALIZED VIEW CONCURRENTLY ts_summary_availability;
--   REFRESH MATERIALIZED VIEW CONCURRENTLY ts_summary_attrvalue;
-- Run by the Docker image after the data loading (30_load_db.sh).
-- =============================================================================

CREATE MATERIALIZED VIEW IF NOT EXISTS ts_summary_availability AS
SELECT variable_id, p_id,
       extract(year FROM timestamptz)::int        AS year,
       (count(*) FILTER (WHERE value IS NOT NULL))::int AS n,
       count(*)::int                              AS n_rows,
       min(timestamptz)                           AS first_time,
       max(timestamptz)                           AS last_time
FROM ts
GROUP BY 1, 2, 3
WITH DATA;

CREATE UNIQUE INDEX IF NOT EXISTS ts_summary_availability_uix
    ON ts_summary_availability (variable_id, p_id, year);

COMMENT ON MATERIALIZED VIEW ts_summary_availability IS
    'Values of ts per variable, station and year (n: valid values). Refresh after loading data: stdb_refresh_summaries() in R.';

CREATE MATERIALIZED VIEW IF NOT EXISTS ts_summary_attrvalue AS
SELECT variable_id, attrvalue, count(*)::bigint AS n
FROM ts
WHERE attrvalue IS NOT NULL
GROUP BY 1, 2
WITH DATA;

CREATE UNIQUE INDEX IF NOT EXISTS ts_summary_attrvalue_uix
    ON ts_summary_attrvalue (variable_id, attrvalue);

COMMENT ON MATERIALIZED VIEW ts_summary_attrvalue IS
    'Rows of ts per variable and attrvalue. Refresh after loading data: stdb_refresh_summaries() in R.';
