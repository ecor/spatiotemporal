# spatiotemporal 0.0.4 (branch spatiotemporaldb)

* The database `x`/`db` can now be either an R object (like `data(db)`) or a
  DBI connection to a PostgreSQL/PostGIS/TimescaleDB database with the schema
  of `inst/docker/initdb/20_schema.sql`.
* `get_table()`, `get_p()`, `get_ts()`, `get_variable()`, `get_attribute()`,
  `get_action()`, `get_providers()`, `get_projects()`, `get_operators()`:
  filters (`vfilter` and `...`) are executed by the database through `dbplyr`;
  spatial selections in `get_p()` use PostGIS `ST_Intersects`.
* `put_in_table()` inserts rows into the database (foreign keys resolved from
  `<table>_<field>` columns, e.g. `provider_name`); new ids in
  `attr(, "inserted_id")`.
* `get_schema()` works on a database connection.
* New functions: `stdb_connect()`, `is_db_connection()`, `stdb_create_schema()`,
  `write_db_to_postgres()`, `read_db_from_postgres()`.
* `inst/docker/all_spatiotemporal_examples.R`: all the examples of the package
  in one script, runnable on the R object or on the database (`STDB_BACKEND`).
* `stdb_connect(env_file = )` and `read_env_file()`: credentials read from the
  `.env` file of docker-compose (also through the `STDB_ENV_FILE` variable).
* `bigint` columns (e.g. `ts.id`) are returned as R integers (as in `data(db)`)
  instead of `integer64`.
* `put_in_table(..., on_conflict = "nothing")` on a database skips rows that
  are already present (`INSERT ... ON CONFLICT DO NOTHING`); NA values are
  allowed in nullable foreign keys (e.g. `ts.attribute_id`); lookup values not
  found (e.g. a wrong `provider_name`) and failed INSERTs now raise an error.
* New vignette `spatiotemporal-db-ssod-postgres`: loading SSOD stations into
  the PostgreSQL database (run only with `STDB_ENV_FILE` and
  `STDB_VIGNETTE_WRITE=true`).
* `inst/holoviz-bd`: HoloViz (Panel) explorer that reads the stations and the
  time series from the PostgreSQL database (credentials from the `.env` file),
  with `run_app.R` to start it from RStudio Server.
* `stdb_refresh_summaries()`: materialized views `ts_summary_availability` and
  `ts_summary_attrvalue` (`inst/docker/initdb/40_summaries.sql`), used by the
  HoloViz app to start in seconds with hundreds of millions of rows; called by
  `write_db_to_postgres()` and by the SSOD vignette.
* `inst/holoviz-bd/deploy`: public deployment of the explorer (app option
  `--public`, read-only database user, nginx + HTTPS, systemd unit).
* New tests in `tests/testthat` (run only if `STDB_TEST_DBNAME` is set).
* `DBI`, `dbplyr`, `RPostgres`/`RPostgreSQL` added to Suggests.
