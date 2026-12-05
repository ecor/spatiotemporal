# HoloViz explorer for the `spatiotemporal` PostgreSQL database

A [Panel](https://panel.holoviz.org) / HoloViews / hvPlot web app to browse a
`spatiotemporal` database stored in **PostgreSQL / PostGIS / TimescaleDB**
(the Docker database of [`inst/docker`](../docker)).

It is the database version of the file-based explorer in
[`inst/holoviz`](../holoviz): same tabs and widgets, but the data are read
from PostgreSQL instead of `.rda` / `.rds` / Parquet files.

![screenshot](screenshot.png)

Tabs:

| Tab | What it shows |
|---|---|
| **Map & series** | stations on a selectable basemap, coloured by number of years with data for the chosen variable; click (toggle) or box-select stations; daily / monthly / yearly series, with a range selector under the plot (as `dygraphs::dyRangeSelector`): drag the square in the middle of the box to scroll the time axis, the side squares to change the period |
| **Compare variables** | the chosen variable plus others (e.g. PRCP + MAX + MIN) for the same stations, shared time axis |
| **Availability** | heat-map station × year of valid days (all stations of the selected providers, or only the selected ones) |
| **Climatology** | mean annual cycle per station + box-plots of monthly values |
| **Attributes** | `attrvalue` counts per station and per year (e.g. GSOD PRCP flags A–I) |
| **Table** | the current selection in long format, with header filters; CSV download in the sidebar |
| **Schema** | tables, columns, PostgreSQL types, row counts and foreign keys, read from `information_schema` |

Aggregation: `PRCP`, any variable whose name contains *prec*/*rain*, and the `I_*`
indicators are **summed**, all others **averaged**. A period is set to `NA` when its
fraction of valid days is below the *Min. valid days* slider (default 0.8).

## How the data are read

| What | When | How |
|---|---|---|
| stations (`p`), `variable`, `provider`, `attribute`, `action`, ... | at start | whole tables (small); `p` geometry → `lon`/`lat` (EPSG:4326) |
| availability (valid days per variable × station × year), period, number of values | at start | from the summary view `ts_summary_availability` |
| time series | on demand | `SELECT ... FROM ts WHERE variable_id = ANY(...) AND p_id = ANY(...) AND timestamptz BETWEEN ...` for the selected stations, variables and period only |
| attribute values of a variable | on demand, cached | from the summary view `ts_summary_attrvalue` |
| rows per table (Schema tab) | once, cached | small tables: exact; `ts`: from `ts_summary_availability` |

So the app starts in a few seconds and uses little memory, even with
hundreds of millions of rows in `ts`. What is read at start is cached and
shared by all the browser sessions.

## Summary views

The two materialized views `ts_summary_availability` and
`ts_summary_attrvalue` (defined in `inst/docker/initdb/40_summaries.sql`) are
computed once by the database, so that the app does not scan the whole `ts`
table at each start. Without them the app still works, but it computes the
availability on `ts`, which takes minutes with many rows (a warning is
printed in the log).

The views are **not updated automatically**. After loading new data:

- from R: `stdb_refresh_summaries(con)` (creates the views if missing;
  `write_db_to_postgres()` and the vignette `spatiotemporal-db-ssod-postgres`
  call it at the end);
- from the shell: `python stdb_pg.py --env ../docker/.env --refresh`;
- from the app: **Reload from database** in the sidebar refreshes the views,
  then reload the page (F5).

The Docker image creates them at the first start, after loading the data.

## Connection

Credentials are taken, in order of priority, from:

1. the `.env` file of `inst/docker` (`POSTGRES_DB`, `POSTGRES_USER`,
   `POSTGRES_PASSWORD`, `STDB_BIND`, `STDB_PORT`): argument `--env`, or the
   environment variable `STDB_ENV_FILE`, or `inst/docker/.env` if it exists;
2. the standard PostgreSQL variables `PGHOST`, `PGPORT`, `PGDATABASE`,
   `PGUSER`, `PGPASSWORD`, or `~/.pgpass`.

This is the same `.env` file read by `stdb_connect(env_file = ...)` in R.

## Install & run

```bash
cd inst/holoviz-bd
pip install -r requirements.txt

# test the connection
python stdb_pg.py --env ../docker/.env

# start the app
panel serve app.py --show --args --env ../docker/.env
STDB_ENV_FILE=../docker/.env panel serve app.py --show
```

The database port is open only on the server (`STDB_BIND=127.0.0.1`). To run
the app on your own computer, open an SSH tunnel first and use a `.env` (or
`PG*` variables) pointing to `127.0.0.1` and the tunnel port:

```bash
ssh -N -L 55432:127.0.0.1:55432 ecor@rendena103.cloud
```

## Start from RStudio Server (no open ports needed)

```r
source("~/local/rpackages/jrc/spatiotemporal/inst/holoviz-bd/run_app.R")
start_spatiotemporal_db_app()     # starts Panel and opens it via the RStudio proxy (:8787/p/...)
spatiotemporal_db_app_log()       # last lines of the Panel log (~/.cache/spatiotemporal_db_panel_5007.log)
stop_spatiotemporal_db_app()
```

The functions have `_db_` in their names and use port **5007**, so the
file-based explorer (`inst/holoviz/run_app.R`, port 5006) can run at the same
time. See [`README_run_app.md`](README_run_app.md) for all options and
troubleshooting.

## Public deployment

To publish the explorer on the web (no RStudio login, read-only database
user, nginx + HTTPS), see [`deploy/README.md`](deploy/README.md).

## Files

- `stdb_pg.py` – Python access layer to PostgreSQL: `connect()` and a
  `SpatioTemporalPG` object with the same interface as
  `inst/holoviz/stdb.py` (`p`, `variable`, `availability`, `get_p()`,
  `get_ts()`, `schema()`), with the time series queried on demand.
- `app.py` – the Panel app (adapted from `inst/holoviz/app.py`).
- `run_app.R` – start/stop the app from RStudio Server and open it through the RStudio proxy.
- `requirements.txt` – Python packages (`psycopg` is the PostgreSQL driver).
- `deploy/` – public deployment: `run_public.sh`, systemd unit, nginx site.

```python
import stdb_pg
db = stdb_pg.connect(env_file="../docker/.env")
prcp = db.get_ts(p_id=[49], variable_id=[11], start="1990-01-01")
```

Basemaps, `STDB_TILES`, `STDB_DYNAMIC` and `--allow-websocket-origin` work as in
[`inst/holoviz`](../holoviz/README.md).
