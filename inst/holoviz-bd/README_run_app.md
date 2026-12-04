# Running the PostgreSQL explorer from RStudio Server (`run_app.R`)

`run_app.R` provides a few R functions to start, open and stop the
HoloViz/Panel PostgreSQL explorer (`app.py`) directly from an **RStudio
Server** session.

The app is reached through the **RStudio Server proxy** (port 8787), so:

- no extra port has to be opened in the server firewall or in the hosting
  provider's firewall;
- no root / `sudo` access is needed;
- only users logged into RStudio Server can see the app.

The functions work like those of `inst/holoviz/run_app.R`, but they have
`_db_` in their names and use port 5007 by default: both explorers can be
sourced and run at the same time.

## Requirements

- Python with the packages in `requirements.txt` (`panel`, `holoviews`,
  `hvplot`, `pandas`, `psycopg`, …):

  ```bash
  cd inst/holoviz-bd
  pip install -r requirements.txt
  ```

- R packages `rstudioapi` (to build the proxy URL) and, optionally,
  `reticulate` (to find the Python interpreter automatically).
- The Docker database of `inst/docker` running, and its `.env` file.

## Quick start

In the RStudio console on the server:

```r
source("~/local/rpackages/jrc/spatiotemporal/inst/holoviz-bd/run_app.R")

start_spatiotemporal_db_app()   # starts Panel and opens the app in the browser
spatiotemporal_db_app_log()     # shows the last lines of the Panel log
stop_spatiotemporal_db_app()    # stops the app
```

`start_spatiotemporal_db_app()` prints and opens a URL such as

```
http://rendena103.cloud:8787/p/xxxxxxxx/app-spatiotemporal-db
```

## Functions

### `start_spatiotemporal_db_app()`

Starts the Panel server in the background and opens the app.

```r
start_spatiotemporal_db_app(
  env_file = Sys.getenv("STDB_ENV_FILE", ".../inst/docker/.env"),
  port     = 5007,
  app      = "app-spatiotemporal-db",
  python   = NULL,
  open     = TRUE,
  restart  = TRUE,
  timeout  = 120
)
```

| Argument   | Description |
|------------|-------------|
| `env_file` | `.env` file with the database credentials (`POSTGRES_DB`, `POSTGRES_USER`, `POSTGRES_PASSWORD`, `STDB_BIND`, `STDB_PORT`). Default: `STDB_ENV_FILE`, then `inst/docker/.env`. Use `""` to rely only on the `PG*` environment variables or `~/.pgpass`. |
| `port`     | Local port used by Panel on the server (not exposed to the outside). |
| `app`      | App name, i.e. the last part of the URL. A symbolic link `<app>.py -> app.py` is created if missing. |
| `python`   | Python interpreter with Panel installed. If `NULL`: `panel` on the `PATH`, then the Python found by `reticulate`, then `python3`. |
| `open`     | If `TRUE`, opens the URL with `browseURL()`. |
| `restart`  | If `TRUE` and the port is already in use, the running instance is stopped first; if `FALSE`, an error is raised. |
| `timeout`  | Seconds to wait for the Panel server to answer. |

Returns the URL (invisibly).

### `stop_spatiotemporal_db_app(port = 5007)`

Stops the Panel server listening on `port` (SIGTERM, then SIGKILL if needed).
Returns `TRUE` if the port is free afterwards.

### `spatiotemporal_db_app_log(port = 5007, n = 30)`

Prints the last `n` lines of the Panel log, stored in
`~/.cache/spatiotemporal_db_panel_<port>.log`.

### `spatiotemporal_db_app_url(port = 5007, app = "app-spatiotemporal-db")`

Returns the RStudio proxy URL of the app without starting anything (or the
`localhost` URL when called outside RStudio).

## Examples

```r
# explicit .env file
start_spatiotemporal_db_app(env_file = "~/local/rpackages/jrc/spatiotemporal/inst/docker/.env")

# both explorers at the same time
source("~/local/rpackages/jrc/spatiotemporal/inst/holoviz/run_app.R")
start_spatiotemporal_app()       # files, port 5006
start_spatiotemporal_db_app()    # PostgreSQL, port 5007

# explicit Python interpreter (e.g. a virtualenv not visible to RStudio)
start_spatiotemporal_db_app(python = "~/.virtualenvs/r-reticulate/bin/python")
```

## Troubleshooting

| Symptom | Cause / fix |
|---------|-------------|
| `Panel did not answer within 120 s` | Look at `spatiotemporal_db_app_log()`. Usually Python/Panel or `psycopg` not found (use `python = ...`), a wrong `.env` path, or the database not reachable. |
| `connection ... failed: fe_sendauth: no password supplied` | No password in the `.env` file / `PGPASSWORD` / `~/.pgpass`. |
| `connection to server at "127.0.0.1", port ... failed` | The Docker database is not running (`docker ps`) or `STDB_PORT` is not the published port. |
| `tables ['p', 'ts', 'variable'] not found` | The database is empty: load `data(db)` with `write_db_to_postgres()` or start the Docker image with its data. |
| New data not shown | Stations and availability are cached and read from the summary views: press **Reload from database** in the sidebar (it refreshes the views), then reload the page. |
| The app takes minutes to open | The summary views are missing (warning in the log): create them once with `stdb_refresh_summaries(con)` in R or `python stdb_pg.py --env ../docker/.env --refresh`. |
| Page loads but plots stay empty | The websocket origin was refused (see the log). Open the app with the URL returned by the function. |
| Blank basemap | Tiles are downloaded by the browser and may be blocked by the local network: choose another basemap or use `STDB_TILES` (see `inst/holoviz/README.md`). |
