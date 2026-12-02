NULL
## =============================================================================
## Backend PostgreSQL / PostGIS / TimescaleDB per spatiotemporal
##
## In tutte le funzioni del pacchetto l'argomento `x` (o `db`) puo' essere:
##   - un oggetto R (lista di tabelle, come data(db));
##   - una connessione DBI (DBIConnection) a un database PostgreSQL che usa
##     lo schema di inst/docker/initdb/20_schema.sql.
##
## Convenzioni tra i due backend:
##   - in R la chiave primaria si chiama "ID", in PostgreSQL "id": la
##     conversione e' automatica in lettura, scrittura e nei filtri;
##   - la geometria della tabella p si chiama "geometry" in R e "geom" in
##     PostgreSQL (EPSG:4326);
##   - i filtri (argomento vfilter e argomenti ...) sono tradotti in SQL con
##     dbplyr ed eseguiti dal database: in R arrivano solo le righe richieste.
## =============================================================================

#' Connect to a spatiotemporal PostgreSQL/PostGIS/TimescaleDB database
#'
#' Opens a DBI connection to a database built with the schema in
#' \code{inst/docker/initdb/20_schema.sql} (e.g. the Docker image in
#' \code{inst/docker}). The returned connection can be used as argument
#' \code{x} (or \code{db}) of all the functions of the package, in place of
#' the R object \code{\link{db}}.
#'
#' @param dbname,host,port,user,password connection parameters. Defaults are
#'   taken from the standard PostgreSQL environment variables
#'   (\code{PGDATABASE}, \code{PGHOST}, \code{PGPORT}, \code{PGUSER},
#'   \code{PGPASSWORD}); \code{password} can also be stored in \code{~/.pgpass}.
#' @param driver DBI driver package: \code{"RPostgres"} (default, if installed)
#'   or \code{"RPostgreSQL"}.
#' @param env_file optional path of the \code{.env} file used by
#'   \code{inst/docker/docker-compose.yml} (default: environment variable
#'   \code{STDB_ENV_FILE}). If given, \code{POSTGRES_DB}, \code{POSTGRES_USER},
#'   \code{POSTGRES_PASSWORD}, \code{STDB_BIND} and \code{STDB_PORT} are read
#'   from it and used for the arguments not explicitly passed to the function.
#'   See \code{\link{read_env_file}}.
#' @param ... further arguments passed to \code{\link[DBI]{dbConnect}}.
#'
#' @return a \code{DBIConnection} object. Close it with
#'   \code{DBI::dbDisconnect()}.
#'
#' @seealso \code{\link{is_db_connection}}, \code{\link{write_db_to_postgres}},
#'   \code{\link{read_db_from_postgres}}
#' @export
#'
#' @examples
#' \dontrun{
#' ## e.g. through an SSH tunnel to rendena103.cloud:
#' ##   ssh -N -L 5432:127.0.0.1:5432 ecor@rendena103.cloud
#' con <- stdb_connect(dbname = "spatiotemporal", user = "ecor")
#' ## or with the credentials of the docker-compose .env file:
#' con <- stdb_connect(env_file = "~/local/rpackages/jrc/spatiotemporal/inst/docker/.env")
#' variables <- get_variable(x = con)
#' prcp <- get_ts(x = con, p_id = 49, get_variable_args = list(name = "PRCP"))
#' DBI::dbDisconnect(con)
#' }
#'
stdb_connect <- function(dbname = Sys.getenv("PGDATABASE", "spatiotemporal"),
                         host = Sys.getenv("PGHOST", "localhost"),
                         port = as.integer(Sys.getenv("PGPORT", "5432")),
                         user = Sys.getenv("PGUSER", Sys.getenv("USER")),
                         password = Sys.getenv("PGPASSWORD", NA),
                         driver = c("RPostgres", "RPostgreSQL"),
                         env_file = Sys.getenv("STDB_ENV_FILE", NA), ...) {
  check_db_packages()
  if (!is.na(env_file) && nchar(env_file) > 0) {
    env <- read_env_file(env_file)
    if (missing(dbname) && !is.null(env$POSTGRES_DB)) dbname <- env$POSTGRES_DB
    if (missing(user) && !is.null(env$POSTGRES_USER)) user <- env$POSTGRES_USER
    if (missing(password) && !is.null(env$POSTGRES_PASSWORD)) password <- env$POSTGRES_PASSWORD
    if (missing(port) && !is.null(env$STDB_PORT)) port <- as.integer(env$STDB_PORT)
    if (missing(host) && !is.null(env$STDB_BIND)) {
      host <- env$STDB_BIND
      if (host %in% c("0.0.0.0", "")) host <- "127.0.0.1"
    }
  }
  driver <- driver[sapply(driver, requireNamespace, quietly = TRUE)]
  if (length(driver) == 0) {
    stop("Install one of the packages 'RPostgres' (recommended) or 'RPostgreSQL'.")
  }
  driver <- driver[1]
  args <- list(dbname = dbname, host = host, port = port, user = user, ...)
  if (!is.na(password) && nchar(password) > 0) args$password <- password
  if (driver == "RPostgres") {
    args <- c(list(drv = RPostgres::Postgres()), args)
    if (is.null(args$timezone)) args$timezone <- "UTC"
  } else {
    args <- c(list(drv = RPostgreSQL::PostgreSQL()), args)
  }
  con <- do.call(DBI::dbConnect, args)
  DBI::dbExecute(con, "SET TIME ZONE 'UTC'")
  con
}

