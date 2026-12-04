## =============================================================================
## create_www_user.R
##
## Creates (or updates) the PostgreSQL role "www": login, READ ONLY access to
## all the tables, views and materialized views of the spatiotemporal
## database, for the public HoloViz app.
## Run it as the owner of the database (POSTGRES_USER of inst/docker/.env,
## e.g. ecor). User name and password are read from inst/docker/.env.www
## (see env.www.example), so no password is written in this script.
## It can be run again safely (it also updates the password).
##
## Usage: Rscript inst/holoviz-bd/deploy/create_www_user.R
## =============================================================================
library(spatiotemporal)

owner_env <- Sys.getenv("STDB_ENV_FILE", "~/local/rpackages/jrc/spatiotemporal/inst/docker/.env")
www_env   <- Sys.getenv("STDB_WWW_ENV_FILE", "~/local/rpackages/jrc/spatiotemporal/inst/docker/.env.www")
www <- read_env_file(www_env)
www_user     <- www$POSTGRES_USER
www_password <- www$POSTGRES_PASSWORD
if (is.null(www_user) || is.null(www_password) || www_password %in% c("", "change-me")) {
  stop("Set POSTGRES_USER and POSTGRES_PASSWORD in ", www_env)
}

con <- stdb_connect(env_file = owner_env)
dbname <- DBI::dbGetQuery(con, "SELECT current_database() AS d")$d
owner  <- DBI::dbGetQuery(con, "SELECT current_user AS u")$u
qu <- as.character(DBI::dbQuoteIdentifier(con, www_user))
qp <- as.character(DBI::dbQuoteString(con, www_password))
qd <- as.character(DBI::dbQuoteIdentifier(con, dbname))
qo <- as.character(DBI::dbQuoteIdentifier(con, owner))

exists <- nrow(DBI::dbGetQuery(con, sprintf(
  "SELECT 1 FROM pg_roles WHERE rolname = %s", DBI::dbQuoteString(con, www_user)))) > 0

sql <- c(
  ## role: login only, no superuser / createdb / createrole
  if (exists) sprintf("ALTER ROLE %s WITH LOGIN PASSWORD %s", qu, qp)
  else        sprintf("CREATE ROLE %s WITH LOGIN PASSWORD %s NOSUPERUSER NOCREATEDB NOCREATEROLE", qu, qp),
  ## protections for a public app: read-only transactions, max query time, max connections
  sprintf("ALTER ROLE %s SET default_transaction_read_only = on", qu),
  sprintf("ALTER ROLE %s SET statement_timeout = '120s'", qu),
  sprintf("ALTER ROLE %s CONNECTION LIMIT 30", qu),
  ## read access
  sprintf("GRANT CONNECT ON DATABASE %s TO %s", qd, qu),
  sprintf("GRANT USAGE ON SCHEMA public TO %s", qu),
  sprintf("REVOKE CREATE ON SCHEMA public FROM %s", qu),
  ## tables, views and materialized views that exist now
  ## (TimescaleDB passes the grant on ts to its chunks)
  sprintf("GRANT SELECT ON ALL TABLES IN SCHEMA public TO %s", qu),
  ## ... and those that the owner will create in the future
  sprintf("ALTER DEFAULT PRIVILEGES FOR ROLE %s IN SCHEMA public GRANT SELECT ON TABLES TO %s", qo, qu)
)
for (s in sql) DBI::dbExecute(con, s)
DBI::dbDisconnect(con)
message("Role ", www_user, if (exists) " updated" else " created")

## ---- check: connection as www, reading works, writing is refused
con_www <- stdb_connect(env_file = www_env)
print(DBI::dbGetQuery(con_www, "SELECT current_user, count(*) AS stations FROM p"))
print(DBI::dbGetQuery(con_www, "SELECT sum(n_rows) AS ts_rows FROM ts_summary_availability"))
print(head(get_ts(x = con_www, p_id = 49, get_variable_args = list(name = "PRCP")), 3))
write_test <- tryCatch({
  DBI::dbExecute(con_www, "INSERT INTO provider (name) VALUES ('www_write_test')")
  "WRITE ALLOWED (something is wrong!)"
}, error = function(e) paste("write refused, OK:", conditionMessage(e)),
   warning = function(w) paste("write refused, OK:", conditionMessage(w)))
message(write_test)
DBI::dbDisconnect(con_www)
