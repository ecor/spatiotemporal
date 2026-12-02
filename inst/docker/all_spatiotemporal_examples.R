## =============================================================================
## all_spatiotemporal_examples.R
##
## All the examples of the functions of the spatiotemporal package
## (@examples sections of the documentation) collected in a single script.
##
## The same code runs on both backends:
##   - "r"        : R object data(db) shipped with the package (default)
##   - "postgres" : PostgreSQL/PostGIS/TimescaleDB database of the Docker
##                  container (inst/docker), with the same schema
##
## Usage:
##   Rscript all_spatiotemporal_examples.R                 # R backend
##   STDB_BACKEND=postgres Rscript all_spatiotemporal_examples.R
##
## With the "postgres" backend the connection uses the standard PostgreSQL
## environment variables (PGHOST, PGPORT, PGDATABASE, PGUSER, PGPASSWORD) or
## ~/.pgpass, or the credentials in the .env file of docker-compose, if
## STDB_ENV_FILE is set to its path, e.g.
##   STDB_BACKEND=postgres STDB_ENV_FILE=inst/docker/.env Rscript all_spatiotemporal_examples.R
## From your own computer, first open an SSH tunnel:
##   ssh -N -L 5432:127.0.0.1:5432 ecor@rendena103.cloud
##
## The examples that WRITE to the database (put_in_table, write_db_to_postgres)
## are run with the "postgres" backend only if STDB_RUN_WRITE_EXAMPLES=true:
## use this only on a test database, never on the production one.
## =============================================================================

library(spatiotemporal)   # also loads sf and data.table

backend <- tolower(Sys.getenv("STDB_BACKEND", "r"))
backend <- "postgres"
run_write_examples <- tolower(Sys.getenv("STDB_RUN_WRITE_EXAMPLES", "false")) == "true"

has <- function(pkg) requireNamespace(pkg, quietly = TRUE)

data(db)

if (backend == "postgres") {

  x <- stdb_connect(env_file="/home/ecor/local/rpackages/jrc/spatiotemporal/inst/docker/.env")   # reads STDB_ENV_FILE (.env of docker-compose) if set


  ## write_db_to_postgres(): if the database is EMPTY (no ts table) and
  ## STDB_RUN_WRITE_EXAMPLES=true, data(db) is copied into it, creating the
  ## schema as well (TimescaleDB if available). It takes a few minutes (~7.6 M rows).
  ts_exists <- nrow(DBI::dbGetQuery(x,
                                    "SELECT 1 FROM information_schema.tables
     WHERE table_schema = current_schema() AND table_name = 'ts'")) > 0
  if (!ts_exists) {
    if (!run_write_examples) stop("Empty database: set STDB_RUN_WRITE_EXAMPLES=true to load data(db) into it")
    write_db_to_postgres(db, x)
  }
} else {
  x <- db
}
message("Backend: ", backend, " (is_db_connection(x) = ", is_db_connection(x), ")")


## -----------------------------------------------------------------------------
## is_db_connection()
## -----------------------------------------------------------------------------
is_db_connection(db)
is_db_connection(x)


## -----------------------------------------------------------------------------
## Registry tables: get_operators(), get_projects(), get_providers(),
## get_action(), get_attribute(), get_variable()
## -----------------------------------------------------------------------------
operators <- get_operators(x = x)
projects  <- get_projects(x = x)
providers <- get_providers(x = x)
actions   <- get_action(x = x)

attributes      <- get_attribute(x = x)
attributes_prcp <- get_attribute(x = x, name = "PRCP_ATTRIBUTES")

variables <- get_variable(x = x)
variables <- get_variable(x = x, name = "PRCP")


## -----------------------------------------------------------------------------
## get_table()
## -----------------------------------------------------------------------------
table  <- get_table(x = x)
table  <- get_table(x = x, table_name = "ts", vfilter = "p_id==4")
table2 <- get_table(x = x, table_name = "ts", p_id = 4)
table4 <- get_table(x = x, table_name = "ts", p_id = c(3, 4, 21))


## -----------------------------------------------------------------------------
## get_p(): stations / measurement points
## -----------------------------------------------------------------------------
p <- get_p(x = x)

if (has("terra") && has("leaflet")) {
  library(terra)
  library(leaflet)
  plet(vect(p), cex = 10)
}

### within an area (250 km buffer around station 49)
px <- p[49, ] |> st_buffer(dist = 250 * 1000)
p1 <- get_p(x = x, p = px)
if (has("terra") && has("leaflet")) plet(vect(p1), cex = 10)

### at a point
px <- p[49, ]
p1 <- get_p(x = x, p = px)
if (has("terra") && has("leaflet")) plet(vect(p1), cex = 10)

### within a rectangle (SpatRaster used as extent)
if (has("terra")) {
  north <- -2.25
  south <- -8.85
  west  <- 29.45
  east  <- 32.15
  pee <- terra::rast(xmin = west, xmax = east, ymin = south, ymax = north, crs = "EPSG:4326")
  p2 <- get_p(x = x, p = pee)
}


## -----------------------------------------------------------------------------
## get_ts(): time series
## -----------------------------------------------------------------------------
p  <- get_p(x = x)
px <- p[49, ] |> st_buffer(dist = 250 * 1000)
outx <- get_ts(x = x, get_p_args = list(p = px),
              get_variable_args = list(name = c("MIN", "MAX", "PRCP"))) |> arrange(ID)
data(db)
#p  <- get_p(x = x)
#px <- p[49, ] |> st_buffer(dist = 250 * 1000)
outdb <- get_ts(x = db, get_p_args = list(p = px),
               get_variable_args = list(name = c("MIN", "MAX", "PRCP")))

cc <- identical(names(outx),names(outdb))
if (!cc) stop("db nd x mismatch!")
vi <- list()
for (it in names(outx)) {
  
  print(it)
  vi[[it]] <- identical(outx[,..it],outdb[,..it])
  
}

###
cast_like <- function(x, template) {
  x <- copy(as.data.table(x))                # do not modify the original by reference
  for (col in intersect(names(x), names(template))) {
    ref <- template[[col]]
    cls <- class(ref)[1]
    v   <- x[[col]]
    if (identical(class(v), class(ref))) next  # already the same type
    newv <- switch(cls,
                   integer64 = bit64::as.integer64(v),
                   integer   = as.integer(v),
                   numeric   = as.numeric(v),
                   character = as.character(v),
                   logical   = as.logical(v),
                   factor    = factor(v, levels = levels(ref)),
                   Date      = as.Date(v),
                   POSIXct   = as.POSIXct(v, tz = attr(ref, "tzone")),  # keep the template time zone
                   methods::as(v, cls)                    # any other class
    )
    set(x, j = col, value = newv)            # in-place column replacement
  }
  x
}

outdb2 <- cast_like(outdb, outx)

## check
sapply(outdb2, function(v) class(v)[1])
sapply(outx,   function(v) class(v)[1])
all.equal(outdb2, outx, check.attributes = FALSE)

###

## precipitation at one site
px <- p[49, ] |> st_buffer(dist = 1)
prcp <- get_ts(x = x, get_p_args = list(p = px),
               get_variable_args = list(name = c("PRCP")),
               regular_timestamptz = TRUE)

## with direct identifiers
prcp49 <- get_ts(x = x, p_id = 49, get_variable_args = list(name = "PRCP"))

## aggregation through summarize: data quality after 1981
if (has("ggplot2")) {
  library(dplyr)
  library(ggplot2)
  
  ddata <- prcp |> filter(timestamptz > as.POSIXct("1980-12-31")) |>
    group_by(attrvalue) |> summarize(nvalues = length(value)) |> ungroup()
  
  ccols <- list(
    A = "#a50026", # A = 1 report of 6-hour precipitation amount;
    B = "#d73027", # B = Summation of 2 reports of 6-hour precipitation amount;
    E = "#f46d43", # E = 1 report of 12-hour precipitation amount;
    D = "green",   # D = Summation of 4 reports of 6-hour precipitation amount;
    H = "#fdae61",
    # H = Station reported 0 as the amount for the day (e.g. from 6 hour reports),
    # but also reported at least one occurrence of precipitation in hourly observations
    # this could indicate a trace occurred, but should be considered as incomplete data for the day;
    I = "#fee08b",
    # I = Station did not report any precipitation data for the day and did not report
    # any occurrences of precipitation in its hourly observations - it's still possible
    # that precipitation occurred but was not reported;
    C = "#d9ef8b", # C = Summation of 3 reports of 6-hour precipitation amount;
    F = "#a6d96a", # F = Summation of 2 reports of 12-hour precipitation amount;
    G = "#66bd63"  # G = 1 report of 24-hour precipitation amount;
  ) |> unlist()
  
  title <- sprintf("Precipitation Atrributes since %s", px$name2[1])
  
  gg <- ggplot(ddata, aes(x = "", y = nvalues, fill = attrvalue)) +
    geom_bar(width = 1, stat = "identity") +
    coord_polar("y", start = 0) +
    scale_fill_manual(values = ccols) +
    theme_void() +
    labs(title = title)
  
  print(gg)
}


## -----------------------------------------------------------------------------
## get_schema(): database schema (also the example of help(db))
## -----------------------------------------------------------------------------
schema <- get_schema(x)
cat(schema, "\n")

if (has("nomnoml")) {
  library(nomnoml)
  nomnoml(schema, svg = TRUE)
}


## -----------------------------------------------------------------------------
## put_in_table(): insertion of new rows
## (with the "postgres" backend only if STDB_RUN_WRITE_EXAMPLES=true)
## -----------------------------------------------------------------------------
if (!is_db_connection(x) || run_write_examples) {
  
  table_name <- "provider"
  new_providers <- data.table(name = c("asdf", "qwerty"))
  x <- put_in_table(new_providers, db = x, table_name = table_name)
  if (is_db_connection(x)) print(attr(x, "inserted_id"))   # ids assigned by the database

  table_name <- "variable"
  new_variable_name <- "rainfall"
  new_variables <- data.table(name = new_variable_name, provider_name = "asdf")
  x <- put_in_table(new_variables, db = x, table_name = table_name)
  
  get_variable(x = x, name = "rainfall")
} else {
  message("put_in_table(): write examples skipped (STDB_RUN_WRITE_EXAMPLES != true)")
}


## -----------------------------------------------------------------------------
## "postgres" backend only: reading the database into an R object
## (write_db_to_postgres() is at the beginning of the script)
## -----------------------------------------------------------------------------
disconnect <- TRUE
if (is_db_connection(x) & disconnect) {

  ## reading the database into an R object with the structure of db
  ## (warning: the ts table can be very large)
  db_small <- read_db_from_postgres(x, tables = c("provider", "variable", "p"))
  str(db_small, max.level = 1)
  
  DBI::dbDisconnect(x)
}
