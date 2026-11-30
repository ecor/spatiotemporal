## =============================================================================
## all_spatiotemporal_examples.R
##
## Tutti gli esempi delle funzioni del pacchetto spatiotemporal (sezioni
## @examples della documentazione) raccolti in un unico script.
##
## Lo stesso codice gira su entrambi i backend:
##   - "r"        : oggetto R data(db) incluso nel pacchetto (default)
##   - "postgres" : database PostgreSQL/PostGIS/TimescaleDB del container
##                  Docker (inst/docker), con lo stesso schema
##
## Uso:
##   Rscript all_spatiotemporal_examples.R                 # backend R
##   STDB_BACKEND=postgres Rscript all_spatiotemporal_examples.R
##
## Con il backend "postgres" la connessione usa le variabili d'ambiente
## standard di PostgreSQL (PGHOST, PGPORT, PGDATABASE, PGUSER, PGPASSWORD) o
## ~/.pgpass. Dal proprio computer, prima aprire un tunnel SSH:
##   ssh -N -L 5432:127.0.0.1:5432 ecor@rendena103.cloud
##
## Gli esempi che SCRIVONO nel database (put_in_table, write_db_to_postgres)
## con il backend "postgres" sono eseguiti solo se STDB_RUN_WRITE_EXAMPLES=true:
## da usare solo su un database di prova, non su quello di produzione.
## =============================================================================

library(spatiotemporal)   # carica anche sf e data.table

backend <- tolower(Sys.getenv("STDB_BACKEND", "r"))
run_write_examples <- tolower(Sys.getenv("STDB_RUN_WRITE_EXAMPLES", "false")) == "true"

has <- function(pkg) requireNamespace(pkg, quietly = TRUE)

data(db)

if (backend == "postgres") {
  x <- stdb_connect()

  ## write_db_to_postgres(): se il database e' VUOTO (nessuna tabella ts) e
  ## STDB_RUN_WRITE_EXAMPLES=true, ci copia data(db) creando anche lo schema
  ## (TimescaleDB se disponibile). Richiede qualche minuto (~7.6 M righe).
  ts_exists <- nrow(DBI::dbGetQuery(x,
    "SELECT 1 FROM information_schema.tables
     WHERE table_schema = current_schema() AND table_name = 'ts'")) > 0
  if (!ts_exists) {
    if (!run_write_examples) stop("Database vuoto: impostare STDB_RUN_WRITE_EXAMPLES=true per caricarvi data(db)")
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
## Tabelle anagrafiche: get_operators(), get_projects(), get_providers(),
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
## get_p(): stazioni / punti di misura
## -----------------------------------------------------------------------------
p <- get_p(x = x)

if (has("terra") && has("leaflet")) {
  library(terra)
  library(leaflet)
  plet(vect(p), cex = 10)
}

### in un'area (buffer di 250 km attorno alla stazione 49)
px <- p[49, ] |> st_buffer(dist = 250 * 1000)
p1 <- get_p(x = x, p = px)
if (has("terra") && has("leaflet")) plet(vect(p1), cex = 10)

### in un punto
px <- p[49, ]
p1 <- get_p(x = x, p = px)
if (has("terra") && has("leaflet")) plet(vect(p1), cex = 10)

### in un rettangolo (SpatRaster usato come estensione)
if (has("terra")) {
  north <- -2.25
  south <- -8.85
  west  <- 29.45
  east  <- 32.15
  pee <- terra::rast(xmin = west, xmax = east, ymin = south, ymax = north, crs = "EPSG:4326")
  p2 <- get_p(x = x, p = pee)
}


## -----------------------------------------------------------------------------
## get_ts(): serie temporali
## -----------------------------------------------------------------------------
p  <- get_p(x = x)
px <- p[49, ] |> st_buffer(dist = 250 * 1000)
out <- get_ts(x = x, get_p_args = list(p = px),
              get_variable_args = list(name = c("MIN", "MAX", "PRCP")))

## precipitazione in un sito
px <- p[49, ] |> st_buffer(dist = 1)
prcp <- get_ts(x = x, get_p_args = list(p = px),
               get_variable_args = list(name = c("PRCP")),
               regular_timestamptz = TRUE)

## con identificativi diretti
prcp49 <- get_ts(x = x, p_id = 49, get_variable_args = list(name = "PRCP"))

## aggregazione con summarize: qualita' dei dati dopo il 1981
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
## get_schema(): schema del database (anche esempio di help(db))
## -----------------------------------------------------------------------------
schema <- get_schema(x)
cat(schema, "\n")

if (has("nomnoml")) {
  library(nomnoml)
  nomnoml(schema, svg = TRUE)
}


## -----------------------------------------------------------------------------
## put_in_table(): inserimento di nuove righe
## (con il backend "postgres" solo se STDB_RUN_WRITE_EXAMPLES=true)
## -----------------------------------------------------------------------------
if (!is_db_connection(x) || run_write_examples) {

  table_name <- "provider"
  new_providers <- data.table(name = c("asdf", "qwerty"))
  x <- put_in_table(new_providers, db = x, table_name = table_name)
  if (is_db_connection(x)) print(attr(x, "inserted_id"))   # id assegnati dal database

  table_name <- "variable"
  new_variable_name <- "rainfall"
  new_variables <- data.table(name = new_variable_name, provider_name = "asdf")
  x <- put_in_table(new_variables, db = x, table_name = table_name)

  get_variable(x = x, name = "rainfall")
} else {
  message("put_in_table(): esempi di scrittura saltati (STDB_RUN_WRITE_EXAMPLES != true)")
}


## -----------------------------------------------------------------------------
## Solo backend "postgres": lettura del database in un oggetto R
## (write_db_to_postgres() e' all'inizio dello script)
## -----------------------------------------------------------------------------
if (is_db_connection(x)) {

  ## lettura completa del database in un oggetto R con la struttura di db
  ## (attenzione: la tabella ts puo' essere molto grande)
  db_small <- read_db_from_postgres(x, tables = c("provider", "variable", "p"))
  str(db_small, max.level = 1)

  DBI::dbDisconnect(x)
}
