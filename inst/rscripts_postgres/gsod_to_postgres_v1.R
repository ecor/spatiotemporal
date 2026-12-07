## =============================================================================
## gsod_to_postgres_v1.R
##
## Loads the GSOD (NCEI Global Surface Summary of the Day, through the GSODR
## package) weather stations of the African countries into the spatiotemporal
## PostgreSQL / PostGIS / TimescaleDB database (Docker database of inst/docker).
##
## It extends the vignette db_schema.Rmd (GSOD, Morocco 2015-2024, R object
## `db`) to many countries and to the PostgreSQL backend, with the same
## organisation as ssod_to_postgres_v1.R (SSOD Africa):
##   * the yearly GSOD archive (all stations of the world, one tar.gz per year)
##     is downloaded ONCE and only the files of the selected countries are
##     extracted into a local cache; GSODR::reformat_GSOD() converts them
##     (metric units, NA for missing values, EA/ES/RH), exactly as get_GSOD();
##   * each country is processed one YEAR at a time, so memory stays bounded;
##   * the GSOD stations already in the database (e.g. those of the Lake
##     Tanganyika region, or Morocco) are recognised by their code
##     "GSOD_<STNID>" and are NOT duplicated; for each station, the years that
##     already have values in ts are skipped, and ts rows already present are
##     ignored (ON CONFLICT DO NOTHING): the script can be stopped and run
##     again, it continues where it was;
##   * an error in one country is logged and the script goes on with the next.
##
## NOTES ON THE DATA
##   * GSOD starts in 1929: years before have no archive and are skipped. In
##     Africa most series start in the 1950s-1970s.
##   * PRCP: the flag PRCP_ATTRIBUTES is kept in ts$attrvalue. Flag "I" means
##     that the station did not report any precipitation for the day: the
##     value 0 is NOT a measured zero. Exclude these rows in the analyses, e.g.
##       SELECT * FROM v_ts WHERE variable = 'PRCP' AND attrvalue IS DISTINCT FROM 'I'
##   * GSOD and SSOD of the same station are different stations in the table p
##     (providers "gsod" and "ssod", codes GSOD_<USAF-WBAN> / SSOD_<id>), but
##     they share the GSOD variables, so that they can be compared.
##
## Usage:
##   source("gsod_to_postgres_v1.R")
##   STDB_ENV_FILE=~/.../inst/docker/.env nohup Rscript gsod_to_postgres_v1.R > gsod_africa.log 2>&1 &
##
## Settings:
##   STDB_ENV_FILE  .env file of inst/docker with the database credentials
##   GSOD_DATA_DIR  local cache of the GSOD files (default ~/local/data/climate/gsod)
##   regions, years, include/exclude countries: see "Parameters"
## =============================================================================

env_file <- Sys.getenv("STDB_ENV_FILE",
                       "~/local/rpackages/jrc/spatiotemporal/inst/docker/.env")
if (!file.exists(path.expand(env_file))) stop(".env file not found: ", env_file)


## -----------------------------------------------------------------------------
## Parameters
## -----------------------------------------------------------------------------
library(spatiotemporal)
library(data.table)
library(sf)
library(GSODR)

regions <- "Africa"           # c("Africa", "Middle East", "Europe"): order of loading
years <- 1900:2025            # years without GSOD archive (before 1929) are skipped
skip_loaded_years <- TRUE     # skip station-years that already have values in ts
include_iso3 <- NULL          # e.g. c("MAR", "BFA"): only these countries
exclude_iso3 <- NULL          # e.g. c("EGY"): countries to leave out
operator_name <- NULL         # NULL = first operator of the database
keep_archives <- FALSE        # FALSE: the yearly tar.gz is deleted after extraction
wpath <- path.expand(Sys.getenv("GSOD_DATA_DIR", "~/local/data/climate/gsod"))
log_file <- file.path(wpath, "gsod_africa_load_log.csv")
options(timeout = max(3600, getOption("timeout")))   # yearly archives are ~100 MB


## -----------------------------------------------------------------------------
## Countries and their FIPS codes (GSOD CTRY column); same list as SSOD
## -----------------------------------------------------------------------------
middle_east_iso3 <- c("ARE", "BHR", "CYP", "IRN", "IRQ", "ISR", "JOR", "KWT", "LBN",
                      "OMN", "PSE", "QAT", "SAU", "SYR", "TUR", "YEM",
                      "ARM", "AZE", "GEO")
cl <- as.data.table(countrycode::codelist)[
  !is.na(fips) & !is.na(iso3c),
  .(country = country.name.en, iso2c, iso3c, fips, continent)]
cl[, region := fifelse(iso3c %in% middle_east_iso3, "Middle East",
                       fifelse(continent %in% c("Africa", "Europe"), continent, NA_character_))]
countries <- cl[region %in% regions]
if (!is.null(include_iso3)) countries <- countries[iso3c %in% include_iso3]
if (!is.null(exclude_iso3)) countries <- countries[!(iso3c %in% exclude_iso3)]
countries[, region := factor(region, levels = regions)]
setorder(countries, region, country)
cat("Countries to load:", nrow(countries), "\n")
print(countries[, .N, by = region])


## -----------------------------------------------------------------------------
## GSOD station list (isd-history): the stations of the selected countries
## -----------------------------------------------------------------------------
isd <- tryCatch(as.data.table(get_isd_history()), error = function(e) {
  message("isd-history not reachable: the copy of the GSODR package is used")
  e <- new.env()
  load(system.file("extdata", "isd_history.rda", package = "GSODR"), envir = e)
  as.data.table(e$isd_history)
})
## column names differ among GSODR versions: LAT, LON, ELEV
nm <- c(LATITUDE = "LAT", LATITUD = "LAT", LONGITUDE = "LON", LONGITU = "LON",
        `ELEV(M)` = "ELEV", ELEVATION = "ELEV", ELEVATI = "ELEV")
nm <- nm[names(nm) %in% names(isd) & !(nm %in% names(isd))]
nm <- nm[!duplicated(nm)]
if (length(nm) > 0) setnames(isd, names(nm), nm)
if (!("ELEV" %in% names(isd))) isd[, ELEV := NA_real_]
if (!("STATE" %in% names(isd))) isd[, STATE := NA_character_]
isd <- isd[CTRY %in% countries$fips]
isd[, file_stem := gsub("-", "", STNID)]   # archive files: <USAF><WBAN>.csv
cat("GSOD stations (isd-history) in the selected countries:", nrow(isd), "\n")


## -----------------------------------------------------------------------------
## Connection and registry tables common to all countries
## -----------------------------------------------------------------------------
con <- stdb_connect(env_file = env_file)
print(con)

providers <- get_providers(x = con)
if (!("gsod" %in% providers$name)) {
  con <- put_in_table(data.table(name = "gsod"), db = con, table_name = "provider")
  providers <- get_providers(x = con)
}
gsod_provider_id <- providers$ID[providers$name == "gsod"]

operators <- get_operators(x = con)
operator_id <- if (is.null(operator_name)) min(operators$ID) else
  operators$ID[operators$name == operator_name]

## the GSOD variables and attributes are already in the database (db$variable,
## db$attribute): only the columns of GSODR with these names are loaded
variables  <- get_variable(x = con, provider_id = gsod_provider_id)
attributes <- get_attribute(x = con)
attributes <- attributes[variable_name %in% variables$name]


## -----------------------------------------------------------------------------
## GSOD files: yearly archive, extraction of the selected stations, local cache
## -----------------------------------------------------------------------------
archive_url <- "https://www.ncei.noaa.gov/data/global-summary-of-the-day/archive/%d.tar.gz"

## extracts the files of the selected stations of one year into
## <wpath>/csv/<year>/ (only once: a marker file records that it is done);
## returns the paths of the extracted CSV files (character(0) if no archive)
extract_year <- function(year) {
  dest_dir <- file.path(wpath, "csv", year)
  done <- file.path(dest_dir, ".extracted")
  if (!file.exists(done)) {
    dir.create(file.path(wpath, "archive"), showWarnings = FALSE, recursive = TRUE)
    tgz <- file.path(wpath, "archive", sprintf("%d.tar.gz", year))
    if (!file.exists(tgz)) {
      ok <- tryCatch(utils::download.file(sprintf(archive_url, year), tgz,
                                          mode = "wb", quiet = TRUE) == 0,
                     error = function(e) FALSE, warning = function(w) FALSE)
      if (!ok) {
        unlink(tgz)
        message(year, ": no GSOD archive")
        return(character(0))
      }
    }
    members <- utils::untar(tgz, list = TRUE)
    stems <- sub("\\.csv$", "", basename(members))
    members <- members[stems %in% isd$file_stem]
    dir.create(dest_dir, showWarnings = FALSE, recursive = TRUE)
    if (length(members) > 0) utils::untar(tgz, files = members, exdir = dest_dir)
    ## files are moved to dest_dir (the archive may contain sub-folders)
    ex <- file.path(dest_dir, members)
    mv <- ex[dirname(ex) != dest_dir]
    if (length(mv) > 0) file.rename(mv, file.path(dest_dir, basename(mv)))
    writeLines(as.character(length(members)), done)
    if (!keep_archives) unlink(tgz)
  }
  list.files(dest_dir, pattern = "\\.csv$", full.names = TRUE)
}

## files of one country for one year (cache of extract_year)
year_files <- new.env()
country_files <- function(year, fips) {
  k <- as.character(year)
  if (is.null(year_files[[k]])) year_files[[k]] <- extract_year(year)
  f <- year_files[[k]]
  f[sub("\\.csv$", "", basename(f)) %in% isd[CTRY == fips, file_stem]]
}

## GSODR conversion (same output as get_GSOD(), see vignette db_schema.Rmd)
read_gsod <- function(files) {
  if (length(files) == 0) return(NULL)
  out <- tryCatch(as.data.table(reformat_GSOD(file_list = files)),
                  error = function(e) {
                    warning("reformat_GSOD failed: ", conditionMessage(e))
                    NULL
                  })
  if (is.null(out) || nrow(out) == 0) return(NULL)
  out
}


## -----------------------------------------------------------------------------
## From GSODR table to the long table ts
## -----------------------------------------------------------------------------
## wide GSODR table -> long table of ts (values + attributes + database ids)
## (same steps as the vignette db_schema.Rmd, with data.table)
gsod_to_ts <- function(w, station_ids, action_id, variables, attributes) {
  w <- as.data.table(w)
  id_cols <- c("STNID", "YEARMODA")
  var_cols <- intersect(variables$name, names(w))
  att_cols <- intersect(attributes$name, names(w))
  wv <- w[, c(id_cols, var_cols), with = FALSE]
  for (it in var_cols) set(wv, j = it, value = as.numeric(wv[[it]]))
  ts_v <- melt(wv, id.vars = id_cols, variable.name = "variable", value.name = "value",
               variable.factor = FALSE)
  wa <- w[, c(id_cols, att_cols), with = FALSE]
  for (it in att_cols) set(wa, j = it, value = trimws(as.character(wa[[it]])))
  ts_a <- melt(wa, id.vars = id_cols, variable.name = "attribute_name",
               value.name = "attrvalue", variable.factor = FALSE)
  ts_a <- merge(ts_a, attributes[, .(attribute_id = ID, attribute_name = name,
                                     variable = variable_name)],
                by = "attribute_name")
  ts_a[, attribute_name := NULL]
  ts_a[attrvalue == "", attrvalue := NA]
  out <- merge(ts_v, ts_a, by = c(id_cols, "variable"), all = TRUE)
  out <- out[!(is.na(value) & is.na(attrvalue))]
  out <- merge(out, variables[, .(variable = name, variable_id = ID)], by = "variable")
  out <- merge(out, station_ids, by = "STNID")
  out[, `:=`(timestamptz = as.POSIXct(as.Date(YEARMODA), tz = "UTC"), action_id = action_id)]
  out[, .(attribute_id, variable_id, timestamptz, p_id, value, attrvalue, action_id)]
}

## stations (p_id) that already have values in ts in this year
stations_loaded <- function(p_ids, year) {
  if (length(p_ids) == 0) return(integer(0))
  DBI::dbGetQuery(con, sprintf(
    "SELECT DISTINCT p_id FROM ts WHERE p_id IN (%s) AND timestamptz >= '%d-01-01' AND timestamptz < '%d-01-01'",
    paste(p_ids, collapse = ","), year, year + 1))$p_id
}

## GSOD stations of the database, with their code "GSOD_<STNID>"
gsod_p <- function() {
  out <- as.data.table(st_drop_geometry(get_p(x = con, provider_id = gsod_provider_id)))
  if (nrow(out) == 0) return(data.table(ID = integer(0), name2 = character(0), code = character(0)))
  out[, code := sub(" .*$", "", name2)]
  out
}


## -----------------------------------------------------------------------------
## Loading of one country
## -----------------------------------------------------------------------------
## one row of the loading log (same columns for every country, also on error)
result_row <- function(country, iso3c, fips, region, files = 0L, years = 0L, status = "") {
  data.table(country = country, iso3c = iso3c, fips = fips, region = region,
             files = as.integer(files), years = as.integer(years),
             stations = 0L, new_stations = 0L, station_years_skipped = 0L,
             rows = 0, inserted = 0, action_id = NA_integer_, minutes = NA_real_,
             status = status)
}

load_gsod_country <- function(country, iso2c, iso3c, fips, region) {
  t0 <- Sys.time()
  message(sprintf("\n=========== %s (%s, FIPS %s) - %s ===========", country, iso3c, fips, region))

  ## ---- files of the country, year by year (download/extraction in cache)
  files_by_year <- lapply(years, country_files, fips = fips)
  names(files_by_year) <- years
  files_by_year <- files_by_year[lengths(files_by_year) > 0]
  n_files <- sum(lengths(files_by_year))
  result <- result_row(country, iso3c, fips, region, files = n_files,
                       years = length(files_by_year), status = "no data")
  if (n_files == 0) {
    message(country, ": no GSOD files")
    return(result)
  }

  ## ---- stations of the country (isd-history, only those with files)
  stems <- unique(sub("\\.csv$", "", basename(unlist(files_by_year))))
  stations <- isd[CTRY == fips & file_stem %in% stems & !is.na(LAT) & !is.na(LON)]
  stations <- stations[!duplicated(STNID)]
  stations[, `:=`(COUNTRY_NAME = country, ISO2C = iso2c, ISO3C = iso3c)]
  prefix <- "GSOD station: data through GSODR R package"
  stations$description <- purrr::pmap_chr(
    stations[, .(STNID, NAME, CTRY, COUNTRY_NAME, ISO2C, ISO3C, STATE,
                 LATITUDE = LAT, LONGITUDE = LON, ELEVATION = ELEV, BEGIN, END)],
    function(...) {
      row <- list(...)
      paste(c(prefix, paste(names(row), row, sep = " : ")), collapse = " ; ")
    })
  stations[, code := sprintf("GSOD_%s", STNID)]
  stations[, name2 := sprintf("%s (%s - %s)", code, NAME, iso2c)]
  stations[, provider_name := "gsod"]

  p_gsod <- gsod_p()
  new_stations <- stations[!(code %in% p_gsod$code)]
  n_stations <- nrow(stations)
  n_new <- nrow(new_stations)
  result$stations <- n_stations
  result$new_stations <- n_new

  ## ---- project and action
  project_name <- sprintf("gsod_%s", country)
  if (!(project_name %in% get_projects(x = con)$name)) {
    con <- put_in_table(data.table(name = project_name), db = con, table_name = "project")
  }
  con <- put_in_table(data.table(description = sprintf("GSOD %s %s", country,
                                                       paste(range(names(files_by_year)), collapse = "-")),
                                 timestamptz = Sys.time(), operator_id = operator_id,
                                 project_name = project_name),
                      db = con, table_name = "action")
  act_id <- attr(con, "inserted_id")
  result$action_id <- act_id

  if (n_new > 0) {
    new_p <- st_as_sf(new_stations[, .(name2, description, provider_name, LON, LAT)],
                      coords = c("LON", "LAT"), crs = 4326)
    con <- put_in_table(new_p, db = con, table_name = "p")
    p_gsod <- gsod_p()
  }
  station_ids <- p_gsod[code %in% stations$code, .(STNID = sub("^GSOD_", "", code), p_id = ID)]
  message(sprintf("%s: %d stations (%d new), %d years with files",
                  country, n_stations, n_new, length(files_by_year)))

  ## ---- time series, one year at a time (one INSERT per year)
  for (y in names(files_by_year)) {
    yy <- as.integer(y)
    files_y <- files_by_year[[y]]
    if (skip_loaded_years) {
      ids_y <- station_ids[gsub("-", "", STNID) %in% sub("\\.csv$", "", basename(files_y))]
      done_p <- stations_loaded(ids_y$p_id, yy)
      if (length(done_p) > 0) {
        done_stems <- gsub("-", "", ids_y[p_id %in% done_p, STNID])
        files_y <- files_y[!(sub("\\.csv$", "", basename(files_y)) %in% done_stems)]
        result$station_years_skipped <- result$station_years_skipped + length(done_p)
      }
    }
    w <- read_gsod(files_y)
    if (is.null(w)) next
    ts_y <- gsod_to_ts(w, station_ids, act_id, variables, attributes)
    rm(w)
    if (nrow(ts_y) == 0) next
    con <- put_in_table(ts_y, db = con, table_name = "ts", on_conflict = "nothing")
    result$rows <- result$rows + nrow(ts_y)
    result$inserted <- result$inserted + length(attr(con, "inserted_id"))
    rm(ts_y)
    gc(verbose = FALSE)
  }

  ## ---- an action that added nothing is removed
  if (result$inserted == 0 && n_new == 0) {
    DBI::dbExecute(con, sprintf("DELETE FROM action WHERE id = %d", act_id))
    result$action_id <- NA_integer_
  }
  result$minutes <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
  result$status <- "ok"
  message(sprintf("%s: %s values inserted, %d station-years skipped (already loaded), %.1f min",
                  country, format(result$inserted, big.mark = ","),
                  result$station_years_skipped, result$minutes))
  result
}


## -----------------------------------------------------------------------------
## Loading of all the countries
## -----------------------------------------------------------------------------
loaded <- list()
for (i in seq_len(nrow(countries))) {
  cc <- countries[i]
  res <- tryCatch(
    load_gsod_country(cc$country, cc$iso2c, cc$iso3c, cc$fips, as.character(cc$region)),
    error = function(e) {
      message("ERROR for ", cc$country, ": ", conditionMessage(e))
      result_row(cc$country, cc$iso3c, cc$fips, as.character(cc$region),
                 files = NA, years = NA, status = paste("error:", conditionMessage(e)))
    })
  res[, time := format(Sys.time(), "%Y-%m-%d %H:%M:%S")]
  loaded[[i]] <- res
  ## log of each country, appended to a CSV in the cache folder
  fwrite(res, log_file, append = file.exists(log_file))
}
loaded <- rbindlist(loaded, fill = TRUE)
print(loaded[, .(country, region, files, stations, new_stations, station_years_skipped,
                 inserted, minutes, status)])
print(loaded[, .(countries = .N, with_data = sum(files > 0, na.rm = TRUE),
                 stations = sum(stations, na.rm = TRUE), inserted = sum(inserted, na.rm = TRUE),
                 errors = sum(startsWith(status, "error"))), by = region])


## -----------------------------------------------------------------------------
## Compression, summary tables of the HoloViz app, checks
## -----------------------------------------------------------------------------
## new chunks older than 1 year are compressed (if the policy is not active)
try(DBI::dbGetQuery(con, "SELECT count(compress_chunk(c, if_not_compressed => true))
                          FROM show_chunks('ts', older_than => INTERVAL '1 year') c"),
    silent = TRUE)
DBI::dbExecute(con, "ANALYZE")
stdb_refresh_summaries(con)

by_station <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT p.id AS p_id, p.name2, count(t.id) AS n_values,
         min(t.timestamptz)::date AS first_day, max(t.timestamptz)::date AS last_day
  FROM p LEFT JOIN ts t ON t.p_id = p.id
  WHERE p.provider_id = %d
  GROUP BY p.id, p.name2", gsod_provider_id)))
by_station[, stnid := sub("^GSOD_([^ ]+) .*$", "\\1", name2)]
by_station <- merge(by_station, isd[, .(stnid = STNID, fips = CTRY)], by = "stnid", all.x = TRUE)
by_country <- merge(by_station[, .(stations = .N, n_values = sum(n_values),
                                   first_day = min(first_day, na.rm = TRUE),
                                   last_day = max(last_day, na.rm = TRUE)), by = fips],
                    cl[, .(fips, country, region)], by = "fips", all.x = TRUE)
setorder(by_country, region, country)
print(by_country)

print(DBI::dbGetQuery(con, "SELECT pg_size_pretty(pg_database_size(current_database())) AS database_size"))

DBI::dbDisconnect(con)
