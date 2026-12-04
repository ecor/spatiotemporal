## =============================================================================
## ssod_to_postgres.R
##
## Loads the SSOD (NCEI Synoptic Surface Summary of the Day, v2) weather
## stations of several countries (default: Morocco, Algeria, Tunisia), for a
## range of years, into the spatiotemporal PostgreSQL / PostGIS / TimescaleDB
## database (Docker database of inst/docker).
##
## Extended version of the vignette spatiotemporal-db-ssod-postgres.Rmd: the
## steps of the vignette are run once for each country, with one project
## ("ssod_<country>") and one action per country.
##
## The script WRITES into the database. It can be run again safely: existing
## stations are not inserted twice and values already in ts are skipped
## (put_in_table(..., on_conflict = "nothing")); an action that adds nothing
## is removed.
##
## Usage:
##   source("ssod_to_postgres.R")
##   STDB_ENV_FILE=~/.../inst/docker/.env Rscript ssod_to_postgres.R
##
## Settings:
##   STDB_ENV_FILE  .env file of inst/docker with the database credentials
##                  (default below)
##   SSOD_DATA_DIR  local cache of the downloaded SSOD CSV files
##                  (default ~/local/data/climate/ssod)
##   countries, years: see "Parameters"
## =============================================================================

env_file <- Sys.getenv("STDB_ENV_FILE",
                       "~/local/rpackages/jrc/spatiotemporal/inst/docker/.env")
if (!file.exists(path.expand(env_file))) stop(".env file not found: ", env_file)


## -----------------------------------------------------------------------------
## Parameters
## -----------------------------------------------------------------------------
library(spatiotemporal)
library(data.table)
library(dplyr)
library(sf)

## countries and their FIPS 10-4 codes, used by NCEI in the SSOD file names
## (SSOD_<FIPS>...csv); the FIPS code can be checked with
## countrycode::countrycode("Algeria", "country.name", "fips")
countries <- c(Morocco = "MO", Algeria = "AG", Tunisia = "TS")
years <- 1900:2026          # years without data are skipped
operator_name <- NULL       # NULL = first operator of the database
wpath <- path.expand(Sys.getenv("SSOD_DATA_DIR", "~/local/data/climate/ssod"))
print(countries)


## -----------------------------------------------------------------------------
## Connection to the database
## -----------------------------------------------------------------------------
con <- stdb_connect(env_file = env_file)
print(con)

## number of rows of each table
count_rows <- function(con) {
  tables <- c("operator", "project", "provider", "action", "p", "variable", "attribute", "ts")
  sapply(tables, function(it)
    as.numeric(DBI::dbGetQuery(con, sprintf("SELECT count(*) AS n FROM %s", it))$n))
}
n_before <- count_rows(con)
print(n_before)


## -----------------------------------------------------------------------------
## Registry tables common to all countries: provider, operator, variables
## -----------------------------------------------------------------------------
## provider
providers <- get_providers(x = con)
if (!("ssod" %in% providers$name)) {
  con <- put_in_table(data.table(name = "ssod"), db = con, table_name = "provider")
  providers <- get_providers(x = con)
}
ssod_provider_id <- providers$ID[providers$name == "ssod"]
gsod_provider_id <- providers$ID[providers$name == "gsod"]

## operator
operators <- get_operators(x = con)
operator_id <- if (is.null(operator_name)) min(operators$ID) else
  operators$ID[operators$name == operator_name]
print(operators[operators$ID == operator_id, ])

## variables SNDP and FRSHTT (associated with the gsod provider, as in the vignette)
new_variables <- data.table(
  name = c("SNDP", "FRSHTT"),
  description = c("Snow depth in millimetres to tenths. Missing = NA",
                  paste("Present weather / occurrence flag (GSOD FRSHTT:",
                        "Fog, Rain-Drizzle, Snow-Ice, Hail, Thunder, Tornado).",
                        "value: numeric code; attrvalue: original string")),
  provider_name = "gsod"
)
existing <- get_variable(x = con, provider_id = gsod_provider_id)$name
new_variables <- new_variables[!(name %in% existing)]
if (nrow(new_variables) > 0) {
  con <- put_in_table(new_variables, db = con, table_name = "variable")
}
variables  <- get_variable(x = con, provider_id = gsod_provider_id)
attributes <- get_attribute(x = con)
print(variables[, .(ID, name)])
print(attributes[, .(ID, name, variable_name)])


## -----------------------------------------------------------------------------
## Download functions (NCEI by-year listing + local cache)
## -----------------------------------------------------------------------------
library(httr)
library(xml2)

base_url <- "https://www.ncei.noaa.gov/oa/synoptic-summary-of-the-day/"
pause_seconds <- 0.1   # small delay between downloads, be nice to the server

## S3 keys of the station files of a country for one year (with pagination)
list_country_files_for_year <- function(year, country_prefix) {
  prefix <- sprintf("v2/access/by-year/%d/csv/SSOD_%s", year, country_prefix)
  keys <- character()
  token <- NULL
  repeat {
    query <- list(`list-type` = "2", prefix = prefix)
    if (!is.null(token)) query$`continuation-token` <- token
    resp <- GET(base_url, query = query)
    stop_for_status(resp)
    doc <- read_xml(content(resp, as = "text", encoding = "UTF-8"))
    xml_ns_strip(doc)
    keys <- c(keys, xml_text(xml_find_all(doc, ".//Contents/Key")))
    if (identical(xml_text(xml_find_first(doc, ".//IsTruncated")), "true")) {
      token <- xml_text(xml_find_first(doc, ".//NextContinuationToken"))
    } else {
      break
    }
  }
  keys
}

## same list from the local cache (when NCEI is not reachable)
list_cached_files_for_year <- function(year, country_prefix, wpath) {
  f <- list.files(file.path(wpath, "ssod_data", year),
                  pattern = sprintf("^SSOD_%s.*\\.csv$", country_prefix))
  if (length(f) == 0) return(character())
  sprintf("v2/access/by-year/%d/csv/%s", year, f)
}

## download one file into <wpath>/ssod_data/<year>/ (if not cached) and read
## it with all the columns as character (station codes keep leading zeros)
download_one <- function(key, year, wpath, overwrite = FALSE) {
  dest_dir <- file.path(wpath, "ssod_data", year)
  dir.create(dest_dir, showWarnings = FALSE, recursive = TRUE)
  dest_file <- file.path(dest_dir, basename(key))
  if (!file.exists(dest_file) || overwrite) {
    resp <- tryCatch(GET(paste0(base_url, key)), error = function(e) NULL)
    if (is.null(resp) || http_error(resp)) {
      warning(sprintf("Failed to download %s - skipping", key))
      return(NULL)
    }
    writeBin(content(resp, as = "raw"), dest_file)
    Sys.sleep(pause_seconds)
  }
  tryCatch(fread(dest_file, colClasses = "character", encoding = "UTF-8"),
           error = function(e) {
             warning(sprintf("Failed to parse %s - skipping", key))
             NULL
           })
}



## -----------------------------------------------------------------------------
## From SSOD to GSOD names
## -----------------------------------------------------------------------------
ssod2gsod <- c(
  STATION = "STATION",
  Station_name = "NAME",
  DATE = "DATE",
  LATITUDE = "LATITUDE",
  LONGITUDE = "LONGITUDE",
  ELEVATION = "ELEVATION",
  mean_temperature = "TEMP",
  mean_temperature_Measurement_Code = "TEMP_ATTRIBUTES",
  mean_dew_point_temperature = "DEWP",
  mean_dew_point_temperature_Measurement_Code = "DEWP_ATTRIBUTES",
  mean_sea_level_pressure = "SLP",
  mean_sea_level_pressure_Measurement_Code = "SLP_ATTRIBUTES",
  mean_station_level_pressure = "STP",
  mean_station_level_pressure_Measurement_Code = "STP_ATTRIBUTES",
  mean_visibility = "VISIB",
  mean_visibility_Measurement_Code = "VISIB_ATTRIBUTES",
  mean_wind_speed = "WDSP",
  mean_wind_speed_Measurement_Code = "WDSP_ATTRIBUTES",
  max_wind_speed = "MXSPD",
  max_wind_gust = "GUST",
  max_temperature = "MAX",
  max_temperature_Measurement_Code = "MAX_ATTRIBUTES",
  min_temperature = "MIN",
  min_temperature_Measurement_Code = "MIN_ATTRIBUTES",
  total_precipitation = "PRCP",
  total_precipitation_Measurement_Code = "PRCP_ATTRIBUTES",
  snow_depth = "SNDP",
  observed_pres_wx = "FRSHTT"
)


## -----------------------------------------------------------------------------
## Loading of one country
## -----------------------------------------------------------------------------
## Runs, for one country, the steps of the vignette: project and action,
## download, renaming, new stations in p, time series in ts.
## Returns a one-row summary.
load_ssod_country <- function(country, country_prefix) {
  
  message("\n=========== ", country, " (", country_prefix, ") ===========")
  project_name <- sprintf("ssod_%s", country)
  action_description <- sprintf("SSOD %s %s", country, paste(range(years), collapse = "-"))
  
  ## ---- project and action
  projects <- get_projects(x = con)
  if (!(project_name %in% projects$name)) {
    con <- put_in_table(data.table(name = project_name), db = con, table_name = "project")
  }
  new_action <- data.table(description = action_description,
                           timestamptz = Sys.time(),
                           operator_id = operator_id,
                           project_name = project_name)
  con <- put_in_table(new_action, db = con, table_name = "action")
  action_id <- attr(con, "inserted_id")
  
  summary_row <- function(n_files = 0L, n_stations = 0L, n_new = 0L, n_rows = 0L, n_inserted = 0L) {
    data.table(country = country, fips = country_prefix, action_id = action_id,
               files = n_files, stations = n_stations, new_stations = n_new,
               rows = n_rows, inserted = n_inserted)
  }
  remove_action_if_empty <- function(n_inserted, n_new) {
    if (n_inserted == 0 && n_new == 0) {
      DBI::dbExecute(con, sprintf("DELETE FROM action WHERE id = %d", action_id))
      message("Nothing new to load for ", country, ": action ", action_id, " removed")
      action_id <<- NA_integer_
    }
  }
  
  ## ---- download
  all_data <- list()
  for (year in years) {
    keys <- tryCatch(list_country_files_for_year(year, country_prefix),
                     error = function(e) {
                       message("Listing not reachable for ", year, ": local cache used")
                       list_cached_files_for_year(year, country_prefix, wpath)
                     })
    if (length(keys) == 0) next
    for (key in keys) {
      df <- download_one(key, year, wpath)
      if (!is.null(df)) all_data[[length(all_data) + 1]] <- df
    }
  }
  n_files <- length(all_data)
  combined <- rbindlist(all_data, fill = TRUE)
  rm(all_data)
  cat(country, "- files:", n_files, "- rows downloaded:", nrow(combined), "\n")
  if (nrow(combined) == 0) {
    remove_action_if_empty(0, 0)
    return(summary_row())
  }
  
  ## ---- SSOD -> GSOD names
  missing_columns <- setdiff(names(ssod2gsod), names(combined))
  if (length(missing_columns) > 0) message("Columns not found: ", paste(missing_columns, collapse = ", "))
  w <- combined[, intersect(names(ssod2gsod), names(combined)), with = FALSE]
  setnames(w, ssod2gsod[names(w)])
  rm(combined)
  w[, DATE := as.Date(substr(DATE, 1, 10))]
  num_cols <- intersect(c("LATITUDE", "LONGITUDE", "ELEVATION", variables$name), names(w))
  num_cols <- setdiff(num_cols, "FRSHTT")
  for (it in num_cols) {
    v <- suppressWarnings(as.numeric(w[[it]]))
    v[!is.na(v) & v <= -9999] <- NA
    set(w, j = it, value = v)
  }
  w <- unique(w, by = c("STATION", "DATE"))
  
  ## ---- new stations in table p
  stations <- w[, .(NAME = NAME[1], LATITUDE = LATITUDE[1], LONGITUDE = LONGITUDE[1],
                    ELEVATION = ELEVATION[1], BEGIN = min(DATE), END = max(DATE)),
                by = STATION]
  stations <- stations[!is.na(LATITUDE) & !is.na(LONGITUDE)]
  stations[, `:=`(CTRY = country_prefix, COUNTRY_NAME = country,
                  ISO2C = countrycode::countrycode(country, "country.name", "iso2c"),
                  ISO3C = countrycode::countrycode(country, "country.name", "iso3c"))]
  prefix <- "SSOD station: data through NCEI Synoptic Summary of the Day v2"
  stations$description <- purrr::pmap_chr(
    stations[, .(STNID = STATION, NAME, CTRY, COUNTRY_NAME, ISO2C, ISO3C,
                 LATITUDE, LONGITUDE, ELEVATION, BEGIN, END)],
    function(...) {
      row <- list(...)
      paste(c(prefix, paste(names(row), row, sep = " : ")), collapse = " ; ")
    })
  stations[, code := sprintf("SSOD_%s", STATION)]
  stations[, name2 := sprintf("%s (%s - %s)", code, NAME, ISO2C)]
  stations[, provider_name := "ssod"]
  
  p_ssod <- get_p(x = con, provider_id = ssod_provider_id)
  existing_codes <- sub(" .*$", "", p_ssod$name2)
  new_stations <- stations[!(code %in% existing_codes)]
  cat(country, "- stations in the download:", nrow(stations),
      "- already in the database:", nrow(stations) - nrow(new_stations),
      "- new:", nrow(new_stations), "\n")
  if (nrow(new_stations) > 0) {
    new_p <- st_as_sf(new_stations[, .(name2, description, provider_name, LONGITUDE, LATITUDE)],
                      coords = c("LONGITUDE", "LATITUDE"), crs = 4326)
    con <- put_in_table(new_p, db = con, table_name = "p")
  }
  p_ssod <- get_p(x = con, provider_id = ssod_provider_id)
  p_ssod$code <- sub(" .*$", "", p_ssod$name2)
  
  ## ---- time series in long format
  id_cols <- c("STATION", "DATE")
  var_cols <- intersect(variables$name, names(w))
  att_cols <- intersect(attributes$name, names(w))
  ts_v <- melt(w[, c(id_cols, setdiff(var_cols, "FRSHTT")), with = FALSE],
               id.vars = id_cols, variable.name = "variable", value.name = "value",
               variable.factor = FALSE)
  if ("FRSHTT" %in% var_cols) {
    ts_v <- rbind(ts_v, w[, .(STATION, DATE, variable = "FRSHTT",
                              value = suppressWarnings(as.numeric(FRSHTT)))])
  }
  ts_a <- melt(w[, c(id_cols, att_cols), with = FALSE],
               id.vars = id_cols, variable.name = "attribute_name", value.name = "attrvalue",
               variable.factor = FALSE)
  ts_a <- merge(ts_a, attributes[, .(attribute_id = ID, attribute_name = name, variable = variable_name)],
                by = "attribute_name")
  ts_a[, attribute_name := NULL]
  if ("FRSHTT" %in% var_cols) {
    ts_a <- rbind(ts_a, w[, .(STATION, DATE, attrvalue = FRSHTT,
                              attribute_id = NA_integer_, variable = "FRSHTT")])
  }
  ts_a[trimws(attrvalue) == "", attrvalue := NA]
  rm(w)
  
  ts_new <- merge(ts_v, ts_a, by = c(id_cols, "variable"), all = TRUE)
  rm(ts_v, ts_a)
  ts_new <- ts_new[!(is.na(value) & is.na(attrvalue))]
  ts_new <- merge(ts_new, variables[, .(variable = name, variable_id = ID)], by = "variable")
  ts_new <- merge(ts_new, as.data.table(st_drop_geometry(p_ssod))[, .(STATION = sub("^SSOD_", "", code), p_id = ID)],
                  by = "STATION")
  ts_new[, `:=`(timestamptz = as.POSIXct(DATE, tz = "UTC"),
                action_id = action_id,
                year = as.integer(format(DATE, "%Y")))]
  ts_new <- ts_new[, .(attribute_id, variable_id, timestamptz, p_id, value, attrvalue, action_id, year)]
  cat(country, "- rows to insert:", nrow(ts_new), "\n")
  
  ## ---- insertion into ts, one year at a time
  n_inserted <- 0L
  for (yy in sort(unique(ts_new$year))) {
    chunk <- ts_new[year == yy][, year := NULL]
    con <- put_in_table(chunk, db = con, table_name = "ts", on_conflict = "nothing")
    n_inserted <- n_inserted + length(attr(con, "inserted_id"))
  }
  cat(country, "- rows inserted:", n_inserted, "\n")
  
  remove_action_if_empty(n_inserted, nrow(new_stations))
  summary_row(n_files, nrow(stations), nrow(new_stations), nrow(ts_new), n_inserted)
}


## -----------------------------------------------------------------------------
## Loading of all the countries
## -----------------------------------------------------------------------------
loaded <- rbindlist(lapply(names(countries), function(cn) load_ssod_country(cn, countries[[cn]])))
print(loaded)


## -----------------------------------------------------------------------------
## Checks
## -----------------------------------------------------------------------------
n_after <- count_rows(con)
print(data.frame(before = n_before, after = n_after, added = n_after - n_before))

## SSOD data in the database, station by station (country from the ISO2C in name2)
by_station <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT p.id AS p_id, p.name2, count(t.id) AS n_values,
         count(DISTINCT t.variable_id) AS n_variables,
         min(t.timestamptz)::date AS first_day, max(t.timestamptz)::date AS last_day
  FROM p LEFT JOIN ts t ON t.p_id = p.id
  WHERE p.provider_id = %d
  GROUP BY p.id, p.name2", ssod_provider_id)))
by_station[, iso2c := sub("^.* - ([A-Z]{2})\\)$", "\\1", name2)]
print(by_station[, .(stations = .N, n_values = sum(n_values),
                     first_day = min(first_day, na.rm = TRUE), last_day = max(last_day, na.rm = TRUE)),
                 by = iso2c])
print(by_station[order(iso2c, -n_values)])


## -----------------------------------------------------------------------------
## Map of the SSOD stations
## -----------------------------------------------------------------------------
library(terra)
p_ssod <- get_p(x = con, provider_id = ssod_provider_id)
if (requireNamespace("leaflet", quietly = TRUE)) {
  print(plet(vect(p_ssod), cex = 10))
} else {
  plot(st_geometry(p_ssod), axes = TRUE)
}


## -----------------------------------------------------------------------------
## Daily precipitation of the station with most data, for each country
## -----------------------------------------------------------------------------
library(ggplot2)
best <- by_station[n_values > 0][order(-n_values), .SD[1], by = iso2c]
if (nrow(best) > 0) {
  prcp <- get_ts(x = con, p_id = best$p_id, get_variable_args = list(name = "PRCP"))
  prcp <- merge(prcp, best[, .(p_id, name2)], by = "p_id")
  gg <- ggplot(prcp, aes(x = timestamptz, y = value)) +
    geom_col(width = 86400, colour = "steelblue") +
    facet_wrap(~ name2, ncol = 1, scales = "free_y") +
    labs(x = NULL, y = "PRCP") +
    theme_minimal()
  print(gg)
}


## -----------------------------------------------------------------------------
## Disconnect
## -----------------------------------------------------------------------------
DBI::dbDisconnect(con)