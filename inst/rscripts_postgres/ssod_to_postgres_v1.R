## =============================================================================
## ssod_emea_to_postgres.R
##
## Loads the SSOD (NCEI Synoptic Surface Summary of the Day, v2) weather
## stations of all the EMEA countries (Europe, Middle East, Africa) into the
## spatiotemporal PostgreSQL / PostGIS / TimescaleDB database (Docker database
## of inst/docker). Countries are loaded one after the other, AFRICA FIRST,
## then the Middle East, then Europe.
##
## Based on the vignette spatiotemporal-db-ssod-postgres.Rmd, reorganised for
## a large number of countries:
##   * the list of the SSOD files is read ONCE per year (all countries) and kept
##     in a local cache; each country takes its files by FIPS code;
##   * each country is processed one YEAR at a time, so memory stays bounded;
##   * each country-year is written with a single INSERT (all or nothing), and
##     years already in the database are skipped: if the script is stopped, it
##     can simply be run again and continues where it was;
##   * an error in one country is logged and the script goes on with the next.
##
## SIZE: all EMEA countries are several hundred million rows in ts (tens of GB
## before TimescaleDB compression). Check the free disk space of the server
## and start with Africa (regions <- "Africa") if in doubt.
##
## Usage:
##   source("ssod_emea_to_postgres.R")
##   STDB_ENV_FILE=~/.../inst/docker/.env nohup Rscript ssod_emea_to_postgres.R > ssod_emea.log 2>&1 &
##
## Settings:
##   STDB_ENV_FILE  .env file of inst/docker with the database credentials
##   SSOD_DATA_DIR  local cache of the SSOD files (default ~/local/data/climate/ssod)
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
library(httr)
library(xml2)

regions <- "Africa" ##c("Africa", "Middle East", "Europe")   # order of loading
years <- 1900:2026            # years without data are skipped
skip_loaded_years <- TRUE     # skip country-years that already have data in ts
include_iso3 <- NULL          # e.g. c("MAR", "DZA"): only these countries
exclude_iso3 <- NULL          # e.g. c("RUS"): countries to leave out
operator_name <- NULL         # NULL = first operator of the database
listing_max_age_days <- 30    # yearly file lists older than this are read again
# (the lists of the last two years are always refreshed)
wpath <- path.expand(Sys.getenv("SSOD_DATA_DIR", "~/local/data/climate/ssod"))
log_file <- file.path(wpath, "ssod_emea_load_log.csv")


## -----------------------------------------------------------------------------
## EMEA countries and their FIPS codes (used by NCEI in the SSOD file names)
## -----------------------------------------------------------------------------
## Africa and Europe: continent of countrycode::codelist; Middle East: list
## below (Western Asia, Turkey, Cyprus, Caucasus; Egypt is in Africa).
middle_east_iso3 <- c("ARE", "BHR", "CYP", "IRN", "IRQ", "ISR", "JOR", "KWT", "LBN",
                      "OMN", "PSE", "QAT", "SAU", "SYR", "TUR", "YEM",
                      "ARM", "AZE", "GEO")
cl <- as.data.table(countrycode::codelist)[
  !is.na(fips) & !is.na(iso3c),
  .(country = country.name.en, iso2c, iso3c, fips, continent)]
cl[, region := fifelse(iso3c %in% middle_east_iso3, "Middle East",
                       fifelse(continent %in% c("Africa", "Europe"), continent, NA_character_))]
emea <- cl[region %in% regions]
if (!is.null(include_iso3)) emea <- emea[iso3c %in% include_iso3]
if (!is.null(exclude_iso3)) emea <- emea[!(iso3c %in% exclude_iso3)]
emea[, region := factor(region, levels = regions)]
setorder(emea, region, country)
cat("Countries to load:", nrow(emea), "\n")
print(emea[, .N, by = region])


## -----------------------------------------------------------------------------
## Connection and registry tables common to all countries
## -----------------------------------------------------------------------------
con <- stdb_connect(env_file = env_file)
print(con)

providers <- get_providers(x = con)
if (!("ssod" %in% providers$name)) {
  con <- put_in_table(data.table(name = "ssod"), db = con, table_name = "provider")
  providers <- get_providers(x = con)
}
ssod_provider_id <- providers$ID[providers$name == "ssod"]
gsod_provider_id <- providers$ID[providers$name == "gsod"]

operators <- get_operators(x = con)
operator_id <- if (is.null(operator_name)) min(operators$ID) else
  operators$ID[operators$name == operator_name]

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


## -----------------------------------------------------------------------------
## SSOD files: yearly lists (all countries) and downloads, with local cache
## -----------------------------------------------------------------------------
base_url <- "https://www.ncei.noaa.gov/oa/synoptic-summary-of-the-day/"
pause_seconds <- 0.1   # small delay between downloads, be nice to the server

## S3 keys of all the SSOD station files of one year (with pagination)
list_files_for_year_remote <- function(year) {
  prefix <- sprintf("v2/access/by-year/%d/csv/SSOD_", year)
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

## yearly lists, read once and kept in <wpath>/ssod_lists/<year>.txt;
## if NCEI is not reachable, the files already in the local cache are used
yearly_keys <- new.env()
list_files_for_year <- function(year) {
  k <- as.character(year)
  if (!is.null(yearly_keys[[k]])) return(yearly_keys[[k]])
  list_dir <- file.path(wpath, "ssod_lists")
  dir.create(list_dir, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(list_dir, sprintf("%d.txt", year))
  current <- year >= as.integer(format(Sys.Date(), "%Y")) - 1
  fresh <- file.exists(f) && !current &&
    difftime(Sys.time(), file.mtime(f), units = "days") < listing_max_age_days
  keys <- NULL
  if (fresh) {
    keys <- readLines(f)
  } else {
    keys <- tryCatch(list_files_for_year_remote(year), error = function(e) NULL)
    if (!is.null(keys)) {
      writeLines(keys, f)
    } else if (file.exists(f)) {
      keys <- readLines(f)
    } else {
      message("Listing not reachable for ", year, ": files in the local cache used")
      cached <- list.files(file.path(wpath, "ssod_data", year), pattern = "^SSOD_.*\\.csv$")
      keys <- if (length(cached)) sprintf("v2/access/by-year/%d/csv/%s", year, cached) else character()
    }
  }
  yearly_keys[[k]] <- keys
  keys
}

## keys of one country for one year: FIPS code = 2 characters after "SSOD_"
country_keys <- function(year, fips) {
  keys <- list_files_for_year(year)
  keys[substr(basename(keys), 6, 7) == fips]
}

## download one file into <wpath>/ssod_data/<year>/ (if not cached); returns the path
download_file <- function(key, year, overwrite = FALSE) {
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
  dest_file
}

## read files (all columns as character: station codes keep leading zeros)
read_files <- function(files, select = NULL) {
  rbindlist(lapply(files, function(f)
    tryCatch(fread(f, colClasses = "character", encoding = "UTF-8", select = select),
             error = function(e) { warning("Failed to parse ", f, " - skipping"); NULL })),
    fill = TRUE)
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

meta_cols <- c("STATION", "Station_name", "DATE", "LATITUDE", "LONGITUDE", "ELEVATION")

## SSOD table -> wide table with GSOD names and numeric values
ssod_to_wide <- function(combined) {
  w <- combined[, intersect(names(ssod2gsod), names(combined)), with = FALSE]
  setnames(w, ssod2gsod[names(w)])
  w[, DATE := as.Date(substr(DATE, 1, 10))]
  num_cols <- intersect(c("LATITUDE", "LONGITUDE", "ELEVATION", variables$name), names(w))
  num_cols <- setdiff(num_cols, "FRSHTT")
  for (it in num_cols) {
    v <- suppressWarnings(as.numeric(w[[it]]))
    v[!is.na(v) & v <= -9999] <- NA
    set(w, j = it, value = v)
  }
  unique(w, by = c("STATION", "DATE"))
}

## wide table -> long table of ts (values + attributes + database ids)
wide_to_ts <- function(w, station_ids, action_id) {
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
  out <- merge(ts_v, ts_a, by = c(id_cols, "variable"), all = TRUE)
  out <- out[!(is.na(value) & is.na(attrvalue))]
  out <- merge(out, variables[, .(variable = name, variable_id = ID)], by = "variable")
  out <- merge(out, station_ids, by = "STATION")
  out[, `:=`(timestamptz = as.POSIXct(DATE, tz = "UTC"), action_id = action_id)]
  out[, .(attribute_id, variable_id, timestamptz, p_id, value, attrvalue, action_id)]
}

## TRUE if ts already has values of these stations in this year
year_loaded <- function(p_ids, year) {
  if (length(p_ids) == 0) return(FALSE)
  nrow(DBI::dbGetQuery(con, sprintf(
    "SELECT 1 FROM ts WHERE p_id IN (%s) AND timestamptz >= '%d-01-01' AND timestamptz < '%d-01-01' LIMIT 1",
    paste(p_ids, collapse = ","), year, year + 1))) > 0
}


## -----------------------------------------------------------------------------
## Loading of one country
## -----------------------------------------------------------------------------
## one row of the loading log (same columns for every country, also on error)
result_row <- function(country, iso3c, fips, region, files = 0L, years = 0L, status = "") {
  data.table(country = country, iso3c = iso3c, fips = fips, region = region,
             files = as.integer(files), years = as.integer(years),
             stations = 0L, new_stations = 0L, years_skipped = 0L,
             rows = 0, inserted = 0, action_id = NA_integer_, minutes = NA_real_,
             status = status)
}

load_ssod_country <- function(country, iso2c, iso3c, fips, region) {
  t0 <- Sys.time()
  message(sprintf("\n=========== %s (%s, FIPS %s) - %s ===========", country, iso3c, fips, region))
  
  ## ---- files of the country, year by year
  keys_by_year <- lapply(years, country_keys, fips = fips)
  names(keys_by_year) <- years
  keys_by_year <- keys_by_year[lengths(keys_by_year) > 0]
  n_files <- sum(lengths(keys_by_year))
  result <- result_row(country, iso3c, fips, region, files = n_files,
                       years = length(keys_by_year), status = "no data")
  if (n_files == 0) {
    message(country, ": no SSOD files")
    return(result)
  }
  
  ## ---- download (cache) of all the files of the country
  files_by_year <- lapply(names(keys_by_year), function(y)
    unlist(lapply(keys_by_year[[y]], download_file, year = as.integer(y))))
  names(files_by_year) <- names(keys_by_year)
  
  ## ---- pass 1: stations (metadata columns only, all years)
  meta <- rbindlist(lapply(files_by_year, read_files, select = meta_cols), fill = TRUE)
  meta <- ssod_to_wide(meta)
  stations <- meta[, .(NAME = NAME[1], LATITUDE = LATITUDE[!is.na(LATITUDE)][1],
                       LONGITUDE = LONGITUDE[!is.na(LONGITUDE)][1],
                       ELEVATION = ELEVATION[!is.na(ELEVATION)][1],
                       BEGIN = min(DATE), END = max(DATE)), by = STATION]
  rm(meta)
  stations <- stations[!is.na(LATITUDE) & !is.na(LONGITUDE)]
  stations[, `:=`(CTRY = fips, COUNTRY_NAME = country, ISO2C = iso2c, ISO3C = iso3c)]
  prefix <- "SSOD station: data through NCEI Synoptic Summary of the Day v2"
  stations$description <- purrr::pmap_chr(
    stations[, .(STNID = STATION, NAME, CTRY, COUNTRY_NAME, ISO2C, ISO3C,
                 LATITUDE, LONGITUDE, ELEVATION, BEGIN, END)],
    function(...) {
      row <- list(...)
      paste(c(prefix, paste(names(row), row, sep = " : ")), collapse = " ; ")
    })
  stations[, code := sprintf("SSOD_%s", STATION)]
  stations[, name2 := sprintf("%s (%s - %s)", code, NAME, iso2c)]
  stations[, provider_name := "ssod"]
  
  p_ssod <- as.data.table(st_drop_geometry(get_p(x = con, provider_id = ssod_provider_id)))
  p_ssod[, code := sub(" .*$", "", name2)]
  new_stations <- stations[!(code %in% p_ssod$code)]
  ## (values computed outside [ ] : inside, column names would mask the variables)
  n_stations <- nrow(stations)
  n_new <- nrow(new_stations)
  result$stations <- n_stations
  result$new_stations <- n_new
  
  ## ---- project and action (only now: nothing is written for countries without data)
  project_name <- sprintf("ssod_%s", country)
  if (!(project_name %in% get_projects(x = con)$name)) {
    con <- put_in_table(data.table(name = project_name), db = con, table_name = "project")
  }
  con <- put_in_table(data.table(description = sprintf("SSOD %s %s", country,
                                                       paste(range(years), collapse = "-")),
                                 timestamptz = Sys.time(), operator_id = operator_id,
                                 project_name = project_name),
                      db = con, table_name = "action")
  act_id <- attr(con, "inserted_id")
  result$action_id <- act_id
  
  if (nrow(new_stations) > 0) {
    new_p <- st_as_sf(new_stations[, .(name2, description, provider_name, LONGITUDE, LATITUDE)],
                      coords = c("LONGITUDE", "LATITUDE"), crs = 4326)
    con <- put_in_table(new_p, db = con, table_name = "p")
    p_ssod <- as.data.table(st_drop_geometry(get_p(x = con, provider_id = ssod_provider_id)))
    p_ssod[, code := sub(" .*$", "", name2)]
  }
  station_ids <- p_ssod[code %in% stations$code, .(STATION = sub("^SSOD_", "", code), p_id = ID)]
  message(sprintf("%s: %d stations (%d new), %d years with files",
                  country, nrow(stations), nrow(new_stations), length(files_by_year)))
  
  ## ---- pass 2: time series, one year at a time (one INSERT per year)
  for (y in names(files_by_year)) {
    yy <- as.integer(y)
    w <- ssod_to_wide(read_files(files_by_year[[y]]))
    ids_y <- station_ids[STATION %in% unique(w$STATION)]
    if (skip_loaded_years && year_loaded(ids_y$p_id, yy)) {
      result$years_skipped <- result$years_skipped + 1L
      next
    }
    ts_y <- wide_to_ts(w, ids_y, act_id)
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
  message(sprintf("%s: %s values inserted, %d years skipped (already loaded), %.1f min",
                  country, format(result$inserted, big.mark = ","), result$years_skipped,
                  result$minutes))
  result
}


## -----------------------------------------------------------------------------
## Loading of all the EMEA countries (Africa first)
## -----------------------------------------------------------------------------
loaded <- list()
for (i in seq_len(nrow(emea))) {
  cc <- emea[i]
  res <- tryCatch(
    load_ssod_country(cc$country, cc$iso2c, cc$iso3c, cc$fips, as.character(cc$region)),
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
print(loaded[, .(country, region, files, stations, new_stations, years_skipped, inserted, minutes, status)])
print(loaded[, .(countries = .N, with_data = sum(files > 0, na.rm = TRUE),
                 stations = sum(stations, na.rm = TRUE), inserted = sum(inserted, na.rm = TRUE),
                 errors = sum(startsWith(status, "error"))), by = region])


## -----------------------------------------------------------------------------
## Checks: SSOD data in the database by country, database size
## -----------------------------------------------------------------------------
by_station <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT p.id AS p_id, p.name2, count(t.id) AS n_values,
         min(t.timestamptz)::date AS first_day, max(t.timestamptz)::date AS last_day
  FROM p LEFT JOIN ts t ON t.p_id = p.id
  WHERE p.provider_id = %d
  GROUP BY p.id, p.name2", ssod_provider_id)))
by_station[, iso2c := sub("^.* - ([A-Z]{2})\\)$", "\\1", name2)]
by_country <- merge(by_station[, .(stations = .N, n_values = sum(n_values),
                                   first_day = min(first_day, na.rm = TRUE),
                                   last_day = max(last_day, na.rm = TRUE)), by = iso2c],
                    cl[, .(iso2c, country, region)], by = "iso2c", all.x = TRUE)
setorder(by_country, region, country)
print(by_country)

print(DBI::dbGetQuery(con, "SELECT pg_size_pretty(pg_database_size(current_database())) AS database_size"))

DBI::dbDisconnect(con)