## ----setup, include = FALSE---------------------------------------------------
## The vignette WRITES into a PostgreSQL database and downloads data from NCEI,
## so its code is evaluated only on request:
##   STDB_ENV_FILE        path of the .env file of inst/docker/docker-compose.yml
##   STDB_VIGNETTE_WRITE  "true" to run the code (otherwise it is only shown)
env_file <- Sys.getenv("STDB_ENV_FILE")
run_vignette <- nzchar(env_file) &&
  file.exists(path.expand(env_file)) &&
  tolower(Sys.getenv("STDB_VIGNETTE_WRITE")) == "true"

knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.width = 10,
  fig.height = 6,
  out.width = "100%",
  fig.align = "center",
  eval = run_vignette
)

## ----notice, eval = TRUE, echo = FALSE, results = 'asis'----------------------
if (!run_vignette) {
  cat("> **Note:** the code of this vignette has not been run, because it",
      "writes into a database. To run it, set the environment variables",
      "`STDB_ENV_FILE` (path of the `.env` file of the Docker database) and",
      "`STDB_VIGNETTE_WRITE=true`, then knit the vignette again.\n")
}

## ----parameters---------------------------------------------------------------
# library(spatiotemporal)
# library(data.table)
# library(dplyr)
# 
# country <- "Morocco"
# years <- 1900:2026          # years without data are skipped
# operator_name <- NULL       # NULL = first operator of the database
# wpath <- path.expand(Sys.getenv("SSOD_DATA_DIR", "~/local/data/climate/ssod"))
# 
# country_prefix <- countrycode::countrycode(country, "country.name", "fips")  # "MO" for Morocco
# project_name <- sprintf("ssod_%s", country)
# action_description <- sprintf("SSOD %s %s", country, paste(range(years), collapse = "-"))
# country_prefix

## ----connection---------------------------------------------------------------
# con <- stdb_connect(env_file = Sys.getenv("STDB_ENV_FILE"))
# con
# 
# ## number of rows of each table before the insertion
# count_rows <- function(con) {
#   tables <- c("operator", "project", "provider", "action", "p", "variable", "attribute", "ts")
#   sapply(tables, function(it)
#     as.numeric(DBI::dbGetQuery(con, sprintf("SELECT count(*) AS n FROM %s", it))$n))
# }
# n_before <- count_rows(con)
# n_before

## ----registry-----------------------------------------------------------------
# ## provider
# providers <- get_providers(x = con)
# if (!("ssod" %in% providers$name)) {
#   con <- put_in_table(data.table(name = "ssod"), db = con, table_name = "provider")
#   providers <- get_providers(x = con)
# }
# ssod_provider_id <- providers$ID[providers$name == "ssod"]
# gsod_provider_id <- providers$ID[providers$name == "gsod"]
# 
# ## project
# projects <- get_projects(x = con)
# if (!(project_name %in% projects$name)) {
#   con <- put_in_table(data.table(name = project_name), db = con, table_name = "project")
# }
# 
# ## operator
# operators <- get_operators(x = con)
# operator_id <- if (is.null(operator_name)) min(operators$ID) else
#   operators$ID[operators$name == operator_name]
# operators[operators$ID == operator_id, ]
# 
# ## new action: project_id is found from the column "project_name"
# new_action <- data.table(description = action_description,
#                          timestamptz = Sys.time(),
#                          operator_id = operator_id,
#                          project_name = project_name)
# con <- put_in_table(new_action, db = con, table_name = "action")
# action_id <- attr(con, "inserted_id")
# get_action(x = con, ID = action_id)

## ----variables----------------------------------------------------------------
# new_variables <- data.table(
#   name = c("SNDP", "FRSHTT"),
#   description = c("Snow depth in millimetres to tenths. Missing = NA",
#                   paste("Present weather / occurrence flag (GSOD FRSHTT:",
#                         "Fog, Rain-Drizzle, Snow-Ice, Hail, Thunder, Tornado).",
#                         "value: numeric code; attrvalue: original string")),
#   provider_name = "gsod"
# )
# existing <- get_variable(x = con, provider_id = gsod_provider_id)$name
# new_variables <- new_variables[!(name %in% existing)]
# if (nrow(new_variables) > 0) {
#   con <- put_in_table(new_variables, db = con, table_name = "variable")
# }
# variables  <- get_variable(x = con, provider_id = gsod_provider_id)
# attributes <- get_attribute(x = con)
# variables[, .(ID, name)]
# attributes[, .(ID, name, variable_name)]

## ----download-functions-------------------------------------------------------
# library(httr)
# library(xml2)
# 
# base_url <- "https://www.ncei.noaa.gov/oa/synoptic-summary-of-the-day/"
# pause_seconds <- 0.1   # small delay between downloads, be nice to the server
# 
# ## S3 keys of the station files of a country for one year (with pagination)
# list_country_files_for_year <- function(year, country_prefix) {
#   prefix <- sprintf("v2/access/by-year/%d/csv/SSOD_%s", year, country_prefix)
#   keys <- character()
#   token <- NULL
#   repeat {
#     query <- list(`list-type` = "2", prefix = prefix)
#     if (!is.null(token)) query$`continuation-token` <- token
#     resp <- GET(base_url, query = query)
#     stop_for_status(resp)
#     doc <- read_xml(content(resp, as = "text", encoding = "UTF-8"))
#     xml_ns_strip(doc)
#     keys <- c(keys, xml_text(xml_find_all(doc, ".//Contents/Key")))
#     if (identical(xml_text(xml_find_first(doc, ".//IsTruncated")), "true")) {
#       token <- xml_text(xml_find_first(doc, ".//NextContinuationToken"))
#     } else {
#       break
#     }
#   }
#   keys
# }
# 
# ## same list from the local cache (when NCEI is not reachable)
# list_cached_files_for_year <- function(year, country_prefix, wpath) {
#   f <- list.files(file.path(wpath, "ssod_data", year),
#                   pattern = sprintf("^SSOD_%s.*\\.csv$", country_prefix))
#   if (length(f) == 0) return(character())
#   sprintf("v2/access/by-year/%d/csv/%s", year, f)
# }
# 
# ## download one file into <wpath>/ssod_data/<year>/ (if not cached) and read
# ## it with all the columns as character (station codes keep leading zeros)
# download_one <- function(key, year, wpath, overwrite = FALSE) {
#   dest_dir <- file.path(wpath, "ssod_data", year)
#   dir.create(dest_dir, showWarnings = FALSE, recursive = TRUE)
#   dest_file <- file.path(dest_dir, basename(key))
#   if (!file.exists(dest_file) || overwrite) {
#     resp <- tryCatch(GET(paste0(base_url, key)), error = function(e) NULL)
#     if (is.null(resp) || http_error(resp)) {
#       warning(sprintf("Failed to download %s - skipping", key))
#       return(NULL)
#     }
#     writeBin(content(resp, as = "raw"), dest_file)
#     Sys.sleep(pause_seconds)
#   }
#   tryCatch(fread(dest_file, colClasses = "character", encoding = "UTF-8"),
#            error = function(e) {
#              warning(sprintf("Failed to parse %s - skipping", key))
#              NULL
#            })
# }

## ----download-----------------------------------------------------------------
# all_data <- list()
# station_summary <- data.table(year = integer(), n_stations = integer())
# for (year in years) {
#   keys <- tryCatch(list_country_files_for_year(year, country_prefix),
#                    error = function(e) {
#                      message("Listing not reachable for ", year, ": local cache used")
#                      list_cached_files_for_year(year, country_prefix, wpath)
#                    })
#   if (length(keys) == 0) next
#   station_summary <- rbind(station_summary, data.table(year = year, n_stations = length(keys)))
#   for (key in keys) {
#     df <- download_one(key, year, wpath)
#     if (!is.null(df)) all_data[[length(all_data) + 1]] <- df
#   }
# }
# combined <- rbindlist(all_data, fill = TRUE)
# rm(all_data)
# 
# cat("Rows downloaded:", nrow(combined), "\n")
# station_summary

## ----lookup-------------------------------------------------------------------
# ssod2gsod <- c(
#   STATION = "STATION",
#   Station_name = "NAME",
#   DATE = "DATE",
#   LATITUDE = "LATITUDE",
#   LONGITUDE = "LONGITUDE",
#   ELEVATION = "ELEVATION",
#   mean_temperature = "TEMP",
#   mean_temperature_Measurement_Code = "TEMP_ATTRIBUTES",
#   mean_dew_point_temperature = "DEWP",
#   mean_dew_point_temperature_Measurement_Code = "DEWP_ATTRIBUTES",
#   mean_sea_level_pressure = "SLP",
#   mean_sea_level_pressure_Measurement_Code = "SLP_ATTRIBUTES",
#   mean_station_level_pressure = "STP",
#   mean_station_level_pressure_Measurement_Code = "STP_ATTRIBUTES",
#   mean_visibility = "VISIB",
#   mean_visibility_Measurement_Code = "VISIB_ATTRIBUTES",
#   mean_wind_speed = "WDSP",
#   mean_wind_speed_Measurement_Code = "WDSP_ATTRIBUTES",
#   max_wind_speed = "MXSPD",
#   max_wind_gust = "GUST",
#   max_temperature = "MAX",
#   max_temperature_Measurement_Code = "MAX_ATTRIBUTES",
#   min_temperature = "MIN",
#   min_temperature_Measurement_Code = "MIN_ATTRIBUTES",
#   total_precipitation = "PRCP",
#   total_precipitation_Measurement_Code = "PRCP_ATTRIBUTES",
#   snow_depth = "SNDP",
#   observed_pres_wx = "FRSHTT"
# )
# missing_columns <- setdiff(names(ssod2gsod), names(combined))
# if (length(missing_columns) > 0) message("Columns not found: ", paste(missing_columns, collapse = ", "))
# 
# w <- combined[, intersect(names(ssod2gsod), names(combined)), with = FALSE]
# setnames(w, ssod2gsod[names(w)])
# rm(combined)
# 
# w[, DATE := as.Date(substr(DATE, 1, 10))]
# num_cols <- intersect(c("LATITUDE", "LONGITUDE", "ELEVATION", variables$name), names(w))
# num_cols <- setdiff(num_cols, "FRSHTT")
# for (it in num_cols) {
#   v <- suppressWarnings(as.numeric(w[[it]]))
#   v[!is.na(v) & v <= -9999] <- NA
#   set(w, j = it, value = v)
# }
# w <- unique(w, by = c("STATION", "DATE"))
# str(w)

## ----stations-----------------------------------------------------------------
# library(sf)
# stations <- w[, .(NAME = NAME[1], LATITUDE = LATITUDE[1], LONGITUDE = LONGITUDE[1],
#                   ELEVATION = ELEVATION[1], BEGIN = min(DATE), END = max(DATE)),
#               by = STATION]
# stations <- stations[!is.na(LATITUDE) & !is.na(LONGITUDE)]
# stations[, `:=`(CTRY = country_prefix, COUNTRY_NAME = country,
#                 ISO2C = countrycode::countrycode(country, "country.name", "iso2c"),
#                 ISO3C = countrycode::countrycode(country, "country.name", "iso3c"))]
# 
# prefix <- "SSOD station: data through NCEI Synoptic Summary of the Day v2"
# stations$description <- purrr::pmap_chr(
#   stations[, .(STNID = STATION, NAME, CTRY, COUNTRY_NAME, ISO2C, ISO3C,
#                LATITUDE, LONGITUDE, ELEVATION, BEGIN, END)],
#   function(...) {
#     row <- list(...)
#     paste(c(prefix, paste(names(row), row, sep = " : ")), collapse = " ; ")
#   })
# stations[, code := sprintf("SSOD_%s", STATION)]
# stations[, name2 := sprintf("%s (%s - %s)", code, NAME, ISO2C)]
# stations[, provider_name := "ssod"]
# 
# ## stations already in the database
# p_ssod <- get_p(x = con, provider_id = ssod_provider_id)
# existing_codes <- sub(" .*$", "", p_ssod$name2)
# new_stations <- stations[!(code %in% existing_codes)]
# cat("Stations in the download:", nrow(stations),
#     "- already in the database:", nrow(stations) - nrow(new_stations),
#     "- new:", nrow(new_stations), "\n")
# 
# if (nrow(new_stations) > 0) {
#   new_p <- st_as_sf(new_stations[, .(name2, description, provider_name, LONGITUDE, LATITUDE)],
#                     coords = c("LONGITUDE", "LATITUDE"), crs = 4326)
#   con <- put_in_table(new_p, db = con, table_name = "p")
# }
# 
# ## all the SSOD stations of the database, with their p_id
# p_ssod <- get_p(x = con, provider_id = ssod_provider_id)
# p_ssod$code <- sub(" .*$", "", p_ssod$name2)
# p_ssod[, c("ID", "name2")]

## ----ts-long------------------------------------------------------------------
# id_cols <- c("STATION", "DATE")
# var_cols <- intersect(variables$name, names(w))
# att_cols <- intersect(attributes$name, names(w))
# 
# ## values
# ts_v <- melt(w[, c(id_cols, setdiff(var_cols, "FRSHTT")), with = FALSE],
#              id.vars = id_cols, variable.name = "variable", value.name = "value",
#              variable.factor = FALSE)
# if ("FRSHTT" %in% var_cols) {
#   ts_v <- rbind(ts_v, w[, .(STATION, DATE, variable = "FRSHTT",
#                             value = suppressWarnings(as.numeric(FRSHTT)))])
# }
# 
# ## attributes (measurement codes), linked to their variable
# ts_a <- melt(w[, c(id_cols, att_cols), with = FALSE],
#              id.vars = id_cols, variable.name = "attribute_name", value.name = "attrvalue",
#              variable.factor = FALSE)
# ts_a <- merge(ts_a, attributes[, .(attribute_id = ID, attribute_name = name, variable = variable_name)],
#               by = "attribute_name")
# ts_a[, attribute_name := NULL]
# if ("FRSHTT" %in% var_cols) {
#   ts_a <- rbind(ts_a, w[, .(STATION, DATE, attrvalue = FRSHTT,
#                             attribute_id = NA_integer_, variable = "FRSHTT")])
# }
# ts_a[trimws(attrvalue) == "", attrvalue := NA]
# 
# ts_new <- merge(ts_v, ts_a, by = c(id_cols, "variable"), all = TRUE)
# ts_new <- ts_new[!(is.na(value) & is.na(attrvalue))]
# 
# ## identifiers of the database
# ts_new <- merge(ts_new, variables[, .(variable = name, variable_id = ID)], by = "variable")
# ts_new <- merge(ts_new, as.data.table(st_drop_geometry(p_ssod))[, .(STATION = sub("^SSOD_", "", code), p_id = ID)],
#                 by = "STATION")
# ts_new[, `:=`(timestamptz = as.POSIXct(DATE, tz = "UTC"),
#               action_id = action_id,
#               year = as.integer(format(DATE, "%Y")))]
# ts_new <- ts_new[, .(attribute_id, variable_id, timestamptz, p_id, value, attrvalue, action_id, year)]
# cat("Rows to insert:", nrow(ts_new), "\n")
# head(ts_new)

## ----ts-insert----------------------------------------------------------------
# inserted <- data.table(year = integer(), rows = integer(), inserted = integer())
# for (yy in sort(unique(ts_new$year))) {
#   chunk <- ts_new[year == yy][, year := NULL]
#   con <- put_in_table(chunk, db = con, table_name = "ts", on_conflict = "nothing")
#   inserted <- rbind(inserted, data.table(year = yy, rows = nrow(chunk),
#                                          inserted = length(attr(con, "inserted_id"))))
# }
# inserted
# colSums(inserted[, .(rows, inserted)])
# 
# ## if this run added nothing (data already loaded), the new action is removed
# if (sum(inserted$inserted) == 0 && nrow(new_stations) == 0) {
#   DBI::dbExecute(con, sprintf("DELETE FROM action WHERE id = %d", action_id))
#   message("Nothing new to load: action ", action_id, " removed")
# }

## ----check-counts-------------------------------------------------------------
# n_after <- count_rows(con)
# data.frame(before = n_before, after = n_after, added = n_after - n_before)
# 
# DBI::dbGetQuery(con, sprintf("
#   SELECT p.name2, count(*) AS n_values,
#          sum(CASE WHEN t.action_id = %d THEN 1 ELSE 0 END) AS n_this_action,
#          count(DISTINCT t.variable_id) AS n_variables,
#          min(t.timestamptz)::date AS first_day, max(t.timestamptz)::date AS last_day
#   FROM ts t JOIN p ON p.id = t.p_id
#   WHERE p.provider_id = %d
#   GROUP BY p.name2 ORDER BY n_values DESC", action_id, ssod_provider_id))

## ----map, fig.height = 6------------------------------------------------------
# library(terra)
# if (requireNamespace("leaflet", quietly = TRUE)) {
#   plet(vect(p_ssod), cex = 10)
# } else {
#   plot(st_geometry(p_ssod), axes = TRUE)
# }

## ----prcp, fig.height = 4-----------------------------------------------------
# library(ggplot2)
# prcp <- get_ts(x = con, p_id = p_ssod$ID, get_variable_args = list(name = "PRCP"))
# best <- prcp[!is.na(value), .N, by = p_id][order(-N)]$p_id[1]
# prcp1 <- prcp[p_id == best]
# station_name <- p_ssod$name2[p_ssod$ID == best]
# 
# ggplot(prcp1, aes(x = timestamptz, y = value)) +
#   geom_col(width = 86400, colour = "steelblue") +
#   labs(title = station_name, x = NULL, y = "PRCP") +
#   theme_minimal()

## ----disconnect---------------------------------------------------------------
# DBI::dbDisconnect(con)

