NULL

#' Read a table from a spatiotemporal database
#'
#' Database counterpart of \code{\link{get_table}}. The filters are translated
#' into SQL with \code{dbplyr} and executed by the database; the optional
#' spatial filter uses PostGIS \code{ST_Intersects}. Only the selected rows
#' are transferred to R. Column \code{id} is returned as \code{ID}, the
#' geometry as column \code{geometry} (EPSG:4326) and \code{bigint} columns as
#' R integers.
#'
#' @param con a \code{DBIConnection}.
#' @param table_name name of the table.
#' @param vfilter character vector of conditions written as R/dplyr
#'   expressions (e.g. \code{"p_id==49 & value > 20"}); \code{ID} can be used
#'   for \code{id}.
#' @param data.table logical. If \code{TRUE} the result is a
#'   \code{data.table}.
#' @param sf logical. If \code{TRUE} and the table has a geometry column,
#'   the result is an \code{sf} object.
#' @param further_args named list of filters \code{column = values}
#'   (rows with \code{column} in \code{values}), as the \code{...} of
#'   \code{\link{get_table}}.
#' @param spatial_ewkt optional geometry in EWKT format (see
#'   \code{\link{spatial_filter_ewkt}}): only the rows whose geometry
#'   intersects it are returned.
#' @param verbose logical. If \code{TRUE} the SQL query is printed.
#'
#' @return a \code{data.table}, \code{sf} or data frame.
#' @keywords internal
#' @seealso \code{\link{get_table}}, \code{\link{get_p}}
db_get_table <- function(con, table_name = "ts", vfilter = NULL,
                         data.table = (table_name != "p"),
                         sf = (table_name == "p"),
                         further_args = list(), spatial_ewkt = NULL,
                         verbose = FALSE) {
  check_db_packages()
  tcols <- db_column_types(con, table_name)$column_name
  if (length(tcols) == 0) stop("Table '", table_name, "' not found in the database.")
  out <- dplyr::tbl(con, table_name, vars = tcols)

  if (length(vfilter) > 0) for (i in seq_along(vfilter)) {
    condition <- r2pg_filter(vfilter[[i]])
    out <- out |> dplyr::filter(!!rlang::parse_expr(condition))
  }

  lfargs <- sapply(further_args, length)
  further_args <- further_args[which(lfargs > 0)]
  if (length(further_args) > 0) {
    names(further_args) <- r2pg_names(names(further_args))
    for (it in names(further_args)) {
      values <- suppressWarnings(as.numeric(further_args[[it]]))
      if (any(is.na(values) & !is.na(further_args[[it]]))) values <- further_args[[it]]
      values <- unique(values)
      out <- out |> dplyr::filter(!!rlang::sym(it) %in% !!values)
    }
  }

  geom_cols <- db_geometry_columns(con, table_name)
  sql <- dbplyr::sql_render(out)

  if (length(geom_cols) > 0) {
    gcol <- geom_cols[1]
    qgcol <- DBI::dbQuoteIdentifier(con, gcol)
    where <- ""
    if (!is.null(spatial_ewkt)) {
      where <- sprintf("WHERE ST_Intersects(q.%s, ST_GeomFromEWKT(%s))",
                       qgcol, DBI::dbQuoteString(con, spatial_ewkt))
    }
    ## la colonna geometrica viaggia come EWKB esadecimale (indipendente dal driver)
    ocols <- setdiff(tcols, gcol)
    ocols <- paste(paste0("q.", DBI::dbQuoteIdentifier(con, ocols)), collapse = ", ")
    sql <- sprintf(
      "SELECT %s, encode(ST_AsEWKB(q.%s), 'hex') AS stdb_geom_hex__ FROM (%s) q %s",
      ocols, qgcol, sql, where)
  } else if (!is.null(spatial_ewkt)) {
    stop("Table '", table_name, "' has no geometry column: spatial filter not possible.")
  }
  if (verbose) message(sql)

  res <- DBI::dbGetQuery(con, sql)
  res <- pg2r_df(res)
  res <- int64_to_r(res)

  if (length(geom_cols) > 0) {
    hex <- res$stdb_geom_hex__
    res$stdb_geom_hex__ <- NULL
    geometry <- sf::st_as_sfc(structure(as.list(hex), class = "WKB"), EWKB = TRUE)
    if (is.na(sf::st_crs(geometry))) sf::st_crs(geometry) <- 4326
    if (sf) {
      res$geometry <- geometry
      return(sf::st_as_sf(res, sf_column_name = "geometry"))
    }
    res$geometry <- geometry
  }

  if (data.table) {
    res <- data.table::as.data.table(res)
  } else if (sf) {
    res <- sf::st_as_sf(res)
  }
  res
}
