NULL

#' Insert rows into a database table
#'
#' Low-level insertion used by \code{\link{put_in_table}} and
#' \code{\link{write_db_to_postgres}}. The rows are written into a temporary
#' table as text and copied into \code{table_name} with
#' \code{INSERT ... SELECT}, casting each column to the type of the database;
#' \code{sf} geometries are transformed to EPSG:4326 and written with
#' \code{ST_GeomFromEWKT}. Columns of \code{x} not in the table are ignored.
#'
#' @param con a \code{DBIConnection}.
#' @param x data frame, \code{data.table} or \code{sf} object with the rows.
#' @param table_name name of the table.
#' @param keep_id logical. If \code{TRUE} the identifiers of \code{x}
#'   (\code{ID}/\code{id}) are written, otherwise they are assigned by the
#'   database.
#' @param on_conflict \code{"error"} or \code{"nothing"}
#'   (\code{ON CONFLICT DO NOTHING}: rows violating a unique constraint are
#'   skipped).
#'
#' @return integer vector with the identifiers of the inserted rows (empty if
#'   the table has no \code{id} column). Errors if the insertion fails.
#' @keywords internal
#' @seealso \code{\link{put_in_table}}
db_insert <- function(con, x, table_name, keep_id = FALSE, on_conflict = "error") {
  types <- db_column_types(con, table_name)
  if (nrow(types) == 0) stop("Table '", table_name, "' not found in the database.")
  geom_cols <- types$column_name[types$udt_name == "geometry"]

  if (inherits(x, "sf")) {
    x <- sf::st_transform(x, 4326)
    ewkt <- sf::st_as_text(sf::st_geometry(x), EWKT = TRUE)
    x <- sf::st_drop_geometry(x)
    if (length(geom_cols) == 0) stop("Table '", table_name, "' has no geometry column.")
    x[[geom_cols[1]]] <- ewkt
  }
  x <- as.data.frame(x)
  names(x) <- r2pg_names(names(x))
  if (!keep_id) x$id <- NULL
  cols <- intersect(types$column_name, names(x))
  if (length(cols) == 0) stop("No column of x matches table '", table_name, "'.")
  x <- x[, cols, drop = FALSE]
  for (it in cols) x[[it]] <- to_pg_text(x[[it]])

  tmp <- paste0("stdb_tmp_", table_name, "_", paste(sample(letters, 8), collapse = ""))
  DBI::dbWriteTable(con, tmp, x, temporary = TRUE, overwrite = TRUE, row.names = FALSE)
  on.exit(try(DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s",
                                          DBI::dbQuoteIdentifier(con, tmp))),
              silent = TRUE), add = TRUE)

  sel <- sapply(cols, function(it) {
    qi <- DBI::dbQuoteIdentifier(con, it)
    udt <- types$udt_name[types$column_name == it]
    if (udt == "geometry") {
      sprintf("ST_GeomFromEWKT(%s)", qi)
    } else {
      dtype <- types$data_type[types$column_name == it]
      if (dtype == "USER-DEFINED") dtype <- udt
      sprintf("CAST(%s AS %s)", qi, dtype)
    }
  })
  qcols <- paste(DBI::dbQuoteIdentifier(con, cols), collapse = ", ")
  returning <- if ("id" %in% types$column_name) " RETURNING id" else ""
  if (identical(on_conflict, "nothing")) returning <- paste0(" ON CONFLICT DO NOTHING", returning)
  sql <- sprintf("INSERT INTO %s (%s) SELECT %s FROM %s%s",
                 DBI::dbQuoteIdentifier(con, table_name), qcols,
                 paste(sel, collapse = ", "),
                 DBI::dbQuoteIdentifier(con, tmp), returning)
  ## alcuni driver (RPostgreSQL) segnalano un INSERT fallito solo con un
  ## warning: qui diventa un errore
  run <- function(expr) withCallingHandlers(expr, warning = function(w) {
    if (grepl("could not|error", conditionMessage(w), ignore.case = TRUE)) {
      stop("INSERT into '", table_name, "' failed: ", conditionMessage(w), call. = FALSE)
    }
  })
  if ("id" %in% types$column_name) {
    res <- run(DBI::dbGetQuery(con, sql))
    if (is.null(res)) stop("INSERT into '", table_name, "' failed.")
    ids <- int64_to_r(res)$id
  } else {
    run(DBI::dbExecute(con, sql))
    ids <- integer(0)
  }
  ids
}
