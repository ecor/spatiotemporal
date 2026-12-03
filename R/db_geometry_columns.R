NULL

#' Geometry columns of a database table
#'
#' Reads the names of the PostGIS geometry columns of a table in the current
#' schema (view \code{geometry_columns}).
#'
#' @param con a \code{DBIConnection}.
#' @param table_name name of the table.
#'
#' @return a character vector, empty if the table has no geometry column or
#'   PostGIS is not available.
#' @keywords internal
db_geometry_columns <- function(con, table_name) {
  q <- sprintf(
    "SELECT f_geometry_column FROM geometry_columns WHERE f_table_schema = current_schema() AND f_table_name = %s",
    DBI::dbQuoteString(con, table_name))
  out <- tryCatch(DBI::dbGetQuery(con, q)[[1]], error = function(e) character(0))
  as.character(out)
}
