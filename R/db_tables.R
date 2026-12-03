NULL

#' Tables of a database
#'
#' Names of the tables and views of the current schema
#' (\code{information_schema.tables}).
#'
#' @param con a \code{DBIConnection}.
#'
#' @return a character vector.
#' @keywords internal
db_tables <- function(con) {
  DBI::dbGetQuery(con, paste(
    "SELECT table_name FROM information_schema.tables",
    "WHERE table_schema = current_schema()"))$table_name
}
