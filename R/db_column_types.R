NULL

#' Column types of a database table
#'
#' Reads name, type and nullability of the columns of a table in the current
#' schema from \code{information_schema.columns}. Used to cast the values
#' when writing and to check the foreign keys.
#'
#' @param con a \code{DBIConnection}.
#' @param table_name name of the table.
#'
#' @return a data frame with columns \code{column_name}, \code{data_type},
#'   \code{udt_name} and \code{is_nullable}, in the order of the table
#'   (no rows if the table does not exist).
#' @keywords internal
db_column_types <- function(con, table_name) {
  q <- sprintf(paste(
    "SELECT column_name, data_type, udt_name, is_nullable FROM information_schema.columns",
    "WHERE table_schema = current_schema() AND table_name = %s",
    "ORDER BY ordinal_position"), DBI::dbQuoteString(con, table_name))
  DBI::dbGetQuery(con, q)
}
