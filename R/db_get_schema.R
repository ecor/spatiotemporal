NULL

#' Table structure of a spatiotemporal database
#'
#' Database counterpart of the table structure used by
#' \code{\link{get_schema}}: for each table, the names and types of its
#' columns, with \code{id} renamed as \code{ID}.
#'
#' @param con a \code{DBIConnection}.
#' @param tables names of the tables. If \code{NULL}, the standard tables of
#'   the spatiotemporal schema present in the database.
#'
#' @return a named list of data frames of class \code{stdb_db_columns}, with
#'   columns \code{column} and \code{type}.
#' @keywords internal
#' @seealso \code{\link{get_schema}}
db_get_schema <- function(con, tables = NULL) {
  check_db_packages("DBI")
  if (is.null(tables)) {
    tables <- c("operator", "project", "provider", "action",
                "p", "variable", "ts", "attribute")
    tables <- tables[tables %in% db_tables(con)]
  }
  out <- list()
  for (it in tables) {
    types <- db_column_types(con, it)
    types$column_name <- ifelse(types$column_name == "id", "ID", types$column_name)
    out[[it]] <- structure(data.frame(column = types$column_name,
                            type = ifelse(types$data_type == "USER-DEFINED",
                                          types$udt_name, types$data_type)),
                           class = c("stdb_db_columns", "data.frame"))
  }
  out
}
