NULL

#' Read a spatiotemporal PostgreSQL database into an R object
#'
#' The inverse of \code{\link{write_db_to_postgres}}: returns a list of
#' tables with the same structure as \code{\link{db}}.
#'
#' @param con a \code{DBIConnection} (see \code{\link{stdb_connect}}).
#' @param tables names of the tables to read.
#'
#' @return a list of \code{data.table} objects (and a \code{sf} object for
#'   \code{p}).
#' @export
#'
read_db_from_postgres <- function(con, tables = c("operator", "project", "provider",
                                                  "action", "p", "variable", "ts",
                                                  "attribute")) {
  tables <- intersect(tables, db_tables(con))
  out <- lapply(tables, function(it) get_table(con, table_name = it))
  names(out) <- tables
  out
}
