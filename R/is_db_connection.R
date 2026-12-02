NULL
#' Is the database a DBI connection?
#'
#' @param x object, e.g. \code{\link{db}} or the result of
#'   \code{\link{stdb_connect}}.
#' @return \code{TRUE} if \code{x} is a \code{DBIConnection} (database
#'   backend), \code{FALSE} if it is an R object.
#' @export
#' @examples
#' data(db)
#' is_db_connection(db)
#'
is_db_connection <- function(x) inherits(x, "DBIConnection")
