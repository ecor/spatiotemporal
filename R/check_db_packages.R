NULL

#' Check the packages needed by the database backend
#'
#' Stops with an informative message if any of the packages needed by the
#' PostgreSQL backend is not installed.
#'
#' @param pkgs character vector of package names.
#'
#' @return \code{TRUE}, invisibly, if all the packages are installed.
#' @keywords internal
check_db_packages <- function(pkgs = c("DBI", "dbplyr")) {
  miss <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
  if (length(miss)) {
    stop("The database backend needs the package(s): ",
         paste(miss, collapse = ", "), ". Please install them.")
  }
  invisible(TRUE)
}
