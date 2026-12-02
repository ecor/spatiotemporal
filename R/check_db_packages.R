NULL

check_db_packages <- function(pkgs = c("DBI", "dbplyr")) {
  miss <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
  if (length(miss)) {
    stop("The database backend needs the package(s): ",
         paste(miss, collapse = ", "), ". Please install them.")
  }
  invisible(TRUE)
}
