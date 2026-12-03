NULL

#' Convert integer64 columns to R numbers
#'
#' Converts the \code{integer64} columns (PostgreSQL \code{bigint} read with
#' \code{RPostgres}) to R \code{integer}, as in the R object
#' \code{\link{db}}, or to \code{double} if some values exceed the range of
#' R integers. It does not need the \code{bit64} package.
#'
#' @param x a data frame or \code{data.table}.
#'
#' @return \code{x} without \code{integer64} columns.
#' @keywords internal
int64_to_r <- function(x) {
  for (it in names(x)) {
    v <- x[[it]]
    if (inherits(v, "integer64")) {
      vd <- as.numeric(v)
      if (all(is.na(vd) | abs(vd) <= .Machine$integer.max)) {
        x[[it]] <- as.integer(vd)
      } else {
        x[[it]] <- vd
      }
    }
  }
  x
}
