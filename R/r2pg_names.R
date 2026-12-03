NULL

#' R column names to PostgreSQL names
#'
#' Replaces \code{ID} (R object \code{\link{db}}) with \code{id}
#' (PostgreSQL) in a vector of column names.
#'
#' @param x character vector of column names.
#'
#' @return the modified character vector.
#' @keywords internal
#' @seealso \code{\link{pg2r_df}}, \code{\link{r2pg_filter}}
r2pg_names <- function(x) {
  x[x == "ID"] <- "id"
  x
}
