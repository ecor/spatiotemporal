NULL

#' PostgreSQL column names to R names
#'
#' Renames column \code{id} (PostgreSQL) as \code{ID} (R object
#' \code{\link{db}}).
#'
#' @param x a data frame.
#'
#' @return \code{x} with the renamed column.
#' @keywords internal
#' @seealso \code{\link{r2pg_names}}
pg2r_df <- function(x) {
  names(x)[names(x) == "id"] <- "ID"
  x
}
