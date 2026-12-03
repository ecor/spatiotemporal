NULL

#' R filter expressions to PostgreSQL names
#'
#' Replaces the whole word \code{ID} with \code{id} in filter expressions
#' (argument \code{vfilter} of \code{\link{get_table}}).
#'
#' @param x character vector of expressions.
#'
#' @return the modified character vector.
#' @keywords internal
#' @seealso \code{\link{r2pg_names}}
r2pg_filter <- function(x) gsub("\\bID\\b", "id", x, perl = TRUE)
