NULL

#' Create or refresh the summary tables of a spatiotemporal database
#'
#' Creates (if missing) and refreshes the materialized views
#' \code{ts_summary_availability} (values per variable, station and year) and
#' \code{ts_summary_attrvalue} (rows per variable and \code{attrvalue}),
#' defined in \code{docker/initdb/40_summaries.sql}. They let the HoloViz app
#' (\code{inst/holoviz-bd}) start in a few seconds even with hundreds of
#' millions of rows in \code{ts}.
#'
#' The views are not updated automatically: call this function after loading
#' new data (e.g. after \code{\link{put_in_table}} on table \code{ts});
#' \code{\link{write_db_to_postgres}} calls it at the end.
#'
#' @param con a \code{DBIConnection} (see \code{\link{stdb_connect}}).
#' @param concurrently logical. If \code{TRUE} (default) existing views are
#'   refreshed with \code{REFRESH MATERIALIZED VIEW CONCURRENTLY}: slower, but
#'   the views can be read (e.g. by the app) during the refresh.
#' @param summaries_file SQL file with the definitions of the views.
#' @param verbose logical.
#'
#' @return \code{con}, invisibly.
#' @export
#' @seealso \code{\link{write_db_to_postgres}}
#'
#' @examples
#' \dontrun{
#' con <- stdb_connect(env_file = "~/local/rpackages/jrc/spatiotemporal/inst/docker/.env")
#' stdb_refresh_summaries(con)
#' DBI::dbDisconnect(con)
#' }
#'
stdb_refresh_summaries <- function(con, concurrently = TRUE,
                                   summaries_file = system.file("docker/initdb/40_summaries.sql",
                                                                package = "spatiotemporal"),
                                   verbose = TRUE) {
  check_db_packages("DBI")
  if (!file.exists(summaries_file)) stop("SQL file not found: ", summaries_file)
  views <- c("ts_summary_availability", "ts_summary_attrvalue")
  existing <- DBI::dbGetQuery(con, paste(
    "SELECT matviewname FROM pg_matviews WHERE schemaname = current_schema()"))$matviewname

  ## existing views: refresh
  for (v in intersect(views, existing)) {
    t0 <- Sys.time()
    DBI::dbExecute(con, sprintf("REFRESH MATERIALIZED VIEW %s%s",
                                if (concurrently) "CONCURRENTLY " else "", v))
    if (verbose) message(sprintf("%s refreshed in %.1f s", v,
                                 as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }

  ## missing views: create (WITH DATA, i.e. already computed)
  if (length(setdiff(views, existing)) > 0) {
    t0 <- Sys.time()
    sql <- readLines(summaries_file, warn = FALSE)
    sql <- sub("--.*$", "", sql)
    stmts <- trimws(strsplit(paste(sql, collapse = "\n"), ";[[:space:]]*\n")[[1]])
    stmts <- stmts[nchar(stmts) > 0]
    for (s in stmts) DBI::dbExecute(con, s)
    if (verbose) message(sprintf("%s created in %.1f s",
                                 paste(setdiff(views, existing), collapse = ", "),
                                 as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
  invisible(con)
}
