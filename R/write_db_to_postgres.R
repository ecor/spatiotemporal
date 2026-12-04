NULL
#' Write a spatiotemporal R database (e.g. \code{db}) into PostgreSQL
#'
#' Copies all the tables of an R object with the schema of \code{\link{db}}
#' into a PostgreSQL/PostGIS(/TimescaleDB) database, keeping the
#' identifiers (\code{ID}). Afterwards, the connection can be used in place
#' of the R object in all the functions of the package.
#'
#' For very large \code{ts} tables, the CSV loading of the Docker image
#' (\code{inst/docker}) is faster.
#'
#' @param db R object with the tables, like \code{\link{db}}.
#' @param con a \code{DBIConnection} (see \code{\link{stdb_connect}}).
#' @param create_schema logical. If \code{TRUE} the schema is created first
#'   with \code{\link{stdb_create_schema}} (the database must be empty).
#' @param timescaledb see \code{\link{stdb_create_schema}}.
#' @param tables names of the tables to write, in order of dependency.
#' @param chunk_size number of rows of \code{ts} written per transaction.
#' @param verbose logical.
#'
#' @return \code{con}, invisibly.
#' @export
#' @seealso \code{\link{read_db_from_postgres}}, \code{\link{stdb_refresh_summaries}}
#'
#' @examples
#' \dontrun{
#' data(db)
#' con <- stdb_connect(dbname = "spatiotemporal")
#' write_db_to_postgres(db, con)
#' get_ts(x = con, p_id = 49, variable_id = 7)
#' }
#'
write_db_to_postgres <- function(db, con, create_schema = TRUE, timescaledb = NA,
                                 tables = c("operator", "project", "provider", "action",
                                            "variable", "attribute", "p", "ts"),
                                 chunk_size = 1e6, verbose = TRUE) {
  check_db_packages("DBI")
  if (create_schema) stdb_create_schema(con, timescaledb = timescaledb)
  tables <- intersect(tables, names(db))
  for (it in tables) {
    t <- db[[it]]
    n <- nrow(t)
    if (verbose) message(sprintf("%-10s %10d rows", it, n))
    if (n == 0) next
    starts <- seq(1, n, by = chunk_size)
    for (s in starts) {
      idx <- s:min(n, s + chunk_size - 1)
      DBI::dbWithTransaction(con, db_insert(con, t[idx, ], it, keep_id = TRUE))
    }
    ## allinea la sequenza/identity della chiave primaria
    seq_name <- DBI::dbGetQuery(con, sprintf("SELECT pg_get_serial_sequence(%s, 'id') AS s",
                                             DBI::dbQuoteString(con, it)))$s
    if (it == "ts" && is.na(seq_name)) seq_name <- "ts_id_seq"
    if (!is.na(seq_name)) {
      DBI::dbGetQuery(con, sprintf(
        "SELECT setval(%s, COALESCE((SELECT max(id) FROM %s), 0) + 1, false)",
        DBI::dbQuoteString(con, seq_name), DBI::dbQuoteIdentifier(con, it)))
    }
  }
  DBI::dbExecute(con, "ANALYZE")
  ## summary tables used by the HoloViz app (inst/holoviz-bd)
  stdb_refresh_summaries(con, verbose = verbose)
  invisible(con)
}
