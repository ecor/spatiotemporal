NULL
## ---------------------------------------------------------- import / export

#' Create the spatiotemporal schema in a PostgreSQL database
#'
#' Runs the SQL script \code{docker/initdb/20_schema.sql} shipped with the
#' package (the same used by the Docker image) on an empty database.
#'
#' @param con a \code{DBIConnection} (see \code{\link{stdb_connect}}).
#' @param timescaledb logical. If \code{TRUE} \code{ts} becomes a TimescaleDB
#'   hypertable. If \code{NA} (default) TimescaleDB is used only if the
#'   extension is available on the server; if \code{FALSE} \code{ts} is a
#'   plain PostgreSQL table (PostGIS is always required).
#' @param schema_file SQL file with the schema.
#'
#' @return \code{con}, invisibly.
#' @export
#' @seealso \code{\link{write_db_to_postgres}}
#'
stdb_create_schema <- function(con, timescaledb = NA,
                               schema_file = system.file("docker/initdb/20_schema.sql",
                                                         package = "spatiotemporal")) {
  check_db_packages("DBI")
  if (!file.exists(schema_file)) stop("Schema file not found: ", schema_file)
  if (is.na(timescaledb)) {
    timescaledb <- nrow(DBI::dbGetQuery(con,
      "SELECT 1 FROM pg_available_extensions WHERE name = 'timescaledb'")) > 0
  }
  sql <- readLines(schema_file, warn = FALSE)
  sql <- sub("--.*$", "", sql)
  sql <- paste(sql, collapse = "\n")
  stmts <- trimws(strsplit(sql, ";[[:space:]]*\n")[[1]])
  stmts <- stmts[nchar(stmts) > 0]
  if (!timescaledb) {
    stmts <- stmts[!grepl("timescaledb|create_hypertable", stmts, ignore.case = TRUE)]
  }
  for (s in stmts) DBI::dbExecute(con, s)
  invisible(con)
}
