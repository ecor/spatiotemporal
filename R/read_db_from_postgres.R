NULL
## =============================================================================
## Backend PostgreSQL / PostGIS / TimescaleDB per spatiotemporal
##
## In tutte le funzioni del pacchetto l'argomento `x` (o `db`) puo' essere:
##   - un oggetto R (lista di tabelle, come data(db));
##   - una connessione DBI (DBIConnection) a un database PostgreSQL che usa
##     lo schema di inst/docker/initdb/20_schema.sql.
##
## Convenzioni tra i due backend:
##   - in R la chiave primaria si chiama "ID", in PostgreSQL "id": la
##     conversione e' automatica in lettura, scrittura e nei filtri;
##   - la geometria della tabella p si chiama "geometry" in R e "geom" in
##     PostgreSQL (EPSG:4326);
##   - i filtri (argomento vfilter e argomenti ...) sono tradotti in SQL con
##     dbplyr ed eseguiti dal database: in R arrivano solo le righe richieste.
## =============================================================================

#' Read a spatiotemporal PostgreSQL database into an R object
#'
#' The inverse of \code{\link{write_db_to_postgres}}: returns a list of
#' tables with the same structure as \code{\link{db}}.
#'
#' @param con a \code{DBIConnection} (see \code{\link{stdb_connect}}).
#' @param tables names of the tables to read.
#'
#' @return a list of \code{data.table} objects (and a \code{sf} object for
#'   \code{p}).
#' @export
#'
read_db_from_postgres <- function(con, tables = c("operator", "project", "provider",
                                                  "action", "p", "variable", "ts",
                                                  "attribute")) {
  tables <- intersect(tables, db_tables(con))
  out <- lapply(tables, function(it) get_table(con, table_name = it))
  names(out) <- tables
  out
}
