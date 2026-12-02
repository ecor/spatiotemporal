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
NULL
#' Read a \code{.env} file
#'
#' Reads a file of \code{KEY=VALUE} lines, like the \code{.env} file of
#' \code{inst/docker/docker-compose.yml}. Empty lines and comments (\code{#})
#' are ignored, surrounding quotes are removed. Variables are NOT added to the
#' environment of the R session.
#'
#' @param file path of the file.
#' @return a named list of character strings.
#' @export
#' @seealso \code{\link{stdb_connect}}
#' @examples
#' f <- tempfile()
#' writeLines(c("# comment", "POSTGRES_USER=ecor", "POSTGRES_PASSWORD='secret'"), f)
#' read_env_file(f)
#'
read_env_file <- function(file) {
  file <- path.expand(file)
  if (!file.exists(file)) stop("File not found: ", file)
  l <- trimws(readLines(file, warn = FALSE))
  l <- l[nchar(l) > 0 & !startsWith(l, "#")]
  l <- sub("^export[[:space:]]+", "", l)
  l <- l[grepl("=", l, fixed = TRUE)]
  key <- trimws(sub("=.*$", "", l))
  val <- trimws(sub("^[^=]*=", "", l))
  quoted <- grepl("^([\"\']).*\\1$", val)
  val[quoted] <- substr(val[quoted], 2, nchar(val[quoted]) - 1)
  val[!quoted] <- trimws(sub("[[:space:]]+#.*$", "", val[!quoted]))
  out <- as.list(val)
  names(out) <- key
  out
}
