NULL

#' Insert rows into a spatiotemporal database
#'
#' Database counterpart of \code{\link{put_in_table}}. Missing foreign keys
#' (\code{<table>_id}) are found from the columns \code{<table>_<field>} of
#' \code{x} (e.g. \code{provider_name} gives \code{provider_id}); lookup
#' values not found and \code{NA} in non-nullable foreign keys raise an
#' error. The rows are then inserted with \code{\link{db_insert}}.
#'
#' @param x data frame, \code{data.table} or \code{sf} object with the rows.
#' @param con a \code{DBIConnection}.
#' @param table_name name of the table.
#' @param sf logical, not used (kept for consistency with
#'   \code{\link{put_in_table}}).
#' @param on_conflict \code{"error"} or \code{"nothing"}, see
#'   \code{\link{db_insert}}.
#'
#' @return \code{con}, with the identifiers of the inserted rows in
#'   \code{attr(con, "inserted_id")}.
#' @keywords internal
#' @seealso \code{\link{put_in_table}}
db_put_in_table <- function(x, con, table_name = "provider", sf = FALSE,
                            on_conflict = "error") {
  check_db_packages()
  types <- db_column_types(con, table_name)
  if (nrow(types) == 0) stop("Table '", table_name, "' not found in the database.")
  fields <- types$column_name
  ntables <- db_tables(con)

  if (!inherits(x, "sf")) x <- as.data.frame(x)

  ## chiavi esterne mancanti: si ricavano dalle colonne "<tabella>_<campo>"
  ## (es. provider_name -> provider_id), come nella versione R.
  fk <- fields[grepl("_id$", fields)]
  fk <- fk[sub("_id$", "", fk) %in% ntables]
  fk_missing <- fk[!(fk %in% names(x))]
  for (fkc in fk_missing) {
    namez <- sub("_id$", "", fkc)
    prefix <- paste0(namez, "_")
    xcols <- names(x)[startsWith(names(x), prefix)]
    if (length(xcols) == 0) next
    ot <- db_get_table(con, table_name = namez, data.table = FALSE, sf = FALSE)
    if (inherits(ot, "sf")) ot <- sf::st_drop_geometry(ot)
    ot <- as.data.frame(ot)
    ot$geometry <- NULL
    names(ot)[names(ot) == "ID"] <- "id"
    names(ot) <- paste(namez, names(ot), sep = "_")
    ot <- ot[, names(ot) %in% c(xcols, fkc), drop = FALSE]
    by <- intersect(xcols, names(ot))
    x <- dplyr::left_join(x, ot, by = by)
    ## valori di ricerca forniti ma non trovati (es. provider_name inesistente)
    xx <- as.data.frame(if (inherits(x, "sf")) sf::st_drop_geometry(x) else x)
    given <- rowSums(!is.na(xx[, by, drop = FALSE])) > 0
    if (any(given & is.na(xx[[fkc]]))) {
      stop("Values of ", paste(by, collapse = ", "), " not found in table '", namez, "'.")
    }
  }

  ## controllo chiavi esterne: NA ammessi solo dove la colonna accetta NULL
  ## (es. ts.attribute_id per variabili senza attributo)
  fk_notnull <- types$column_name[types$is_nullable == "NO"]
  fk_present <- intersect(intersect(fk, fk_notnull), names(x))
  if (length(fk_present) > 0) {
    xx <- if (inherits(x, "sf")) sf::st_drop_geometry(x) else x
    if (any(is.na(as.data.frame(xx)[, fk_present]))) {
      stop("foreing and/or primary keys (id) cannot be NA!")
    }
  }

  ids <- db_insert(con, x, table_name = table_name, keep_id = FALSE,
                   on_conflict = on_conflict)
  attr(con, "inserted_id") <- ids
  con
}
