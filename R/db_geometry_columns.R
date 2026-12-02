NULL
## colonne geometriche di una tabella (PostGIS)
db_geometry_columns <- function(con, table_name) {
  q <- sprintf(
    "SELECT f_geometry_column FROM geometry_columns WHERE f_table_schema = current_schema() AND f_table_name = %s",
    DBI::dbQuoteString(con, table_name))
  out <- tryCatch(DBI::dbGetQuery(con, q)[[1]], error = function(e) character(0))
  as.character(out)
}
