NULL
## tipi delle colonne (per i cast in scrittura)
db_column_types <- function(con, table_name) {
  q <- sprintf(paste(
    "SELECT column_name, data_type, udt_name, is_nullable FROM information_schema.columns",
    "WHERE table_schema = current_schema() AND table_name = %s",
    "ORDER BY ordinal_position"), DBI::dbQuoteString(con, table_name))
  DBI::dbGetQuery(con, q)
}
