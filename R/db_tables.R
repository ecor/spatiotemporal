NULL
## elenco tabelle e viste dello schema corrente
db_tables <- function(con) {
  DBI::dbGetQuery(con, paste(
    "SELECT table_name FROM information_schema.tables",
    "WHERE table_schema = current_schema()"))$table_name
}
