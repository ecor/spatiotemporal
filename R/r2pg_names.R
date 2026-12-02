NULL
## nomi R -> nomi PostgreSQL ("ID" -> "id") in nomi di colonna e filtri
r2pg_names <- function(x) {
  x[x == "ID"] <- "id"
  x
}
