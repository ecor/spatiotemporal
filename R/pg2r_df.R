NULL
## nomi PostgreSQL -> nomi R
pg2r_df <- function(x) {
  names(x)[names(x) == "id"] <- "ID"
  x
}
