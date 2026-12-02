NULL
## bigint (integer64 con RPostgres) -> integer di R se i valori ci stanno,
## altrimenti double: stessi tipi dell'oggetto R db, senza dipendere da bit64
int64_to_r <- function(x) {
  for (it in names(x)) {
    v <- x[[it]]
    if (inherits(v, "integer64")) {
      vd <- as.numeric(v)
      if (all(is.na(vd) | abs(vd) <= .Machine$integer.max)) {
        x[[it]] <- as.integer(vd)
      } else {
        x[[it]] <- vd
      }
    }
  }
  x
}
