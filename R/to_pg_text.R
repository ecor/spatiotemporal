NULL
## valori R -> testo accettato da PostgreSQL (per i cast lato server)
to_pg_text <- function(v) {
  if (inherits(v, "POSIXt")) {
    out <- format(as.POSIXct(v), "%Y-%m-%d %H:%M:%OS6+00", tz = "UTC")
    out[is.na(v)] <- NA
    return(out)
  }
  if (inherits(v, "Date")) return(ifelse(is.na(v), NA, format(v)))
  if (is.factor(v)) return(as.character(v))
  if (is.logical(v)) return(ifelse(is.na(v), NA, ifelse(v, "true", "false")))
  if (is.numeric(v)) {
    out <- format(v, scientific = FALSE, trim = TRUE, digits = 15)
    out[is.na(v)] <- NA
    return(out)
  }
  as.character(v)
}
