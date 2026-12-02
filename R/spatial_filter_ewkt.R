NULL

## filtro spaziale (sf, sfc, SpatRaster, SpatVector, bbox...) -> EWKT EPSG:4326
spatial_filter_ewkt <- function(p, crop = FALSE) {
  if (inherits(p, c("sf", "sfc")) && !crop) {
    g <- p |> sf::st_as_sf() |> sf::st_geometry() |> sf::st_union()
  } else {
    if (inherits(p, c("SpatRaster", "SpatVector", "SpatExtent"))) {
      if (!requireNamespace("terra", quietly = TRUE)) stop("Package 'terra' needed.")
      if (inherits(p, "SpatExtent")) {
        e <- as.vector(p)
        crs <- sf::NA_crs_
      } else {
        e <- as.vector(terra::ext(p))
        crs <- sf::st_crs(terra::crs(p))
      }
      bb <- sf::st_bbox(c(xmin = e[["xmin"]], ymin = e[["ymin"]],
                          xmax = e[["xmax"]], ymax = e[["ymax"]]), crs = crs)
    } else {
      bb <- sf::st_bbox(p)
    }
    g <- sf::st_as_sfc(bb)
  }
  if (is.na(sf::st_crs(g))) sf::st_crs(g) <- 4326
  g <- sf::st_transform(g, 4326)
  sf::st_as_text(g, EWKT = TRUE)
}
