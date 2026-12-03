NULL

#' Spatial filter as EWKT geometry
#'
#' Converts the spatial selection of \code{\link{get_p}} into a single
#' geometry in EWKT format (EPSG:4326), used by PostGIS
#' \code{ST_Intersects} in \code{\link{db_get_table}}. Objects without a
#' coordinate reference system are assumed to be in EPSG:4326.
#'
#' @param p spatial selection: \code{sf}/\code{sfc} object, \code{bbox},
#'   or \code{terra} \code{SpatRaster}, \code{SpatVector} or
#'   \code{SpatExtent}.
#' @param crop logical. If \code{TRUE}, or if \code{p} is not an
#'   \code{sf}/\code{sfc} object, the bounding box of \code{p} is used;
#'   otherwise the union of its geometries.
#'
#' @return a character string (EWKT).
#' @keywords internal
#' @seealso \code{\link{get_p}}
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
