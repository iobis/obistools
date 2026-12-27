#' Check which points are located on land.
#'
#' @param data The data frame.
#' @param land Land polygons as an sf object or SpatVector. Offline checks
#'   transform WGS84 observation coordinates to the CRS of the polygons
#'   when specified. The default uses simplified land polygons from OSM.
#'   This parameter is ignored when \code{offline = FALSE}.
#' @param report If TRUE, errors are returned instead of records.
#' @param buffer Set how far inland points are still to be deemed valid (in meters).
#' @param offline If TRUE, a local simplified shoreline is used, otherwise an
#'   OBIS webservice is used. The default value is \code{FALSE}.
#'
#' @return Errors or problematic records.
#' @examples
#' \dontrun{
#' report <- check_onland(abra, report = TRUE, buffer = 100)
#' print(report)
#' # plot records on land with 100 meter buffer
#' plot_map_leaflet(abra[report$row,], popup = "id")
#' # filter records not on land
#' ok <- abra[-1 * report$row,]
#' ok <- check_onland(abra, report = FALSE, buffer = 100)
#' print(nrow(ok))
#' }
#' @seealso \code{\link{check_depth}} \code{\link{lookup_xy}}
#' @export
check_onland <- function(data, land = NULL, report = FALSE, buffer = 0, offline = FALSE) {
  errors <- check_lonlat(data, report)
  if (NROW(errors) > 0 && report) {
    return(errors)
  }
  if(!is.null(land) && !offline) warning("The land parameter is not supported when offline = FALSE")
  if (buffer !=0 && offline) warning("The buffer parameter is not supported when offline = TRUE")

  if (offline && is.null(land)) {
    cache_dir <- rappdirs::user_cache_dir("obistools")
    landpath <- file.path(cache_dir, 'land.gpkg')
    if(!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
    if (!file.exists(landpath)) {
      utils::download.file("https://obis-resources.s3.amazonaws.com/land.gpkg", landpath, mode = "wb")
    }
    land <- sf::read_sf(landpath)
  }

  if (offline) {
    if (inherits(land, "sf")) {
      land <- terra::vect(land)
    }
    xy <- get_xy_clean_duplicates(data)
    coords <- as.matrix(xy$uniquesp)
    i <- integer()
    if (nrow(coords) > 0) {
      crs <- terra::crs(land)
      if (nzchar(crs) && !terra::same.crs(land, "EPSG:4326")) {
        coords <- terra::project(coords, from = "EPSG:4326", to = crs)
      }
      # A projection may exclude some points. Keep their original row numbers.
      valid <- is.finite(coords[, 1]) & is.finite(coords[, 2])
      on_land <- rep(FALSE, nrow(coords))
      if (any(valid)) {
        points <- terra::vect(coords[valid, , drop = FALSE], crs = crs)
        on_land[valid] <- terra::is.related(points, land, "intersects")
      }
      i <- which(xy$isclean)[on_land[xy$duplicated_lookup]]
    }
  } else {
    shoredistances <- lookup_xy(data, shoredistance = TRUE, grids = FALSE, areas = FALSE, asdataframe = TRUE)
    i <- which(as.vector(shoredistances$shoredistance) < (-1*buffer))
  }
  if (report) {
    if (length(i) > 0) {
      return(tibble(
        field = NA,
        level = "warning",
        row = i,
        message = paste0("Coordinates are located on land")
      ))
    } else {
      return(tibble())
    }
  } else {
    return(data[i,])
  }
}
