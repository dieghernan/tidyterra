#' Compare attributes of two [`SpatRaster`][terra::rast] objects
#'
#' @description
#'
#' To check whether you can combine raster layers with `c(x, y)`, this function
#' compares the CRS, extent and resolution of both rasters. The CRS strings
#' must match exactly. Differences in extent and resolution must round to zero
#' at the precision specified by `digits`. See **Resolving differences**.
#'
#' @section \CRANpkg{terra} equivalent:
#'
#' [terra::compareGeom()].
#'
#' @section Resolving differences:
#'
#' - For a **different CRS**, try [terra::project()].
#' - For a **different extent**, try [terra::resample()].
#' - For a **different resolution**, try [terra::resample()],
#'   [terra::aggregate()] or [terra::disagg()].
#'
#' @param x,y `SpatRaster` objects.
#' @param digits Integer to set the precision for comparing the extent and
#'   the resolution.
#'
#' @returns
#' An invisible logical value indicating whether the [`SpatRaster`][terra::rast]
#' objects are compatible, plus an informative message flagging any issues
#' found.
#'
#' @seealso [terra::identical()].
#' @concept helpers
#'
#' @encoding UTF-8
#' @export
#' @examples
#' library(terra)
#'
#' x <- rast(matrix(1:90, ncol = 3), crs = "EPSG:3857")
#'
#' # Nothing
#' compare_spatrasters(x, x)
#'
#' # Different CRS
#' y_nocrs <- x
#' crs(y_nocrs) <- NA
#'
#' compare_spatrasters(x, y_nocrs)
#'
#' # Different extent
#' compare_spatrasters(x, x[1:10, , drop = FALSE])
#'
#' # Different resolution
#' y_newres <- x
#'
#' res(y_newres) <- res(x) / 2
#' compare_spatrasters(x, y_newres)
#'
#' # Everything
#'
#' compare_spatrasters(x, project(x, "epsg:3035"))
#'
compare_spatrasters <- function(x, y, digits = 6) {
  check_spat_class(x, "SpatRaster")
  check_spat_class(y, "SpatRaster")
  check_number_whole(digits)

  # Check CRS.
  equal_crs <- terra::crs(x) == terra::crs(y)
  ext1 <- as.vector(terra::ext(x))
  ext2 <- as.vector(terra::ext(y))

  dif_ext <- round(ext1 - ext2, digits = digits)

  equal_ext <- all(dif_ext == 0)

  # Check resolution.
  dif_res <- round(terra::res(x) - terra::res(y), digits = digits)
  equal_res <- all(dif_res == 0)

  # Report results.
  if (!all(equal_crs, equal_ext, equal_res)) {
    title <- "Results of {.fun tidyterra::compare_spatrasters}:"

    title <- paste(title, "\nThe following attributes are not equal:\n")
    cli::cli_alert_warning(title)

    # Build bullets.
    b <- vector(mode = "character")

    if (!equal_crs) {
      b <- c(b, "*" = "CRS")
    }
    if (!equal_ext) {
      b <- c(b, "*" = "extent")
    }
    if (!equal_res) {
      b <- c(b, "*" = "resolution")
    }
    cli::cli_bullets(b)

    return(invisible(FALSE))
  }

  invisible(TRUE)
}
