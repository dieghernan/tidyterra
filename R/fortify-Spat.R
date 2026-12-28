#' Fortify `Spat*` objects
#'
#' @description
#' Fortify [`SpatRaster`][terra::rast] and [`SpatVector`][terra::vect] objects
#' to data frames. This provides
#' native compatibility with [ggplot2::ggplot()].
#'
#' These methods are now implemented as wrappers around [`tidy.Spat`] methods.
#'
#' @rdname fortify.Spat
#' @name fortify.Spat
#'
#' @section Methods:
#'
#' Implementation of the **generic** [ggplot2::fortify()] methods for `Spat*`
#' objects.
#'
#' ## [`SpatRaster`][terra::rast]
#'
#' Returns a [tibble][tibble::tbl_df] that can be used with `ggplot2::geom_*`,
#' such as
#' [ggplot2::geom_point()] and [ggplot2::geom_raster()].
#'
#' The resulting [tibble][tibble::tbl_df] includes coordinates in the `x` and
#' `y` columns. The
#' values of each layer are added as extra columns using the layer names from
#' the [`SpatRaster`][terra::rast].
#'
#' The CRS of the [`SpatRaster`][terra::rast] can be retrieved with
#' `attr(fortifiedSpatRaster, "crs")`.
#'
#' You can convert the fortified object back to a [`SpatRaster`][terra::rast]
#'   with
#' [as_spatraster()].
#'
#' When `pivot = TRUE`, the [`SpatRaster`][terra::rast] is fortified in long
#' format (see
#' [tidyr::pivot_longer()]). The fortified object has the following columns:
#'
#' - `x`, `y`: Coordinates of the cell center in the corresponding CRS.
#' - `lyr`: Name of the [`SpatRaster`][terra::rast] layer associated with
#'   `value`.
#' - `value`: Cell value for the corresponding `lyr`.
#'
#' This option can be useful when combining several `geom_*` layers or when
#' faceting.
#'
#' ## [`SpatVector`][terra::vect], `SpatGraticule` and `SpatExtent`
#'
#' Returns an [`sf`][sf::st_sf] object that can be used with
#' [ggplot2::geom_sf()].
#' For `SpatVector` objects, Z and M coordinates are dropped for plotting.
#' Use [as_sf()] to preserve these coordinates when converting to `sf`.
#'
#' @inheritParams tidy.Spat
#' @param model A `SpatRaster` created with [terra::rast()], a `SpatVector`
#'   created with [terra::vect()], a `SpatGraticule` (see [terra::graticule()])
#'   or a `SpatExtent` (see [terra::ext()]).
#' @param data Not used by this method.
#' @returns
#'
#' [fortify.SpatVector()], [fortify.SpatGraticule()] and [fortify.SpatExtent()]
#' return an [`sf`][sf::st_sf] object.
#'
#' [fortify.SpatRaster()] returns a [tibble][tibble::tbl_df]. See **Methods**.
#'
#' @seealso [`tidy.Spat`], [sf::st_as_sf()].
#'
#' @family ggplot2.utils
#' @family ggplot2.methods
#' @family coerce
#'
#' @importFrom ggplot2 fortify
#'
#' @encoding UTF-8
#' @export
#' @examples
#' \donttest{
#'
#' # Demonstrate use with ggplot2.
#' library(ggplot2)
#'
#' # Get a SpatRaster.
#' r <- system.file("extdata/volcano2.tif", package = "tidyterra") |>
#'   terra::rast() |>
#'   terra::project("EPSG:4326")
#'
#' # You can now use a SpatRaster with any geom.
#' ggplot(r, maxcell = 50) +
#'   geom_histogram(aes(x = elevation),
#'     bins = 20, fill = "lightblue",
#'     color = "black"
#'   )
#'
#' # For SpatVector, SpatGraticule and SpatExtent, use geom_sf().
#'
#' # Create a SpatVector.
#' extfile <- system.file("extdata/cyl.gpkg", package = "tidyterra")
#' cyl <- terra::vect(extfile)
#'
#' class(cyl)
#'
#' ggplot(cyl) +
#'   geom_sf()
#'
#' # SpatGraticule
#' g <- terra::graticule(60, 30, crs = "+proj=robin")
#'
#' class(g)
#'
#' ggplot(g) +
#'   geom_sf()
#'
#' # SpatExtent
#' ex <- terra::ext(cyl)
#'
#' class(ex)
#'
#' ggplot(ex, crs = cyl) +
#'   geom_sf(fill = "red", alpha = 0.3) +
#'   geom_sf(data = cyl, fill = NA)
#' }
#'
fortify.SpatRaster <- function(
  model,
  data,
  ...,
  .name_repair = c(
    "unique",
    "check_unique",
    "universal",
    "minimal",
    "unique_quiet",
    "universal_quiet"
  ),
  maxcell = terra::ncell(model) * 1.1,
  pivot = FALSE
) {
  if (missing(maxcell)) {
    maxcell <- ceiling(maxcell)
  }

  check_maxcell(maxcell)
  check_bool(pivot)

  tidy(
    x = model,
    ...,
    .name_repair = .name_repair,
    maxcell = maxcell,
    pivot = pivot
  )
}

#' @rdname fortify.Spat
#' @export
fortify.SpatVector <- function(model, data, ...) {
  # Plot in two dimensions, including when Z coordinates are missing.
  sf::st_zm(tidy(x = model, ...))
}

#' @rdname fortify.Spat
#' @export
fortify.SpatGraticule <- function(model, data, ...) {
  tidy(x = model, ...)
}

#' @rdname fortify.Spat
#' @export
fortify.SpatExtent <- function(model, data, ..., crs = "") {
  tidy(x = model, ..., crs = crs)
}

#' @export
ggplot2::fortify
