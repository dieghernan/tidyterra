#' Glance at a `Spat*` object
#'
#' `glance()` accepts a `Spat*` object and returns a [tibble][tibble::tbl_df]
#'   with
#' exactly one row. The summaries typically contain geographic information.
#'
#' @rdname glance.Spat
#' @name glance.Spat
#'
#' @section Methods:
#'
#' Implementation of the **generic** [generics::glance()] methods for
#' `Spat*` objects.
#'
#' @inheritParams as_tibble.Spat
#'
#' @param ... Ignored by this method.
#'
#' @returns
#' A [tibble][tibble::tbl_df] with one row. See **Methods**.
#'
#' @seealso [`glimpse.Spat`], [generics::glance()].
#'
#' @family generics.methods
#'
#' @importFrom generics glance
#'
#' @encoding UTF-8
#' @export
#' @examples
#'
#' library(terra)
#'
#' # SpatVector
#' v <- vect(system.file("extdata/cyl.gpkg", package = "tidyterra"))
#'
#' glance(v)
#'
#' # SpatRaster
#' r <- rast(system.file("extdata/cyl_elev.tif", package = "tidyterra"))
#'
#' glance(r)
#'
glance.SpatRaster <- function(x, ...) {
  initial <- tibble::tibble(
    nrow = terra::nrow(x),
    ncol = terra::ncol(x),
    nlyr = terra::nlyr(x),
    ncell = terra::ncell(x),
    xres = terra::xres(x),
    yres = terra::yres(x)
  )

  ex <- terra::ext(x)
  ex <- as.vector(ex)
  ex_df <- tibble::as_tibble_row(ex)
  initial <- dplyr::bind_cols(initial, ex_df)

  # Add CRS information.
  crsnamed <- get_named_crs(x)
  if (is_na(crsnamed)) {
    crsnamed <- "CRS: not defined or empty"
  }

  initial$crs <- crsnamed
  initial$crs_units <- get_crs_units(x)

  # Get source.
  f <- unique(terra::sources(x))
  f[!nzchar(f)] <- NA

  initial$source <- paste0(basename(f), collapse = ", ")

  # Add additional metadata.
  initial$has_rgb <- terra::has.RGB(x)
  initial$has_colors <- any(terra::has.colors(x))
  initial$has_time <- any(terra::has.time(x))

  initial
}

#' @rdname glance.Spat
#' @export
glance.SpatVector <- function(x, ...) {
  initial <- tibble::tibble(
    geometry = terra::geomtype(x),
    nrow = terra::nrow(x),
    ncol = terra::ncol(x)
  )

  ex <- terra::ext(x)
  ex <- as.vector(ex)
  ex_df <- tibble::as_tibble_row(ex)
  initial <- dplyr::bind_cols(initial, ex_df)

  # Get source.
  f <- unique(terra::sources(x))
  f[!nzchar(f)] <- NA

  initial$source <- paste0(basename(f), collapse = ", ")
  # Add CRS information.
  crsnamed <- get_named_crs(x)
  if (is_na(crsnamed)) {
    crsnamed <- "CRS: not defined or empty"
  }

  initial$crs <- crsnamed
  initial$crs_units <- get_crs_units(x)
  initial
}

#' @export
generics::glance

# Helpers ----
#' Look up the units of a spatial coordinate system
#'
#' @param x A spatial object with a CRS.
#' @returns Unit names, `NA` for a missing CRS or `NULL` if units are
#'   unavailable.
#' @noRd
get_crs_units <- function(x) {
  pulled_crs <- pull_crs(x)
  if (is_na(pulled_crs)) {
    return(NA)
  }

  if (sf::st_is_longlat(pulled_crs)) {
    return("degrees")
  }

  unts <- try(tt_sf_st_crs(pulled_crs)$units, silent = TRUE)

  if (inherits(unts, "character")) {
    unitsdb <- unitsdb
    longname <- as.vector(unitsdb[unitsdb$abb == unts, ]$name)

    longname
  } else {
    NULL
  }
}

#' Read CRS metadata through the sf interface
#'
#' @param x A CRS specification accepted by `sf::st_crs()`.
#' @returns A `crs` object.
#' @noRd
tt_sf_st_crs <- function(x) {
  sf::st_crs(x)
}
