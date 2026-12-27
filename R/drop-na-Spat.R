#' Drop geometries or mask raster cells with missing values
#'
#' @description
#' - [`SpatVector`][terra::vect]: `drop_na()` drops geometries when any
#'   attribute specified by `...` contains a missing value.
#' - [`SpatRaster`][terra::rast]: `drop_na()` masks cells with missing
#'   values in any selected layer, then trims empty outer rows and columns.
#'
#' @rdname drop_na.Spat
#' @name drop_na.Spat
#'
#' @seealso [tidyr::drop_na()].
#' @family tidyr.missing
#'
#' @importFrom tidyr drop_na
#'
#' @param data A `SpatVector` created with [terra::vect()] or a `SpatRaster`
#'   created with [terra::rast()].
#' @param ... <[`tidy-select`][tidyr::tidyr_tidy_select]> Attributes or layers
#'   to inspect for missing values.
#'   By default, inspect all attributes or layers.
#'
#' @returns A `Spat*` object of the same class as `data`. See **Methods**.
#'
#' @section \CRANpkg{terra} equivalent:
#'
#' [terra::trim()].
#'
#' @section Methods:
#'
#' Implementation of the **generic** [tidyr::drop_na()] methods for `Spat*`
#' objects.
#'
#' ## [`SpatVector`][terra::vect]
#'
#' This method operates on attributes, meaning that `NA` values are assessed in
#' the attributes (columns) of each geometry (row). The result is a
#' [`SpatVector`][terra::vect] with potentially fewer
#' geometries than the input.
#'
#' ## [`SpatRaster`][terra::rast]
#'
#' `r lifecycle::badge('questioning')`
#'
#' If a cell has a missing value in any selected layer, `drop_na()` sets that
#' cell to `NA` in every layer (see [terra::mask()]). Interior cells stay on
#' the raster grid. [terra::trim()] removes outer rows and columns that contain
#' only missing values, so the extent may change.
#'
#' ### Feedback needed!
#'
#' Visit <https://github.com/dieghernan/tidyterra/issues>. The implementation
#' of this method for [`SpatRaster`][terra::rast] may change in the future.
#'
#' @encoding UTF-8
#' @export
#' @examples
#'
#' library(terra)
#'
#' f <- system.file("extdata/cyl.gpkg", package = "tidyterra")
#'
#' v <- terra::vect(f)
#'
#' # Add missing values.
#' v <- v |> mutate(iso2 = ifelse(cpro <= "09", NA, cpro))
#'
#' # Initial plot.
#' plot(v, col = "red")
#'
#' # Drop geometries with missing values in iso2.
#' v |>
#'   drop_na(iso2) |>
#'   plot(col = "red")
drop_na.SpatVector <- function(data, ...) {
  tbl <- as_tbl_internal(data)
  dropped <- tidyr::drop_na(tbl, ...)

  # Use the package method, there is no way to avoid coercion.
  if (nrow(dropped) == 0) {
    cli::cli_alert_warning(paste0(
      cli::col_red("All geometries dropped."),
      "\nReturning an empty {.cls SpatVector}."
    ))
    vend <- terra::vect("MULTIPOINT EMPTY")
    terra::crs(vend) <- pull_crs(data)

    return(vend)
  }

  dropped <- restore_attr(dropped, tbl)

  vend <- as_spat_internal(dropped)
  vend <- group_prepare_spat(vend, dropped)

  vend
}

#' @rdname drop_na.Spat
#'
#' @export
#' @examples
#' # SpatRaster method
#'
#' \donttest{
#' r <- rast(
#'   crs = "EPSG:3857",
#'   extent = c(0, 10, 0, 10),
#'   nlyr = 3,
#'   resolution = c(2.5, 2.5)
#' )
#' terra::values(r) <- seq_len(ncell(r) * nlyr(r))
#'
#' # Add missing values.
#' r[r > 13 & r < 22 | r > 31 & r < 45] <- NA
#'
#' # Initial plot.
#' plot(r, nc = 3)
#'
#' # Mask with lyr.1.
#' r |>
#'   drop_na(lyr.1) |>
#'   plot(nc = 3)
#'
#' # Mask with lyr.2.
#' r |>
#'   drop_na(lyr.2) |>
#'   plot(nc = 3)
#'
#' # Mask with lyr.3.
#' r |>
#'   drop_na(lyr.3) |>
#'   plot(nc = 3)
#'
#' # Mask all layers.
#' r |>
#'   drop_na() |>
#'   plot(nc = 3)
#' }
drop_na.SpatRaster <- function(data, ...) {
  # Create a matrix to assess results without converting to a data frame.
  m <- matrix(nrow = terra::nlyr(data), ncol = terra::nlyr(data))
  diag(m) <- seq_len(terra::nlyr(data))

  df <- as.data.frame(m)
  names(df) <- names(data)

  dropped <- tidyr::drop_na(df, ...)

  # Use template to identify operations
  if (nrow(dropped) == 0) {
    # Mask all layers.
    to_mask <- seq_len(terra::nlyr(data))
  } else {
    to_mask <- as.integer(dropped[1, ])
    to_mask <- to_mask[!is.na(to_mask)]
  }

  # Mask each selected layer.
  end <- data
  for (i in to_mask) {
    mask <- terra::subset(data, i)
    end <- terra::mask(end, mask)
  }

  # Trim the extent.
  newrast <- terra::trim(end)

  newrast
}

#' @export
tidyr::drop_na
