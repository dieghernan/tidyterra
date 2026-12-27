#' Coerce a data frame to [`SpatRaster`][terra::rast]
#'
#' @description
#'
#' `as_spatraster()` converts a data frame or [tibble][tibble::tbl_df] into a
#' [`SpatRaster`][terra::rast]. It wraps the [terra::rast()] S4 method for
#'   signature
#' `data.frame`.
#'
#' @details
#'
#' If no `crs` is provided and the [tibble][tibble::tbl_df] was created with
#' [as_tibble.SpatRaster()], the `crs` is inferred from
#' [`attr(x, "crs")`][attr()].
#'
#' @seealso
#' [is_regular_grid()] for checking whether coordinates form a regular grid.
#' [pull_crs()] retrieves CRS information, as do [sf::st_crs()] and
#' [terra::crs()].
#'
#' @family coerce
#'
#' @param x A [tibble][tibble::tbl_df] or data frame.
#' @param xycols A vector of integers of length 2 determining the position of
#'   the columns that hold the `x` and `y` coordinates.
#'
#' @param digits Integer to set the precision for detecting whether points are
#'   on a regular grid (a low number of digits is a low precision).
#'
#' @param crs A CRS in several formats (PROJ.4, WKT, EPSG code, etc.) or a
#'   spatial object from \CRANpkg{sf} or \CRANpkg{terra} that
#'   includes the target coordinate reference system. See [pull_crs()] and
#'   **Details**.
#'
#' @param ... Additional arguments passed to [terra::rast()].
#'
#' @returns
#' A [`SpatRaster`][terra::rast] object.
#'
#' @section \CRANpkg{terra} equivalent:
#'
#' [terra::rast()] (see S4 method for signature `data.frame`).
#'
#' @encoding UTF-8
#' @export
#' @examples
#' library(terra)
#'
#' r <- rast(matrix(1:90, ncol = 3), crs = "EPSG:3857")
#'
#' r
#'
#' # Create tibble
#' as_tbl <- as_tibble(r, xy = TRUE)
#'
#' as_tbl
#'
#' # From tibble
#' newrast <- as_spatraster(as_tbl, crs = "EPSG:3857")
#' newrast
#'
as_spatraster <- function(x, ..., xycols = 1:2, crs = "", digits = 6) {
  if (inherits(x, "SpatRaster")) {
    return(x)
  }

  # Materialize lazy dtplyr input.
  if (inherits(x, "dtplyr_step")) {
    x <- tibble::as_tibble(x)
  }

  check_data_frame(x)
  check_number_whole_vector(xycols, length = 2)
  check_number_whole(digits)

  xycols <- as.integer(xycols)

  # Widen fortified pivoted input.
  if (isTRUE(attr(x, "pvt_fort"))) {
    initcrs <- attr(x, "crs")
    x <- x[, 1:4]

    # Restore layer columns.
    names(x) <- c("x", "y", "name", "value")
    x <- tidyr::pivot_wider(x)

    attr(x, "crs") <- initcrs
  }

  # Work with a tibble.
  x <- tibble::as_tibble(x)

  prepared <- prepare_spatraster_cols(x, xycols)
  xy_cols <- prepared$xy_cols
  values <- prepared$values
  layer_names <- prepared$layer_names

  # Check that points form a regular grid.
  is_regular_grid(xy_cols, digits = digits)

  x_arrange <- prepared$x_arrange

  # Resolve CRS before creating the SpatRaster.
  crs <- resolve_spatraster_crs(crs, attr(x, "crs"))

  # Non-numeric layers need the slower path below.
  col_classes <- unlist(lapply(values, is.numeric))

  # If all columns are numeric, create the raster directly.
  if (all(col_classes)) {
    newrast <- terra::rast(
      x_arrange,
      crs = crs,
      ...,
      type = "xyz",
      digits = digits
    )

    names(newrast) <- layer_names
    return(newrast)
  }

  # Create a template raster with an index for values.
  xyvalind <- x_arrange[, 1:2]
  xyvalind$valindex <- seq_len(nrow(xyvalind))

  values_w_ind <- x_arrange[, -c(1, 2)]
  values_w_ind$valindex <- xyvalind$valindex

  # Create the template.
  r_temp <- terra::rast(xyvalind, crs = crs, ..., type = "xyz", digits = digits)

  # Expand the grid and attach values.
  r_temp_df <- terra::as.data.frame(r_temp, na.rm = FALSE, xy = FALSE)
  r_temp_df <- tibble::as_tibble(r_temp_df)

  r_temp_df <- dplyr::left_join(r_temp_df, values_w_ind, by = "valindex")

  values <- r_temp_df[, -1]

  # Assign values to the raster.
  terra::nlyr(r_temp) <- 1

  build_raster_layers(r_temp, values, layer_names)
}

#' Reconstruct a raster from cell coordinates and stored attributes
#'
#' @param x A raster or a table with raster reconstruction metadata.
#' @returns A `SpatRaster` with the original layer names.
#' @noRd
as_spatrast_attr <- function(x) {
  if (inherits(x, "SpatRaster")) {
    return(x)
  }

  # Materialize lazy tables before reading reconstruction attributes.
  x <- data.table::as.data.table(x)

  # Retrieve the stored reconstruction attributes.
  attrs <- attributes(x)

  # Extract layer values from the non-coordinate columns.
  values <- dplyr::select(x, -c(1, 2))
  values <- data.table::as.data.table(values)

  # Create one raster per layer and assign values.
  build_raster_layers(
    function() {
      terra::rast(
        nrows = attrs$dims[1],
        ncols = attrs$dims[2],
        nlyrs = 1,
        crs = attrs$crs,
        extent = attrs$ext,
        resolution = attrs$res
      )
    },
    values,
    names(values)
  )
}

#' Separate cell coordinates from layer values before reconstruction
#'
#' @param x A table of cell coordinates and values.
#' @param xycols Positions of the x and y columns, in that order.
#' @returns A list with separate coordinates and values, the original layer
#'   names and a combined table with temporary names.
#' @noRd
prepare_spatraster_cols <- function(x, xycols) {
  xy_cols <- x[xycols]
  values <- x[-xycols]

  names(xy_cols) <- c("x", "y")
  layer_names <- names(values)
  names(values) <- paste0("lyr", seq_len(ncol(values)))

  list(
    xy_cols = xy_cols,
    values = values,
    layer_names = layer_names,
    x_arrange = dplyr::bind_cols(xy_cols, values)
  )
}

#' Choose the raster CRS, falling back to the stored CRS
#'
#' @param crs The requested coordinate reference system.
#' @param crs_attr The CRS stored on the input table.
#' @returns The selected CRS or `NA` if neither source provides one.
#' @noRd
resolve_spatraster_crs <- function(crs, crs_attr) {
  crs <- pull_crs(crs)

  if (is_na(crs)) {
    crs <- crs_attr
  }

  if (is_na(pull_crs(crs))) {
    crs <- NA
  }

  crs
}

#' Build a raster layer from each column of cell values
#'
#' @param template A raster template or a function that creates one on demand.
#' @param values A table with one row per cell in raster order.
#' @param layer_names Names to assign to the output layers.
#' @returns A `SpatRaster` with one layer per value column.
#' @noRd
build_raster_layers <- function(template, values, layer_names) {
  if (!is_function(template)) {
    template <- local({
      raster_template <- template
      function() raster_template
    })
  }

  temp_list <- lapply(seq_len(ncol(values)), function(i) {
    terra::setValues(template(), unlist(values[, i]))
  })

  defortify <- do.call("c", temp_list)
  names(defortify) <- layer_names
  defortify
}
