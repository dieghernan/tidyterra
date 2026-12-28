#' Plot [`SpatRaster`][terra::rast] objects as images
#'
#' @description
#'
#' This geom plots [`SpatRaster`][terra::rast] objects (see [terra::rast()]) as
#'   RGB images.
#' The layers are combined so they represent the red, green and blue channels.
#' Use `geom_spatraster_rgb(data = tile, r = 1, g = 2, b = 3)` to map layers
#' 1, 2 and 3 to those channels. The package includes `extdata/cyl_tile.tif`
#' as an example RGB raster.
#'
#' For plotting [`SpatRaster`][terra::rast] objects by layer values use
#'   [geom_spatraster()].
#'
#' The underlying implementation is based on [ggplot2::geom_raster()].
#'
#' @section \CRANpkg{terra} equivalent:
#'
#' [terra::plotRGB()].
#'
#' @section Aesthetics:
#'
#' RGB values come from the three selected raster layers. No aesthetic mapping
#' is required to draw them.
#'
#' @inheritParams geom_spatraster
#' @inheritParams scale_terrain
#' @inheritParams terra::plotRGB
#' @param mapping Optional layer-specific aesthetic mappings created with
#'   [ggplot2::aes()]. Pass `r`, `g` and `b` directly to
#'   `geom_spatraster_rgb()` to select the RGB channels.
#' @param interpolate Logical. If `TRUE`, the default, interpolate linearly
#'   when drawing the raster.
#' @param r,g,b Integer giving the layer number in `data` used for the red
#'   (`r`), green (`g`) and blue (`b`) channel.
#' @param max_col_value Number giving the upper bound of the color value range.
#'   When this is `255` (the default), the result is computed most efficiently.
#'   See [grDevices::rgb()].
#' @returns A \CRANpkg{ggplot2} layer or, for a raster with a CRS, a list that
#'   also contains an auxiliary spatial layer.
#'
#' @source
#' Based on the `layer_spatial()` implementation in the \CRANpkg{ggspatial}
#' package. Thanks to [Dewey Dunnington](https://github.com/paleolimbot) and to
#' [ggspatial
#' contributors](https://github.com/paleolimbot/ggspatial/graphs/contributors).
#'
#' @seealso
#' [ggplot2::geom_raster()], [ggplot2::coord_sf()], [grDevices::rgb()].
#'
#' You can also get RGB tiles from the \CRANpkg{maptiles} package. See
#' [maptiles::get_tiles()].
#'
#' @family ggplot2.utils
#'
#' @inheritSection geom_spatraster Coordinates
#'
#' @encoding UTF-8
#' @export
#' @examples
#' library(ggplot2)
#' library(tidyterra)
#'
#' rgb <- terra::rast(nrows = 2, ncols = 2, nlyrs = 3, vals = 1:12)
#' ggplot() +
#'   geom_spatraster_rgb(data = rgb, r = 1, g = 2, b = 3)
#'
#' \donttest{
#'
#' # Tile of Castile and Leon (Spain) from OpenStreetMap
#' file_path <- system.file("extdata/cyl_tile.tif", package = "tidyterra")
#'
#' library(terra)
#' tile <- rast(file_path)
#'
#' library(ggplot2)
#'
#' ggplot() +
#'   geom_spatraster_rgb(data = tile) +
#'   # You can use coord_sf
#'   coord_sf(crs = 3035)
#'
#' # Combine with sf objects
#' vect_path <- system.file("extdata/cyl.gpkg", package = "tidyterra")
#'
#' cyl_sf <- sf::st_read(vect_path)
#'
#' ggplot(cyl_sf) +
#'   geom_spatraster_rgb(data = tile) +
#'   geom_sf(aes(fill = iso2)) +
#'   coord_sf(crs = 3857) +
#'   scale_fill_viridis_d(alpha = 0.7)
#' }
geom_spatraster_rgb <- function(
  mapping = aes(),
  data,
  interpolate = TRUE,
  r = 1,
  g = 2,
  b = 3,
  alpha = 1,
  maxcell = 500000,
  max_col_value = 255,
  ...,
  stretch = NULL,
  zlim = NULL,
  mask_projection = FALSE
) {
  check_spatraster(data, "geom_spatraster_rgb")
  check_bool(interpolate)
  check_number_whole(r, min = 1)
  check_number_whole(g, min = 1)
  check_number_whole(b, min = 1)
  check_maxcell(maxcell)
  check_number_decimal(max_col_value, min = 1)
  check_bool(mask_projection)

  layers_order <- as.integer(c(r, g, b))

  nlyrs_data <- seq_len(terra::nlyr(data))

  if (
    !all(
      layers_order[1] %in% nlyrs_data,
      layers_order[2] %in% nlyrs_data,
      layers_order[3] %in% nlyrs_data
    )
  ) {
    cli::cli_abort(paste(
      "Incorrect layer selection in {.arg {c('r', 'g', 'b')}}.",
      "{.arg data} has",
      "{terra::nlyr(data)}",
      "layer{?s}."
    ))
  }

  # 1. Work with aes ----
  mapping <- override_aesthetics(
    mapping,
    ggplot2::aes(spatraster = .data$spatraster)
  )

  # Select the RGB channels.
  data <- terra::subset(data, layers_order)
  names(data) <- c("r", "g", "b")

  # Remove any existing RGB settings for plotting.
  terra::RGB(data) <- NULL

  # 2. Resample if needed ----
  data <- resample_spat(data, maxcell)

  # Apply stretching and clamping.

  data <- zlim_strecth(
    data,
    zlim = zlim,
    stretch = stretch,
    max_col_value = max_col_value
  )

  # 3. Build layer ----
  crs_terra <- pull_crs(data)

  layer_spatrast <- ggplot2::layer(
    data = tibble::tibble(spatraster = list(data)),
    mapping = mapping,
    stat = StatTerraSpatRasterRGB,
    geom = GeomTerraSpatRasterRGB,
    position = "identity",
    inherit.aes = FALSE,
    show.legend = FALSE,
    params = list(
      na.rm = TRUE,
      # Extra params
      maxcell = maxcell,
      interpolate = interpolate,
      max_col_value = max_col_value,
      alpha = alpha,
      mask_projection = mask_projection,
      ...
    )
  )

  # From `ggspatial`.
  # If the `SpatRaster` has a CRS, add an empty `geom_sf()` to train the
  # scales. Mimic using the first layer CRS as the base CRS for `coord_sf()`.

  if (!is_na(crs_terra)) {
    layer_spatrast <- c(
      layer_spatrast,
      ggplot2::geom_sf(
        data = sf::st_sfc(sf::st_point(), crs = crs_terra),
        inherit.aes = FALSE,
        show.legend = FALSE
      )
    )
  }

  layer_spatrast
}

# Stats ----
StatTerraSpatRasterRGB <- ggplot2::ggproto(
  "StatTerraSpatRasterRGB",
  ggplot2::Stat,
  required_aes = "spatraster",
  extra_params = c("maxcell", "max_col_value", "na.rm", "mask_projection"),
  compute_layer = function(self, data, params, layout) {
    # Add the coordinate CRS to `params` so it can be forwarded to
    # `compute_group()`.
    params$coord_crs <- pull_crs(layout$coord_params$crs)

    ggplot2::ggproto_parent(ggplot2::Stat, self)$compute_layer(
      data,
      params,
      layout
    )
  },
  compute_group = function(
    data,
    scales,
    coord,
    params,
    coord_crs = NA,
    max_col_value = 255,
    mask_projection = FALSE
  ) {
    # Extract the raster from the current group.
    rast <- data$spatraster[[1]]

    # Reproject if needed.
    rast <- reproject_raster_on_stat(rast, coord_crs, mask = mask_projection)

    # Convert to a data frame and prepare output.
    data_end <- make_hexcol(rast, max_col_value)
    data_rest <- data

    # Add the temporary join key.
    data_end$a <- 1
    data_rest$a <- 1

    data <- dplyr::left_join(data_end, data_rest, by = "a")

    data <- remove_columns(data, c("a", "spatraster"))
    data$spatraster <- NA
    data
  }
)

# Geom ----

# Based on `ggplot2::geom_raster()`.
GeomTerraSpatRasterRGB <- ggplot2::ggproto(
  "GeomTerraSpatRasterRGB",
  ggplot2::GeomRaster,
  default_aes = aes(alpha = NA),
  non_missing_aes = c("xmin", "xmax", "ymin", "ymax"),
  required_aes = c("x", "y", "hexcol"),
  draw_panel = function(data, panel_params, coord, interpolate = FALSE) {
    data <- coord$transform(data, panel_params)

    # Convert the data vector to a raster matrix.
    x_pos <- as.integer(
      (data$x - min(data$x)) / ggplot2::resolution(data$x, FALSE)
    )
    y_pos <- as.integer(
      (data$y - min(data$y)) / ggplot2::resolution(data$y, FALSE)
    )

    nrow <- max(y_pos) + 1
    ncol <- max(x_pos) + 1

    raster <- matrix(NA_character_, nrow = nrow, ncol = ncol)

    # Fill the raster matrix with `hexcol` values.

    raster[cbind(nrow - y_pos, x_pos + 1)] <- ggplot2::alpha(
      data$hexcol,
      data$alpha
    )

    # Compute the raster dimensions in plot coordinates.
    x_rng <- c(min(data$xmin, na.rm = TRUE), max(data$xmax, na.rm = TRUE))
    y_rng <- c(min(data$ymin, na.rm = TRUE), max(data$ymax, na.rm = TRUE))

    grid::rasterGrob(
      raster,
      x = mean(x_rng),
      y = mean(y_rng),
      width = diff(x_rng),
      height = diff(y_rng),
      default.units = "native",
      interpolate = interpolate
    )
  }
)

# Helper ----

#' Encode RGB channels as hexadecimal colors
#'
#' @param data A raster with red, green and blue layers in that order.
#' @param max_col_value Upper bound for channel values.
#' @returns A table with `x`, `y` and hexadecimal colors. Cells with missing
#'   channels have missing colors.
#' @noRd
make_hexcol <- function(data, max_col_value = 255) {
  # Clamp values to the valid color range.
  data[data > max_col_value] <- max_col_value
  data[data < 0] <- 0

  todf <- as_tibble(data, xy = TRUE, na.rm = FALSE)[, 1:5]
  names(todf) <- c("x", "y", "r", "g", "b")

  todf$index <- seq_len(nrow(todf))

  # Split the data for color table creation.
  xy <- todf[c("x", "y", "index")]
  values <- todf[c("index", "r", "g", "b")]

  # Drop missing values before creating the color table.
  full <- tidyr::drop_na(values)
  full$hexcol <- rgb(full$r, full$g, full$b, maxColorValue = max_col_value)

  # Prepare the output.
  df <- dplyr::left_join(xy, full[c("hexcol", "index")], by = "index")
  df[c("x", "y", "hexcol")]
}

#' Adjust the range and contrast of RGB layers
#'
#' @param x A raster with RGB layers.
#' @param zlim Optional lower and upper bounds for clamping channel values.
#' @param stretch Contrast adjustment method.
#' @param max_col_value Upper bound for output channel values.
#' @returns The adjusted raster or the input if no adjustment was requested.
#' @noRd
zlim_strecth <- function(x, zlim = NULL, stretch = NULL, max_col_value = 255) {
  if (all(is_null(zlim), is_null(stretch))) {
    return(x)
  }

  if (all(!is_null(zlim), length(zlim) >= 2)) {
    zlim <- sort(zlim)[1:2]
    x <- terra::clamp(x, zlim[1], zlim[2], values = TRUE)
  }

  if (!is_null(stretch)) {
    if (all(stretch == "lin", length(zlim) == 2)) {
      x <- terra::stretch(x, smin = zlim[1], smax = zlim[2])
    } else if (stretch == "lin") {
      x <- terra::stretch(x, minq = 0.02, maxq = 0.98)
    } else if (stretch == "hist") {
      x <- terra::stretch(x, histeq = TRUE, scale = max_col_value)
    }
  }
  x
}
