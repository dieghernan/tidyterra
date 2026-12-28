#' @description
#'
#' `stat_spatraster()` complements [geom_spatraster()] when you need to change
#' the `geom`.
#'
#' @rdname geom_spatraster
#'
#' @section Aesthetics:
#'
#' ## `stat_spatraster()`
#'
#' `stat_spatraster()` understands the same aesthetics as `geom_spatraster()`
#' when `geom = "raster"` (the default):
#'
#' - [`fill`][ggplot2::aes_colour_fill_alpha]
#' - [`alpha`][ggplot2::aes_colour_fill_alpha]
#'
#' When `geom = "raster"`, the `fill` and `alpha` arguments behave as in
#' `geom_spatraster()`, so they can be mapped to [`SpatRaster`][terra::rast]
#'   layer names. If
#' another `geom` is used, `stat_spatraster()` understands the aesthetics
#' required by that `geom`, so `aes(fill = <name_of_lyr>)` and
#' `aes(alpha = <name_of_lyr>)` are not applicable.
#'
#' The `x` and `y` aesthetics are mapped by default, so you do not need to add
#' them in `aes()`. In every case, aesthetics should be mapped with computed
#' variables. See **Computed variables** and **Examples**.
#'
#' @param geom Geom used to display the data. Recommended values for
#' [`SpatRaster`][terra::rast] are `"raster"` (the default), `"point"`, `"text"`
#'   and
#'   `"label"`.
#'
#' @seealso
#'
#' Recommended `geoms`:
#' - [ggplot2::geom_point()].
#' - [ggplot2::geom_label()].
#' - [ggplot2::geom_text()].
#'
#' @export
#' @examples
#' \donttest{
#' # Using stat_spatraster
#' # Default
#' ggplot() +
#'   stat_spatraster(data = temp_rast) +
#'   facet_wrap(~lyr)
#'
#' # Using points
#' ggplot() +
#'   stat_spatraster(
#'     data = temp_rast,
#'     aes(color = after_stat(value)),
#'     geom = "point", maxcell = 250
#'   ) +
#'   scale_colour_viridis_c(na.value = "transparent") +
#'   facet_wrap(~lyr)
#'
#' # Using points and labels
#'
#' r_single <- temp_rast |> select(1)
#'
#' ggplot() +
#'   stat_spatraster(
#'     data = r_single,
#'     aes(color = after_stat(value)),
#'     geom = "point",
#'     maxcell = 2000
#'   ) +
#'   stat_spatraster(
#'     data = r_single,
#'     aes(label = after_stat(round(value, 2))),
#'     geom = "label",
#'     alpha = 0.85,
#'     maxcell = 20
#'   ) +
#'   scale_colour_viridis_c(na.value = "transparent")
#' }
stat_spatraster <- function(
  mapping = aes(),
  data,
  geom = "raster",
  na.rm = TRUE,
  show.legend = NA,
  inherit.aes = FALSE,
  maxcell = 500000,
  ...
) {
  check_spatraster(data, "stat_spatraster")
  check_bool(na.rm)
  check_bool(inherit.aes)
  check_maxcell(maxcell)

  if (anyDuplicated(names(data))) {
    data <- make_safe_names(data)
  }

  # 1. Work with aes ----

  # Prepare aesthetics for `StatTerraSpatRaster`.
  mapping <- cleanup_aesthetics(mapping, "group")

  spatraster <- NULL
  lyr <- NULL

  mapping <- override_aesthetics(
    mapping,
    ggplot2::aes(
      spatraster = spatraster,
      # Keep layer order when faceting.
      lyr = lyr,
      group = lyr
    )
  )

  # Only do this when `geom = "raster"` to mimic `geom_spatraster()`.

  if (geom == "raster") {
    dots <- list(...)
    raster_names <- names(data)

    prepared <- prepare_aes_spatraster(mapping, raster_names, dots)

    # Use prepared data.
    mapping <- prepared$map

    alpha_data <- NULL
    if (is_character(prepared$alphalayer)) {
      alpha_data <- terra::subset(data, prepared$alphalayer)
    }

    # Check whether the `SpatRaster` needs to be subset.
    if (is_character(prepared$namelayer)) {
      # Subset the layer from the data.
      data <- terra::subset(data, prepared$namelayer)
    }
  } else {
    alpha_data <- NULL
  }
  # 2. Check if resample is needed----

  # Check mixed types.
  data <- check_mixed_cols(data)

  data <- resample_spat(data, maxcell)
  if (!is_null(alpha_data)) {
    alpha_data <- resample_spat(alpha_data, maxcell, inform = FALSE)
  }

  # 3. Create a nested list with each layer----
  raster_list <- as.list(data)

  # Create the data frame.
  data_tbl <- tibble::tibble(
    spatraster = vector("list", terra::nlyr(data)),
    # Keep layer order when faceting.
    lyr = factor(names(data), levels = names(data))
  )

  names(data_tbl$spatraster) <- names(data)

  # Store one layer per row.
  for (i in seq_len(terra::nlyr(data))) {
    data_tbl$spatraster[[i]] <- raster_list[[i]]
  }

  # 4. Build layer ----

  crs_terra <- pull_crs(data)

  # Create the layer.
  layer_spatrast <- ggplot2::layer(
    data = data_tbl,
    mapping = mapping,
    stat = StatTerraSpatRaster,
    geom = geom,
    position = "identity",
    inherit.aes = inherit.aes,
    show.legend = show.legend,
    params = list(
      na.rm = na.rm,
      # Extra params
      maxcell = maxcell,
      alpha_spatraster = alpha_data,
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
