#' Plot [`SpatRaster`][terra::rast] objects
#'
#' @description
#'
#' This geom plots [`SpatRaster`][terra::rast] objects (see [terra::rast()]). It
#'   is designed
#' to plot the object by layers, as [terra::plot()] does.
#'
#' For plotting [`SpatRaster`][terra::rast] objects as map tiles, such as RGB
#' [`SpatRaster`][terra::rast] objects,
#' use [geom_spatraster_rgb()].
#' To plot one panel per raster layer in two columns, add
#' `ggplot2::facet_wrap(~lyr, ncol = 2)`.
#' The default sampling target for plotting is `maxcell = 500000`.
#'
#' The underlying implementation is based on [ggplot2::geom_raster()].
#'
#' @section \CRANpkg{terra} equivalent:
#'
#' [terra::plot()].
#'
#' @section Coordinates:
#'
#' When the [`SpatRaster`][terra::rast] does not have a CRS, that is,
#' `terra::crs(rast) == ""`, the geom does not make any assumption about the
#' scales.
#'
#' On [`SpatRaster`][terra::rast] objects that have a CRS, the geom uses
#' [ggplot2::coord_sf()] to adjust the scales. This means that the
#' **`SpatRaster` may be reprojected**.
#'
#' @section Aesthetics:
#'
#' `geom_spatraster()` understands the following aesthetics:
#'
#' - [`fill`][ggplot2::aes_colour_fill_alpha]
#' - [`alpha`][ggplot2::aes_colour_fill_alpha]
#'
#' If `fill` is omitted, `geom_spatraster()` uses all raster layers that share
#' the class of the first layer. Use `facet_wrap(~lyr)` to display those layers
#' in separate panels.
#'
#' To select one raster layer by name, map `fill` in the geom itself, for
#' example `geom_spatraster(data = rast, aes(fill = elevation))`. Use
#' `names(rast)` to list the available layer names.
#'
#' Using `geom_spatraster(..., mapping = aes(fill = NULL))` or
#' `geom_spatraster(..., fill = <color value(s)>)` creates a layer with no
#' mapped `fill` aesthetic.
#'
#' `fill` can use computed variables.
#'
#' For `alpha`, use a computed variable or the name of one layer that is
#' present on the [`SpatRaster`][terra::rast]. When `alpha` is a layer name, it
#'   can refer to
#' the same layer as `fill` or to another layer in the `SpatRaster`. See section
#' **Computed variables**.
#'
#' @section Facets:
#'
#' You can use `facet_wrap(~lyr)` to create a faceted plot for each layer of
#' the [`SpatRaster`][terra::rast] object. See [ggplot2::facet_wrap()] for
#'   details.
#'
#' @section Computed variables:
#'
#' This geom computes variables internally that are available for use as
#' aesthetics, using (for example) `aes(alpha = after_stat(value))` (see
#' [ggplot2::after_stat()]).
#'
#' - `after_stat(value)`: Cell values of the [`SpatRaster`][terra::rast].
#' - `after_stat(alpha)`: Cell values of the layer mapped to `alpha`, when
#'   `alpha` is the name of a layer.
#' - `after_stat(lyr)`: Name of the layer.
#'
#' @inheritParams ggplot2::geom_raster
#'
#' @param data A `SpatRaster` object.
#'
#' @param mapping Set of aesthetic mappings created by [ggplot2::aes()]. See
#'   **Aesthetics**, especially the use of the `fill` and `alpha` aesthetics
#'   with [`SpatRaster`][terra::rast] layers.
#'
#' @param na.rm If `TRUE`, the default, suppress warnings when missing values
#'   are removed. Missing raster cell values mapped to `fill` use the fill
#'   scale's `na.value`.
#'
#' @param inherit.aes Logical. If `TRUE`, combine the layer's aesthetic
#'   mappings with those supplied to [ggplot2::ggplot()]. If `FALSE`, use
#'   the layer's mappings alone.
#'
#' @param maxcell Positive integer or `Inf`. Target number of raster cells for
#'   regular sampling. Sampling starts when the raster has more than 1.1 times
#'   `maxcell` cells, and the sampled grid can still exceed the target.
#'   `Inf` skips this sampling step. Reprojection for plotting can still
#'   change the grid. The input raster is not modified.
#'
#' @param use_coltab Logical. Only applicable to `SpatRaster` objects that have
#'   an associated color table from [terra::coltab()]. If `TRUE`, use that
#'   color table on the plot. See also [scale_fill_coltab()].
#'
#' @param mask_projection Logical, defaults to `FALSE`. If `TRUE`, mask out
#'   areas outside the input extent. For example, to avoid data wrapping
#'   around the dateline in equal-area projections. This argument is passed
#'   to [terra::project()] when reprojecting the [`SpatRaster`][terra::rast].
#'
#' @returns A \CRANpkg{ggplot2} layer or a list of components to add to a plot.
#'   A raster with a CRS adds an auxiliary spatial layer. A raster with a
#'   color table can also add a fill scale.
#'
#' @source
#' Based on the `layer_spatial()` implementation in \CRANpkg{ggspatial}.
#' Thanks to [Dewey Dunnington](https://github.com/paleolimbot) and [ggspatial
#' contributors](https://github.com/paleolimbot/ggspatial/graphs/contributors).
#'
#' @seealso
#' [ggplot2::geom_raster()], [ggplot2::coord_sf()], [ggplot2::facet_wrap()].
#'
#' @family ggplot2.utils
#' @encoding UTF-8
#' @export
#' @examples
#' \donttest{
#' # Average spring temperature in Castile and Leon (Spain)
#' file_path <- system.file("extdata/cyl_temp.tif", package = "tidyterra")
#'
#' library(terra)
#' temp_rast <- rast(file_path)
#'
#' library(ggplot2)
#'
#' # Display a single layer.
#' names(temp_rast)
#'
#' ggplot() +
#'   geom_spatraster(data = temp_rast, aes(fill = tavg_04)) +
#'   # You can use coord_sf().
#'   coord_sf(crs = 3857) +
#'   scale_fill_grass_c(palette = "celsius")
#'
#' # Display facets.
#' ggplot() +
#'   geom_spatraster(data = temp_rast) +
#'   facet_wrap(~lyr, ncol = 2) +
#'   scale_fill_grass_b(palette = "celsius", breaks = seq(0, 20, 2.5))
#'
#' # Non-spatial rasters.
#'
#' no_crs <- rast(crs = NA, extent = c(0, 100, 0, 100), nlyr = 1)
#' values(no_crs) <- seq_len(ncell(no_crs))
#'
#' ggplot() +
#'   geom_spatraster(data = no_crs)
#'
#' # Downsample.
#'
#' ggplot() +
#'   geom_spatraster(data = no_crs, maxcell = 25)
#' }
#'
geom_spatraster <- function(
  mapping = aes(),
  data,
  na.rm = TRUE,
  show.legend = NA,
  inherit.aes = FALSE,
  interpolate = FALSE,
  maxcell = 500000,
  use_coltab = TRUE,
  mask_projection = FALSE,
  ...
) {
  check_spatraster(data, "geom_spatraster")
  check_bool(na.rm)
  check_bool(inherit.aes)
  check_bool(interpolate)
  check_maxcell(maxcell)
  check_bool(use_coltab)
  check_bool(mask_projection)

  if (anyDuplicated(names(data))) {
    data <- make_safe_names(data)
  }

  # Warn when an RGB raster should use the RGB geom.
  if (terra::has.RGB(data)) {
    cli::cli_alert_warning(paste(
      "RGB specification detected. Use",
      "{.fun tidyterra::geom_spatraster_rgb}",
      "instead."
    ))
  }

  # 1. Work with aes ----

  dots <- list(...)
  raster_names <- names(data)

  prepared <- prepare_aes_spatraster(mapping, raster_names, dots)

  # Use prepared data.
  mapping <- prepared$map

  # Keep the alpha layer separate from the displayed layer. This allows users to
  # map `fill` and `alpha` to different raster layers.
  alpha_data <- NULL
  if (is_character(prepared$alphalayer)) {
    alpha_data <- terra::subset(data, prepared$alphalayer)
  }

  # Check whether the `SpatRaster` needs to be subset.
  if (is_character(prepared$namelayer)) {
    # Subset the layer from the data.
    data <- terra::subset(data, prepared$namelayer)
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
    geom = ggplot2::GeomRaster,
    position = "identity",
    inherit.aes = inherit.aes,
    show.legend = show.legend,
    params = list(
      na.rm = na.rm,
      # Extra params
      maxcell = maxcell,
      interpolate = interpolate,
      alpha_spatraster = alpha_data,
      mask_projection = mask_projection,
      ...
    )
  )

  # From ggspatial.
  # If the `SpatRaster` has a CRS, add an empty `geom_sf()` to train scales.
  # This mimics using the first layer CRS as the base CRS for `coord_sf()`.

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

  if (all(use_coltab, any(terra::has.colors(data)))) {
    layer_spatrast <- c(layer_spatrast, scale_fill_coltab(data = data))
  }

  layer_spatrast
}

# Stat ----

StatTerraSpatRaster <- ggplot2::ggproto(
  "StatTerraSpatRaster",
  ggplot2::Stat,
  required_aes = "spatraster",
  default_aes = ggplot2::aes(
    lyr = lyr,
    group = lyr,
    spatraster = after_stat(spatraster)
  ),
  extra_params = c(
    "maxcell",
    "na.rm",
    "coord_crs",
    "alpha_spatraster",
    "mask_projection"
  ),
  compute_layer = function(self, data, params, layout) {
    warn_overlapping_layers(data, "geom_spatraster")
    # Add the coordinate CRS so it can be forwarded to `compute_group()`.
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
    alpha_spatraster = NULL,
    mask_projection = FALSE
  ) {
    # Extract the raster from the current group.
    rast <- data$spatraster[[1]]

    # Reproject if needed.
    rast <- reproject_raster_on_stat(rast, coord_crs, mask = mask_projection)
    alpha_rast <- alpha_spatraster
    if (!is_null(alpha_rast)) {
      alpha_rast <- prepare_alpha_spatraster(
        alpha_rast,
        rast,
        coord_crs,
        mask = mask_projection
      )
    }

    # Convert to a data frame and prepare output.
    data_end <- pivot_longer_spat(rast)
    if (!is_null(alpha_rast)) {
      alpha_tbl <- pivot_longer_spat(alpha_rast)
      alpha_tbl <- remove_columns(alpha_tbl, "lyr")
      names(alpha_tbl)[names(alpha_tbl) == "value"] <- "alpha"
      data_end <- dplyr::left_join(data_end, alpha_tbl, by = c("x", "y"))
    }
    data_rest <- data

    # Drop the raster payload before joining to reduce the output size.
    data_rest$spatraster <- NA

    data <- dplyr::left_join(data_end, data_rest, by = "lyr")
    data
  }
)

# Helpers ----

#' Remove columns by name before plotting
#'
#' @param x A table of plotting data.
#' @param rem Column names to exclude.
#' @returns The remaining columns in their original order.
#' @noRd
remove_columns <- function(x, rem) {
  tokeep <- setdiff(names(x), rem)
  clean <- x[, tokeep]
  clean
}

#' Project a raster onto the plotting grid
#'
#' @param raster A `SpatRaster` to plot.
#' @param coords_crs Target CRS from the plot coordinates.
#' @param mask Whether to mask cells outside the input footprint during
#'   projection.
#' @returns A raster in the plotting CRS or the input if projection is
#'   unnecessary.
#' @noRd
reproject_raster_on_stat <- function(raster, coords_crs = NA, mask = FALSE) {
  # Check whether reprojection is needed.
  crs_terra <- pull_crs(raster)

  # Do not reproject rasters without a CRS.
  if (is_na(crs_terra)) {
    return(raster)
  }

  coord_crs <- pull_crs(coords_crs)

  if (is_na(coord_crs)) {
    cli::cli_abort(
      paste(
        "{.code geom_spatraster_*()} on {.cls SpatRaster} objects with CRS",
        "must be used with {.fun ggplot2::coord_sf}."
      ),
      call. = TRUE
    )
  }

  # Do not reproject when the CRS already matches.
  if (coord_crs == crs_terra) {
    return(raster)
  }

  init_rast <- raster
  tmpl <- terra::project(terra::rast(init_rast), coord_crs)
  k <- sqrt(terra::ncell(init_rast) / terra::ncell(tmpl))
  tmpl <- terra::rast(
    terra::ext(tmpl),
    crs = terra::crs(tmpl),
    nrows = max(1, round(terra::nrow(tmpl) * k)),
    ncols = max(1, round(terra::ncol(tmpl) * k))
  )

  proj_rast <- terra::project(init_rast, tmpl, mask = mask)
  proj_rast
}

#' Align an opacity raster with the plotted raster
#'
#' @param alpha_rast A raster of opacity values.
#' @param template_rast The raster that defines the target grid.
#' @param coord_crs Target CRS from the plot coordinates.
#' @param mask Whether to mask cells outside the input footprint during
#'   projection.
#' @returns An opacity raster aligned with the template.
#' @noRd
prepare_alpha_spatraster <- function(
  alpha_rast,
  template_rast,
  coord_crs = NA,
  mask = FALSE
) {
  alpha_rast <- reproject_raster_on_stat(alpha_rast, coord_crs, mask = mask)

  same_geom <- terra::compareGeom(
    alpha_rast,
    template_rast,
    stopOnError = FALSE
  )

  if (isTRUE(same_geom)) {
    return(alpha_rast)
  }

  terra::resample(alpha_rast, template_rast)
}

#' Stack raster layers for plotting and faceting
#'
#' @param x A `SpatRaster` with compatible layer types.
#' @returns A tibble with cell coordinates, layer names and values sorted by
#'   layer.
#' @noRd
pivot_longer_spat <- function(x) {
  tb <- as_tbl_internal(x)
  tb_pivot <- tidyr::pivot_longer(tb, -c(1, 2), names_to = "lyr")
  tb_pivot <- tb_pivot[order(tb_pivot$lyr), ]

  tb_pivot
}

#' Give user mappings precedence over default aesthetics
#'
#' Adapted from \CRANpkg{ggspatial}.
#'
#' @param user_mapping Aesthetic mappings supplied by the user.
#' @param default_mapping Fallback mappings for the layer.
#' @returns A combined aesthetic mapping.
#' @noRd
override_aesthetics <- function(user_mapping = NULL, default_mapping = NULL) {
  if (is_null(user_mapping) && is_null(default_mapping)) {
    ggplot2::aes()
  } else if (is_null(default_mapping)) {
    user_mapping
  } else if (is_null(user_mapping)) {
    default_mapping
  } else {
    all_aes_names <- unique(c(names(user_mapping), names(default_mapping)))
    new_aes <- c(user_mapping, default_mapping)[all_aes_names]
    class(new_aes) <- "uneval"
    new_aes
  }
}

#' Remove consumed aesthetics from a layer mapping
#'
#' @param mapping The layer mapping.
#' @param remove Names of aesthetics to discard.
#' @returns The mapping with the remaining aesthetics.
#' @noRd
cleanup_aesthetics <- function(mapping, remove = c("r", "g", "b", "fill")) {
  allaes <- names(mapping)
  keepaes <- setdiff(allaes, remove)
  new_aes <- mapping[keepaes]
  class(new_aes) <- "uneval"
  new_aes
}

#' Select a raster layer named by an aesthetic
#'
#' @param mapping The layer mapping.
#' @param data The input `SpatRaster`.
#' @param aes Name of the aesthetic that identifies the layer.
#' @param call The call to report in errors.
#' @returns A list with the selected data and the mapping without the consumed
#'   aesthetic. Both inputs pass through if the aesthetic is absent.
#' @noRd
select_spatraster_layer <- function(
  mapping,
  data,
  aes = "z",
  call = caller_env()
) {
  if (!aes %in% names(mapping)) {
    return(list(mapping = mapping, data = data))
  }

  namelayer <- vapply(mapping, rlang::as_label, character(1))[aes]

  if (!namelayer %in% names(data)) {
    cli::cli_abort(
      "Layer {.val {namelayer}} not found in {.arg data}.",
      call = call
    )
  }

  list(
    mapping = cleanup_aesthetics(mapping, aes),
    data = terra::subset(data, namelayer)
  )
}

#' Sample large rasters on a regular grid for plotting
#'
#' @param r A `SpatRaster`.
#' @param maxcell Target cell count for regular sampling.
#' @param inform Whether to report the sampled cell count.
#' @returns A regularly sampled raster if the cell count exceeds the target by
#'   more than 10% or the original raster otherwise.
#' @noRd
resample_spat <- function(r, maxcell = 50000, inform = TRUE) {
  if (terra::ncell(r) > 1.1 * maxcell) {
    r <- terra::spatSample(r, maxcell, as.raster = TRUE, method = "regular")
    if (isTRUE(inform)) {
      cli::cli_inform(paste(
        "{.cls SpatRaster} resampled to",
        "{.val {terra::ncell(r)}} cell{?s}."
      ))
    }
  }

  r
}

#' Identify the value type of each raster layer
#'
#' @param r A `SpatRaster`.
#' @returns A character vector identifying numeric, logical and factor layers in
#'   input order.
#' @noRd
spat_layer_class <- function(r) {
  cls <- rep("numeric", terra::nlyr(r))
  cls[terra::is.bool(r)] <- "logical"
  cls[terra::is.factor(r)] <- "factor"
  cls
}

#' Prepare layers of different types for a shared value column
#'
#' For mixed types, keep the layers compatible with the first layer. For factor
#' layers, try to combine their levels before stacking.
#'
#' @param r A `SpatRaster`.
#' @param fn Calling function name for diagnostics.
#' @returns A raster containing the layers that match the first layer type.
#' @noRd
check_mixed_cols <- function(r, fn = "tidyterra::geom_spat*") {
  col_classes <- spat_layer_class(r)

  # Treat double and integer values as numeric.
  col_classes <- gsub("integer|numeric|double", "numeric", col_classes)

  # Do nothing when all layers have the same class.
  if (length(unique(col_classes)) == 1) {
    # For factor layers, use `combineLevels()` when available.
    if (col_classes[1] == "factor") {
      rend <- try(terra::combineLevels(r), silent = TRUE)
      if (inherits(rend, "try-error")) {
        return(r)
      } else {
        return(rend)
      }
    }
    return(r)
  }

  # Otherwise, select the first class.

  final <- col_classes[1]

  # Work with indexes.
  extract_vars <- as.integer(which(col_classes == final))
  newr <- terra::subset(r, extract_vars)

  cli::cli_warn("Mixed layer classes found in {.fun {fn}}.")
  cli::cli_alert_warning(paste(
    "Plotting only{qty(length(extract_vars))}",
    "layer{?s} {.val {names(newr)}} of class {.cls {final}}."
  ))

  # For factor layers, use `combineLevels()` when available.
  if (final == "factor") {
    rend <- try(terra::combineLevels(newr), silent = TRUE)
    if (inherits(rend, "try-error")) {
      return(newr)
    } else {
      return(rend)
    }
  }

  newr
}

#' Resolve fill and alpha mappings for raster layers
#'
#' @param mapping Aesthetic mappings supplied to the layer.
#' @param raster_names Names of available raster layers.
#' @param dots Additional layer arguments, including fixed aesthetics.
#' @returns A list with the updated mapping and the layer selections for fill
#'   and alpha.
#' @noRd
prepare_aes_spatraster <- function(
  mapping = aes(),
  raster_names = NA,
  dots = list()
) {
  # Prepare aes for StatTerraSpatRaster
  mapinit <- cleanup_aesthetics(mapping, "group")

  mapinit <- override_aesthetics(
    mapinit,
    ggplot2::aes(
      spatraster = .data$spatraster,
      # For faceting
      lyr = .data$lyr,
      group = .data$lyr
    )
  )

  fill_from_dots <- "fill" %in% names(dots)
  alpha_from_dots <- "alpha" %in% names(dots)

  if (fill_from_dots && "fill" %in% names(mapinit)) {
    # Keep a NULL entry to prevent inheriting a plot-level fill mapping.
    mapinit["fill"] <- list(NULL)
  }

  result_obj <- list(namelayer = FALSE, alphalayer = FALSE, map = mapinit)

  if (!isTRUE(fill_from_dots)) {
    # Extract from aes
    fill_from_aes <- unname(vapply(mapinit, rlang::as_label, character(1))[
      "fill"
    ])
    fill_not_provided <- is_na(fill_from_aes)
    is_layer <- fill_from_aes %in% raster_names

    # If not provided add after_stat
    if (fill_not_provided) {
      result_obj$map <- override_aesthetics(
        mapinit,
        ggplot2::aes(fill = after_stat(.data$value))
      )
    }

    # If it is a layer need to override the fill value and keep the namelayer
    if (is_layer) {
      result_obj$map <- override_aesthetics(
        ggplot2::aes(fill = after_stat(.data$value)),
        result_obj$map
      )
      result_obj$namelayer <- fill_from_aes
    }
  }

  if (!isTRUE(alpha_from_dots)) {
    alpha_from_aes <- unname(vapply(mapinit, rlang::as_label, character(1))[
      "alpha"
    ])
    is_alpha_layer <- alpha_from_aes %in% raster_names

    if (is_alpha_layer) {
      result_obj$map <- override_aesthetics(
        ggplot2::aes(alpha = after_stat(.data$alpha)),
        result_obj$map
      )
      result_obj$alphalayer <- alpha_from_aes
    }
  }

  # Otherwise leave as it is
  result_obj
}
