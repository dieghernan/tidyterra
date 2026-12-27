#' Gradient scales for hypsometric and bathymetric tints
#'
#' @description
#'
#' Implementation of a selection of gradient palettes available in
#' [cpt-city](https://phillips.shef.ac.uk/pub/cpt-city/).
#'
#' The following scales and palettes are provided:
#'
#' - `scale_*_hypso_d()`: For discrete values.
#' - `scale_*_hypso_c()`: For continuous values.
#' - `scale_*_hypso_b()`: For binning continuous values.
#' - `hypso.colors()`: A gradient color palette. See also
#'   [grDevices::terrain.colors()] for details.
#'
#' An additional set of scales is provided. These scales can act as
#' [hypsometric (or bathymetric)
#' tints](https://en.wikipedia.org/wiki/Hypsometric_tints).
#'
#' - `scale_*_hypso_tint_d()`: For discrete values.
#' - `scale_*_hypso_tint_c()`: For continuous values.
#' - `scale_*_hypso_tint_b()`: For binning continuous values.
#' - `hypso.colors2()`: A gradient color palette. See also
#'   [grDevices::terrain.colors()] for details.
#'
#' See **Details**.
#' Use `scale_fill_hypso_tint_c(palette = "gmt_globe")` for continuous
#' hypsometric tints. Use `scale_fill_hypso_c()` for a continuous gradient.
#'
#' Additional arguments `...` are passed to:
#' - Discrete values: [ggplot2::discrete_scale()].
#' - Continuous values: [ggplot2::continuous_scale()].
#' - Binned continuous values: [ggplot2::binned_scale()].
#'
#' \CRANpkg{tidyterra} documents only a selection of these additional
#' arguments, so check the \CRANpkg{ggplot2} functions listed above to see the
#' full range of arguments accepted by these scales.
#'
#' @source
#'
#' cpt-city: <https://phillips.shef.ac.uk/pub/cpt-city/>.
#'
#' @name scale_hypso
#'
#' @seealso
#' [hypsometric_tints_db], [terra::plot()], [terra::minmax()],
#' [ggplot2::scale_fill_viridis_c()]
#'
#' See also \CRANpkg{ggplot2} documentation on additional `...` arguments.
#'
#' @family gradients
#'
#' @inheritParams scale_cross_blended
#' @inheritDotParams ggplot2::discrete_scale breaks:drop
#' @inheritDotParams ggplot2::continuous_scale breaks:labels
#' @inheritDotParams ggplot2::binned_scale breaks:limits nice.breaks
#' @param palette A valid palette name. The name is matched to the list of
#'   available palettes, ignoring upper vs. lower case. See
#'   [hypsometric_tints_db] for more information. The available values are
#'   listed below.
#'
#' ```{r, echo=FALSE, results="asis", message = FALSE, warning = FALSE}
#'
#' suppressPackageStartupMessages(library(dplyr))
#' hypsometric_tints_db |>
#'   pull(pal) |>
#'   unique() %>%
#'   paste0('`"', ., '"`', collapse = ", ") |>
#'   paste0(".") |>
#'   cat()
#'
#' ```
#' @returns
#' A \CRANpkg{ggplot2} scale for the `fill` or `colour` aesthetic.
#' `hypso.colors()` and `hypso.colors2()` return a character vector of colors.
#'
#' @encoding UTF-8
#' @export
#' @examples
#' library(ggplot2)
#' library(tidyterra)
#'
#' elevation <- terra::rast(nrows = 2, ncols = 2, vals = c(-100, 0, 500, 1000))
#' ggplot() +
#'   geom_spatraster(data = elevation) +
#'   scale_fill_hypso_tint_c(palette = "gmt_globe")
#'
#' \donttest{
#' filepath <- system.file("extdata/volcano2.tif", package = "tidyterra")
#'
#' library(terra)
#' volcano2_rast <- rast(filepath)
#'
#' # Palette
#' plot(volcano2_rast, col = hypso.colors(100, palette = "wiki-2.0_hypso"))
#'
#' # Palette with uneven colors
#' plot(volcano2_rast, col = hypso.colors2(100, palette = "wiki-2.0_hypso"))
#'
#' library(ggplot2)
#' ggplot() +
#'   geom_spatraster(data = volcano2_rast) +
#'   scale_fill_hypso_c(palette = "colombia_hypso")
#'
#' # Full map with true tints
#'
#' f_asia <- system.file("extdata/asia.tif", package = "tidyterra")
#' asia <- rast(f_asia)
#'
#' ggplot() +
#'   geom_spatraster(data = asia) +
#'   scale_fill_hypso_tint_c(
#'     palette = "etopo1",
#'     labels = scales::label_number(),
#'     breaks = c(-10000, 0, 5000, 8000),
#'     guide = guide_colorbar(reverse = TRUE)
#'   ) +
#'   labs(fill = "elevation (m)") +
#'   theme(
#'     legend.position = "bottom",
#'     legend.title.position = "top",
#'     legend.key.width = rel(3),
#'     legend.ticks = element_line(colour = "black", linewidth = 0.3),
#'     legend.direction = "horizontal"
#'   )
#'
#' # Binned
#' ggplot() +
#'   geom_spatraster(data = volcano2_rast) +
#'   scale_fill_hypso_b(breaks = seq(70, 200, 25), palette = "wiki-2.0_hypso")
#'
#' # With breaks
#' ggplot() +
#'   geom_spatraster(data = volcano2_rast) +
#'   scale_fill_hypso_b(
#'     breaks = seq(75, 200, 25),
#'     palette = "wiki-2.0_hypso"
#'   )
#'
#' # With discrete values
#' factor <- volcano2_rast |> mutate(cats = cut(elevation,
#'   breaks = c(100, 120, 130, 150, 170, 200),
#'   labels = c(
#'     "Very Low", "Low", "Average", "High",
#'     "Very High"
#'   )
#' ))
#'
#' ggplot() +
#'   geom_spatraster(data = factor, aes(fill = cats)) +
#'   scale_fill_hypso_d(na.value = "gray10", palette = "dem_poster")
#'
#' # Tint version
#' ggplot() +
#'   geom_spatraster(data = factor, aes(fill = cats)) +
#'   scale_fill_hypso_tint_d(na.value = "gray10", palette = "dem_poster")
#' }
scale_fill_hypso_d <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  na.translate = FALSE,
  drop = TRUE
) {
  pal_discrete_scale(
    "fill",
    hypso_pal(alpha = alpha, direction = direction, palette = palette),
    alpha = alpha,
    direction = direction,
    na.translate = na.translate,
    drop = drop,
    ...
  )
}

#' @rdname scale_hypso
#' @export
scale_colour_hypso_d <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  na.translate = FALSE,
  drop = TRUE
) {
  pal_discrete_scale(
    "colour",
    hypso_pal(alpha = alpha, direction = direction, palette = palette),
    alpha = alpha,
    direction = direction,
    na.translate = na.translate,
    drop = drop,
    ...
  )
}

#' @rdname scale_hypso
#' @export
scale_fill_hypso_c <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "colourbar"
) {
  pal_gradient_scale(
    ggplot2::continuous_scale,
    "fill",
    hypso_pal(alpha = alpha, direction = direction, palette = palette),
    n = function() {
      nrow(extract_pal(tidyterra::hypsometric_tints_db, palette = palette))
    },
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}
#' @rdname scale_hypso
#' @export
scale_colour_hypso_c <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "colourbar"
) {
  pal_gradient_scale(
    ggplot2::continuous_scale,
    "colour",
    hypso_pal(alpha = alpha, direction = direction, palette = palette),
    n = function() {
      nrow(extract_pal(tidyterra::hypsometric_tints_db, palette = palette))
    },
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}
#' @rdname scale_hypso
#' @export
scale_fill_hypso_b <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "coloursteps"
) {
  pal_gradient_scale(
    ggplot2::binned_scale,
    "fill",
    hypso_pal(alpha = alpha, direction = direction, palette = palette),
    n = function() {
      nrow(extract_pal(tidyterra::hypsometric_tints_db, palette = palette))
    },
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}
#' @rdname scale_hypso
#' @export
scale_colour_hypso_b <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "coloursteps"
) {
  pal_gradient_scale(
    ggplot2::binned_scale,
    "colour",
    hypso_pal(alpha = alpha, direction = direction, palette = palette),
    n = function() {
      nrow(extract_pal(tidyterra::hypsometric_tints_db, palette = palette))
    },
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname scale_hypso
#'
#' @inheritParams wiki.colors
#' @export
#' @examples
#' # Display all the cpt-city palettes
#'
#' pals <- unique(hypsometric_tints_db$pal)
#'
#' # Helper function for plotting
#'
#' ncols <- 128
#' rowcol <- grDevices::n2mfrow(length(pals))
#'
#' opar <- par(no.readonly = TRUE)
#' par(mfrow = rowcol, mar = rep(1, 4))
#'
#' for (i in pals) {
#'   image(
#'     x = seq(1, ncols), y = 1, z = as.matrix(seq(1, ncols)),
#'     col = hypso.colors(ncols, i), main = i,
#'     ylab = "", xaxt = "n", yaxt = "n", bty = "n"
#'   )
#' }
#' par(opar)
hypso.colors <- function(n, palette = "etopo1_hypso", alpha = 1, rev = FALSE) {
  check_color_args(n, alpha, rev)

  n <- as.integer(n[1L])
  if (n > 0) {
    paltab <- extract_pal(tidyterra::hypsometric_tints_db, palette = palette)
    colors <- as.character(paltab$hex)
    endcols <- tidyterra_ramp(colors, n, alpha, rev)
    endcols
  } else {
    character()
  }
}

#' @details
#'
#' On `scale_*_hypso_tint_*` palettes, the position of the gradients and
#' the limits of the palette are redefined. Instead of treating the color
#' palette as a continuous gradient, they are rescaled to act as a hypsometric
#' tint. These tints roughly correspond to the following values:
#' - Blue colors: Negative values.
#' - Green colors: Values from 0 to 1,000.
#' - Browns: Values from 1,000 to 4,000.
#' - Whites: Values above 4,000.
#'
#' These ranges vary depending on the palette definition (see
#' [hypsometric_tints_db] for an example of how this can be achieved).
#'
#' The palette setup may not always be suitable for your specific data. For
#' example, a [`SpatRaster`][terra::rast] of small parts of the globe (and
#' with a limited range of elevations) may not be well represented. As an
#' example, a `SpatRaster` with values in the range `[100, 200]` appears
#' almost as a uniform color. This can be adjusted using the `limits`/`values`
#' arguments.
#'
#' When passing the `limits` argument to `scale_*_hypso_tint_*`, the colors are
#' restricted to those specified by this argument, keeping the distribution of
#' the tint. You can combine this with `oob`, for example
#' `oob = scales::oob_squish`, to avoid blank pixels in the plot.
#'
#' `hypso.colors2()` provides a gradient color palette where the distance
#' between colors differs depending on the type of color. In contrast,
#' `hypso.colors()` provides a uniform gradient across colors. See
#' **Examples**.
#'
#' @rdname scale_hypso
#' @export
scale_fill_hypso_tint_d <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  na.translate = FALSE,
  drop = TRUE
) {
  pal_discrete_scale(
    "fill",
    hypso_pal2(alpha = alpha, direction = direction, palette = palette),
    alpha = alpha,
    direction = direction,
    na.translate = na.translate,
    drop = drop,
    ...
  )
}
#' @rdname scale_hypso
#' @export
scale_colour_hypso_tint_d <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  na.translate = FALSE,
  drop = TRUE
) {
  pal_discrete_scale(
    "colour",
    hypso_pal2(alpha = alpha, direction = direction, palette = palette),
    alpha = alpha,
    direction = direction,
    na.translate = na.translate,
    drop = drop,
    ...
  )
}
#' @rdname scale_hypso
#' @export
scale_fill_hypso_tint_c <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  values = NULL,
  limits = NULL,
  na.value = "transparent",
  guide = "colourbar"
) {
  check_alpha_direction(alpha, direction)

  scale_params <- tint_scale_params(
    coltab = tidyterra::hypsometric_tints_db,
    palette = palette,
    alpha = alpha,
    direction = direction,
    values = values,
    limits = limits,
    help = "tidyterra::hypsometric_tints_db"
  )

  ggplot2::scale_fill_gradientn(
    ...,
    colors = scale_params$colors,
    values = scale_params$values,
    limits = scale_params$limits,
    na.value = na.value,
    guide = guide
  )
}
#' @rdname scale_hypso
#' @export
scale_colour_hypso_tint_c <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  values = NULL,
  limits = NULL,
  na.value = "transparent",
  guide = "colourbar"
) {
  check_alpha_direction(alpha, direction)

  scale_params <- tint_scale_params(
    coltab = tidyterra::hypsometric_tints_db,
    palette = palette,
    alpha = alpha,
    direction = direction,
    values = values,
    limits = limits,
    help = "tidyterra::hypsometric_tints_db"
  )

  ggplot2::scale_colour_gradientn(
    ...,
    colors = scale_params$colors,
    values = scale_params$values,
    limits = scale_params$limits,
    na.value = na.value,
    guide = guide
  )
}

#' @rdname scale_hypso
#' @export
scale_fill_hypso_tint_b <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  values = NULL,
  limits = NULL,
  na.value = "transparent",
  guide = "coloursteps"
) {
  check_alpha_direction(alpha, direction)

  scale_params <- tint_scale_params(
    coltab = tidyterra::hypsometric_tints_db,
    palette = palette,
    alpha = alpha,
    direction = direction,
    values = values,
    limits = limits,
    help = "tidyterra::hypsometric_tints_db"
  )

  ggplot2::scale_fill_stepsn(
    ...,
    colors = scale_params$colors,
    values = scale_params$values,
    limits = scale_params$limits,
    na.value = na.value,
    guide = guide
  )
}
#' @rdname scale_hypso
#' @export
scale_colour_hypso_tint_b <- function(
  palette = "etopo1_hypso",
  ...,
  alpha = 1,
  direction = 1,
  values = NULL,
  limits = NULL,
  na.value = "transparent",
  guide = "coloursteps"
) {
  check_alpha_direction(alpha, direction)

  scale_params <- tint_scale_params(
    coltab = tidyterra::hypsometric_tints_db,
    palette = palette,
    alpha = alpha,
    direction = direction,
    values = values,
    limits = limits,
    help = "tidyterra::hypsometric_tints_db"
  )

  ggplot2::scale_colour_stepsn(
    ...,
    colors = scale_params$colors,
    values = scale_params$values,
    limits = scale_params$limits,
    na.value = na.value,
    guide = guide
  )
}
#' @rdname scale_hypso
#' @export
#' @examples
#' # Display all version 2 cpt-city palettes.
#'
#' pals <- unique(hypsometric_tints_db$pal)
#'
#' # Helper function for plotting
#'
#' ncols <- 128
#' rowcol <- grDevices::n2mfrow(length(pals))
#'
#' opar <- par(no.readonly = TRUE)
#' par(mfrow = rowcol, mar = rep(1, 4))
#'
#' for (i in pals) {
#'   image(
#'     x = seq(1, ncols), y = 1, z = as.matrix(seq(1, ncols)),
#'     col = hypso.colors2(ncols, i), main = i,
#'     ylab = "", xaxt = "n", yaxt = "n", bty = "n"
#'   )
#' }
#' par(opar)
hypso.colors2 <- function(n, palette = "etopo1_hypso", alpha = 1, rev = FALSE) {
  check_color_args(n, alpha, rev)

  n <- as.integer(n[1L])
  if (n > 0) {
    paltab <- extract_pal(tidyterra::hypsometric_tints_db, palette = palette)
    colors <- as.character(paltab$hex)
    limits <- sort(as.integer(paltab$limit))
    endcols <- tidyterra_ramp2(colors, n, alpha, rev, limits)
    endcols
  } else {
    character()
  }
}

# Helpers

#' Interpolate colors at unevenly spaced positions
#'
#' @param colors Colors that define the gradient.
#' @param n Number of colors to generate.
#' @param alpha Opacity between zero and one.
#' @param rev Whether to reverse the colors.
#' @param limits Position of each color before rescaling to the unit interval.
#' @returns A vector of interpolated colors.
#' @noRd
tidyterra_ramp2 <- function(colors, n, alpha = 1, rev = FALSE, limits) {
  if (rev) {
    colors <- rev(colors)
  }
  # Rescale limits
  limits <- scales::rescale(limits)
  fn_cols <- scales::gradient_n_pal(colors, values = limits)
  endcols <- fn_cols(seq(0, 1, length.out = n))
  if (alpha != 1) {
    endcols <- ggplot2::alpha(endcols, alpha)
  }

  endcols
}

#' Create a palette function based on `hypso.colors()`
#'
#' @param alpha Opacity between zero and one.
#' @param direction Palette direction, either 1 or -1.
#' @param palette Name of the palette to use.
#' @returns A function that takes a color count and returns that many colors.
#' @noRd
hypso_pal <- function(alpha = 1, direction = 1, palette) {
  function(n) {
    pal <- hypso.colors(
      n,
      rev = direction != 1,
      alpha = alpha,
      palette = palette
    )

    pal
  }
}

#' Create a palette function based on `hypso.colors2()`
#'
#' @param alpha Opacity between zero and one.
#' @param direction Palette direction, either 1 or -1.
#' @param palette Name of the palette to use.
#' @returns A function that takes a color count and returns that many colors.
#' @noRd
hypso_pal2 <- function(alpha = 1, direction = 1, palette) {
  function(n) {
    pal <- hypso.colors2(
      n,
      rev = direction != 1,
      alpha = alpha,
      palette = palette
    )

    pal
  }
}

#' @rdname scale_hypso
#' @usage NULL
#' @export
scale_color_hypso_d <- scale_colour_hypso_d

#' @rdname scale_hypso
#' @usage NULL
#' @export
scale_color_hypso_tint_d <- scale_colour_hypso_tint_d

#' @rdname scale_hypso
#' @usage NULL
#' @export
scale_color_hypso_c <- scale_colour_hypso_c

#' @rdname scale_hypso
#' @usage NULL
#' @export
scale_color_hypso_tint_c <- scale_colour_hypso_tint_c

#' @rdname scale_hypso
#' @usage NULL
#' @export
scale_color_hypso_b <- scale_colour_hypso_b

#' @rdname scale_hypso
#' @usage NULL
#' @export
scale_color_hypso_tint_b <- scale_colour_hypso_tint_b
