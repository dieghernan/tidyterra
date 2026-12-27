#' Gradient scales from princess color schemes
#'
#' @description
#'
#' Implementation of the gradient palettes presented in
#' <https://leahsmyth.github.io/Princess-Colour-Schemes/index.html>. Three
#' scales are provided:
#' - `scale_*_princess_d()`: For discrete values.
#' - `scale_*_princess_c()`: For continuous values.
#' - `scale_*_princess_b()`: For binning continuous values.
#'
#' Additionally, a color palette `princess.colors()` is provided. See also
#' [grDevices::terrain.colors()] for details.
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
#' @source <https://github.com/LeahSmyth/Princess-Colour-Schemes>.
#'
#' @name scale_princess
#'
#' @seealso [terra::plot()], [ggplot2::scale_fill_viridis_c()].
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
#'   available palettes, ignoring upper vs. lower case. The available values
#'   are listed below.
#'
#' ```{r, echo=FALSE, results="asis", message = FALSE, warning = FALSE}
#'
#' suppressPackageStartupMessages(library(dplyr))
#' princess_db |>
#'   pull(pal) |>
#'   unique() %>%
#'   paste0('`"', ., '"`', collapse = ", ") |>
#'   paste0(".") |>
#'   cat()
#'
#' ```
#'
#' @returns
#' A \CRANpkg{ggplot2} scale for the `fill` or `colour` aesthetic.
#' `princess.colors()` returns a character vector of colors.
#'
#' @encoding UTF-8
#' @export
#' @examples
#' \donttest{
#' filepath <- system.file("extdata/volcano2.tif", package = "tidyterra")
#'
#' library(terra)
#' volcano2_rast <- rast(filepath)
#'
#' # Palette
#' plot(volcano2_rast, col = princess.colors(100))
#'
#' library(ggplot2)
#' ggplot() +
#'   geom_spatraster(data = volcano2_rast) +
#'   scale_fill_princess_c()
#'
#' # Binned
#' ggplot() +
#'   geom_spatraster(data = volcano2_rast) +
#'   scale_fill_princess_b(breaks = seq(70, 200, 10), palette = "denmark")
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
#'   scale_fill_princess_d(na.value = "gray10", palette = "maori")
#' }
scale_fill_princess_d <- function(
  palette = "snow",
  ...,
  alpha = 1,
  direction = 1,
  na.translate = FALSE,
  drop = TRUE
) {
  pal_discrete_scale(
    "fill",
    princess_pal(alpha = alpha, direction = direction, palette = palette),
    alpha = alpha,
    direction = direction,
    na.translate = na.translate,
    drop = drop,
    ...
  )
}
#' @rdname scale_princess
#' @export
scale_colour_princess_d <- function(
  palette = "snow",
  ...,
  alpha = 1,
  direction = 1,
  na.translate = FALSE,
  drop = TRUE
) {
  pal_discrete_scale(
    "colour",
    princess_pal(alpha = alpha, direction = direction, palette = palette),
    alpha = alpha,
    direction = direction,
    na.translate = na.translate,
    drop = drop,
    ...
  )
}

#' @rdname scale_princess
#' @export
scale_fill_princess_c <- function(
  palette = "snow",
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "colourbar"
) {
  pal_gradient_scale(
    ggplot2::continuous_scale,
    "fill",
    princess_pal(alpha = alpha, direction = direction, palette = palette),
    n = function() nrow(extract_pal(tidyterra::princess_db, palette = palette)),
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname scale_princess
#' @export
scale_colour_princess_c <- function(
  palette = "snow",
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "colourbar"
) {
  pal_gradient_scale(
    ggplot2::continuous_scale,
    "colour",
    princess_pal(alpha = alpha, direction = direction, palette = palette),
    n = function() nrow(extract_pal(tidyterra::princess_db, palette = palette)),
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname scale_princess
#' @export
scale_fill_princess_b <- function(
  palette = "snow",
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "coloursteps"
) {
  pal_gradient_scale(
    ggplot2::binned_scale,
    "fill",
    princess_pal(alpha = alpha, direction = direction, palette = palette),
    n = function() nrow(extract_pal(tidyterra::princess_db, palette = palette)),
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname scale_princess
#' @export
scale_colour_princess_b <- function(
  palette = "snow",
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "coloursteps"
) {
  pal_gradient_scale(
    ggplot2::binned_scale,
    "colour",
    princess_pal(alpha = alpha, direction = direction, palette = palette),
    n = function() nrow(extract_pal(tidyterra::princess_db, palette = palette)),
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname scale_princess
#'
#' @inheritParams wiki.colors
#' @export
#' @examples
#'
#' # Display all the princess palettes
#'
#' pals <- unique(princess_db$pal)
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
#'     col = princess.colors(ncols, i), main = i,
#'     ylab = "", xaxt = "n", yaxt = "n", bty = "n"
#'   )
#' }
#' par(opar)
princess.colors <- function(n, palette = "snow", alpha = 1, rev = FALSE) {
  check_color_args(n, alpha, rev)

  n <- as.integer(n[1L])
  if (n > 0) {
    paltab <- extract_pal(tidyterra::princess_db, palette = palette)
    colors <- as.character(paltab$hex)
    endcols <- tidyterra_ramp(colors, n, alpha, rev)
    endcols
  } else {
    character()
  }
}

#' Create a palette function based on `princess.colors()`
#'
#' @param alpha Opacity between zero and one.
#' @param direction Palette direction, either 1 or -1.
#' @param palette Name of the palette to use.
#' @returns A function that takes a color count and returns that many colors.
#' @noRd
princess_pal <- function(alpha = 1, direction = 1, palette) {
  function(n) {
    pal <- princess.colors(
      n,
      rev = direction != 1,
      alpha = alpha,
      palette = palette
    )

    pal
  }
}

#' @rdname scale_princess
#' @usage NULL
#' @export
scale_color_princess_d <- scale_colour_princess_d

#' @rdname scale_princess
#' @usage NULL
#' @export
scale_color_princess_c <- scale_colour_princess_c

#' @rdname scale_princess
#' @usage NULL
#' @export
scale_color_princess_b <- scale_colour_princess_b
