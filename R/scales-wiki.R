#' Gradient scales from **Wikipedia** color schemes
#'
#' @description
#'
#' Implementation based on the
#'
#' ```{r, echo=FALSE, results='asis'}
#' full_url <- paste0(
#'   "[Wikipedia Colorimetric conventions for topographic ",
#'   "maps](https://en.wikipedia.org/wiki/Wikipedia:",
#'   "WikiProject_Maps/Conventions/Topographic_maps)."
#' )
#'
#' cat(full_url)
#'
#' ```
#'
#' Three scales are provided:
#' - `scale_*_wiki_d()`: For discrete values.
#' - `scale_*_wiki_c()`: For continuous values.
#' - `scale_*_wiki_b()`: For binning continuous values.
#'
#' Additionally, a color palette `wiki.colors()` is provided. See also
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
#' @name scale_wiki
#'
#' @seealso
#' [terra::plot()], [ggplot2::scale_fill_viridis_c()].
#'
#' See also \CRANpkg{ggplot2} documentation on additional `...` arguments.
#'
#' @family gradients
#'
#' @importFrom ggplot2 alpha
#'
#' @inheritParams scale_cross_blended
#' @inheritParams ggplot2::scale_fill_viridis_b
#' @inheritParams ggplot2::continuous_scale
#'
#' @inheritDotParams ggplot2::discrete_scale breaks:drop
#' @inheritDotParams ggplot2::continuous_scale breaks:labels
#' @inheritDotParams ggplot2::binned_scale breaks:limits nice.breaks
#' @returns
#' A \CRANpkg{ggplot2} scale for the `fill` or `colour` aesthetic.
#' `wiki.colors()` returns a character vector of colors.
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
#' plot(volcano2_rast, col = wiki.colors(100))
#'
#' library(ggplot2)
#' ggplot() +
#'   geom_spatraster(data = volcano2_rast) +
#'   scale_fill_wiki_c()
#'
#' # Binned
#' ggplot() +
#'   geom_spatraster(data = volcano2_rast) +
#'   scale_fill_wiki_b(breaks = seq(70, 200, 10))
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
#'   scale_fill_wiki_d(na.value = "gray10")
#' }
scale_fill_wiki_d <- function(
  ...,
  alpha = 1,
  direction = 1,
  na.translate = FALSE,
  drop = TRUE
) {
  pal_discrete_scale(
    "fill",
    wiki_pal(alpha = alpha, direction = direction),
    alpha = alpha,
    direction = direction,
    na.translate = na.translate,
    drop = drop,
    ...
  )
}

#' @rdname scale_wiki
#' @export
scale_colour_wiki_d <- function(
  ...,
  alpha = 1,
  direction = 1,
  na.translate = FALSE,
  drop = TRUE
) {
  pal_discrete_scale(
    "colour",
    wiki_pal(alpha = alpha, direction = direction),
    alpha = alpha,
    direction = direction,
    na.translate = na.translate,
    drop = drop,
    ...
  )
}

#' @rdname scale_wiki
#' @usage NULL
#' @export
scale_color_wiki_d <- scale_colour_wiki_d

#' @rdname scale_wiki
#' @export
scale_fill_wiki_c <- function(
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "colourbar"
) {
  pal_gradient_scale(
    ggplot2::continuous_scale,
    "fill",
    wiki_pal(alpha = alpha, direction = direction),
    n = length(wiki_cols),
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname scale_wiki
#' @export
scale_colour_wiki_c <- function(
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "colourbar"
) {
  pal_gradient_scale(
    ggplot2::continuous_scale,
    "colour",
    wiki_pal(alpha = alpha, direction = direction),
    n = length(wiki_cols),
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname scale_wiki
#' @usage NULL
#' @export
scale_color_wiki_c <- scale_colour_wiki_c

#' @rdname scale_wiki
#' @export
scale_fill_wiki_b <- function(
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "coloursteps"
) {
  pal_gradient_scale(
    ggplot2::binned_scale,
    "fill",
    wiki_pal(alpha = alpha, direction = direction),
    n = length(wiki_cols),
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname scale_wiki
#' @export
scale_colour_wiki_b <- function(
  ...,
  alpha = 1,
  direction = 1,
  na.value = "transparent",
  guide = "coloursteps"
) {
  pal_gradient_scale(
    ggplot2::binned_scale,
    "colour",
    wiki_pal(alpha = alpha, direction = direction),
    n = length(wiki_cols),
    alpha = alpha,
    direction = direction,
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname scale_wiki
#' @usage NULL
#' @export
scale_color_wiki_b <- scale_colour_wiki_b

#' @rdname scale_wiki
#' @inheritParams grDevices::terrain.colors
#' @export
wiki.colors <- function(n, alpha = 1, rev = FALSE) {
  check_color_args(n, alpha, rev)

  n <- as.integer(n[1L])
  if (n > 0) {
    colors <- wiki_cols
    endcols <- tidyterra_ramp(colors, n, alpha, rev)
    endcols
  } else {
    character()
  }
}

#' Interpolate evenly spaced colors along a gradient
#'
#' @param colors Colors that define the gradient.
#' @param n Number of colors to generate.
#' @param alpha Opacity between zero and one.
#' @param rev Whether to reverse the colors.
#' @returns A vector of interpolated colors.
#' @noRd
tidyterra_ramp <- function(colors, n, alpha = 1, rev = FALSE) {
  if (rev) {
    colors <- rev(colors)
  }
  fn_cols <- scales::colour_ramp(colors, alpha = FALSE)
  endcols <- fn_cols(seq(0, 1, length.out = n))
  if (alpha != 1) {
    endcols <- ggplot2::alpha(endcols, alpha)
  }

  endcols
}

wiki_cols <- c(
  "#3F6B48",
  "#5F835E",
  "#7F9B74",
  "#A0B38B",
  "#C0CBA1",
  "#E1E4B8",
  "#EFEBC0",
  "#E8E1B6",
  "#DDD6AA",
  "#D3CA9D",
  "#CAB982",
  "#C3A76B",
  "#B9985A",
  "#AA8753",
  "#AC9A7C",
  "#BAAE9A",
  "#CAC3B8",
  "#E0DED8",
  "#F5F4F2"
)

#' Create a palette function based on `wiki.colors()`
#'
#' @param alpha Opacity between zero and one.
#' @param direction Palette direction, either 1 or -1.
#' @returns A function that takes a color count and returns that many colors.
#' @noRd
wiki_pal <- function(alpha = 1, direction = 1) {
  function(n) {
    pal <- wiki.colors(n, rev = direction != 1, alpha = alpha)

    pal
  }
}
