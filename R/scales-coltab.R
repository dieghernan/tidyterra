#' Discrete scales based on [`SpatRaster`][terra::rast] color tables
#'
#' @description
#'
#' Some categorical [`SpatRaster`][terra::rast] objects may have an associated
#'   color table.
#' These functions generate scales and color vectors based on the color table
#' from [terra::coltab()] associated with a `SpatRaster`.
#'
#' You can also get a vector of colors named with the corresponding factor with
#' [get_coltab_pal()].
#'
#' Additional arguments `...` are passed to
#' [ggplot2::discrete_scale()].
#'
#' \CRANpkg{tidyterra} documents only a selection of these additional
#' arguments, so check [ggplot2::discrete_scale()] to see the full range of
#' arguments accepted.
#'
#' @rdname scale_coltab
#'
#' @name scale_coltab
#'
#' @inheritParams scale_cross_blended
#'
#' @inheritDotParams ggplot2::discrete_scale breaks:drop
#'
#' @param data,x A `SpatRaster` with one or more color tables.
#'   See [terra::has.colors()].
#'
#' @param alpha The alpha transparency: could be `NA` or a number in \[0,1\].
#'   See argument `alpha` in [scale_fill_terrain_d()].
#'
#' @returns
#' A \CRANpkg{ggplot2} scale for the `fill` or `colour` aesthetic.
#' If no color table is available, the scale functions return a blank layer.
#' `get_coltab_pal()` returns a named character vector of colors, or `NULL` if
#' `x` is not a [`SpatRaster`][terra::rast] object with a color table.
#'
#' @seealso
#' [terra::coltab()], [ggplot2::discrete_scale()],
#' [ggplot2::scale_fill_manual()].
#'
#' @family gradients
#' @encoding UTF-8
#' @export
#' @examples
#' library(terra)
#' # Geological Eras
#' # Spanish Geological Survey (IGME)
#'
#' r <- rast(system.file("extdata/cyl_era.tif", package = "tidyterra"))
#'
#' plot(r)
#'
#' # Get the color table palette.
#' coltab_pal <- get_coltab_pal(r)
#'
#' coltab_pal
#'
#' \donttest{
#' # With ggplot2 + tidyterra
#' library(ggplot2)
#'
#' gg <- ggplot() +
#'   geom_spatraster(data = r)
#'
#' # Default plot
#' gg
#'
#' # With color tables
#' gg +
#'   scale_fill_coltab(data = r)
#' }
scale_fill_coltab <- function(
  data,
  ...,
  alpha = NA,
  na.translate = FALSE,
  na.value = "transparent",
  drop = TRUE
) {
  check_bool(na.translate)
  check_bool(drop)

  getcols <- get_coltab_pal(data)
  if (is_null(getcols)) {
    return(ggplot2::geom_blank())
  }
  if (!is_na(alpha)) {
    check_alpha(alpha)
    getcols <- ggplot2::alpha(getcols, alpha = alpha)
  }

  if (isTRUE(na.translate)) {
    # Drop names so `NA` handling follows ggplot2's manual scale behavior.
    getcols <- unname(getcols)
  }

  ggplot2::scale_fill_manual(
    ...,
    values = getcols,
    na.translate = na.translate,
    na.value = na.value,
    drop = drop
  )
}

#' @rdname scale_coltab
#' @export
scale_colour_coltab <- function(
  data,
  ...,
  alpha = NA,
  na.translate = FALSE,
  na.value = "transparent",
  drop = TRUE
) {
  check_bool(na.translate)
  check_bool(drop)

  getcols <- get_coltab_pal(data)
  if (is_null(getcols)) {
    return(ggplot2::geom_blank())
  }

  if (!is_na(alpha)) {
    check_alpha(alpha)
    getcols <- ggplot2::alpha(getcols, alpha = alpha)
  }

  if (isTRUE(na.translate)) {
    # Drop names so `NA` handling follows ggplot2's manual scale behavior.
    getcols <- unname(getcols)
  }

  ggplot2::scale_colour_manual(
    ...,
    values = getcols,
    na.translate = na.translate,
    na.value = na.value,
    drop = drop
  )
}

#' @rdname scale_coltab
#' @usage NULL
#' @export
scale_color_coltab <- scale_colour_coltab

#' @rdname scale_coltab
#' @export
get_coltab_pal <- function(x) {
  if (!inherits(x, "SpatRaster")) {
    cli::cli_alert_info(paste(
      "{.fun tidyterra::get_coltab_pal} only works with",
      "{.cls SpatRaster} objects, not {.cls {class(x)}}.",
      "Returning {.val NULL}."
    ))
    return(NULL)
  }

  if (!any(terra::has.colors(x))) {
    cli::cli_alert_info(
      "{.arg x} does not have a color table. Returning {.val NULL}."
    )
    return(NULL)
  }
  # Fill missing color tables before extracting labels.
  iter <- seq_len(terra::nlyr(x))[!terra::has.colors(x)]
  if (length(iter) > 0 && min(iter) > 0) {
    for (h in iter) {
      # Assign a generated color table.
      tmpr <- terra::subset(x, h)
      vals <- as.factor(pull(tmpr))
      terra::values(tmpr) <- vals
      df <- as_tibble(terra::cats(tmpr)[[1]])

      coltb <- data.frame(t(col2rgb(
        terrain.colors(nrow(df), rev = TRUE),
        alpha = TRUE
      )))
      coltbend <- cbind(df[, 1], coltb)
      terra::coltab(tmpr) <- coltbend
      # Replace the layer with its color-table version.
      x[[h]] <- tmpr
    }
  }

  lcats <- terra::cats(x)
  # Get active categories by layer.
  actcats <- lapply(seq_len(terra::nlyr(x)), function(p) {
    terra::activeCat(x[[p]])
  })

  # Prepare category data frames.
  lcats <- lapply(seq_len(terra::nlyr(x)), function(i) {
    i_df <- lcats[[i]]
    if (is_null(i_df)) {
      return(NULL)
    }
    actcat <- unlist(actcats[i])
    df <- i_df[, c(1, actcat + 1)]
    names(df) <- c("id", "label")

    df
  })

  # Add a sequence suffix to layer names.
  nm <- paste0(names(x), "_", seq_len(terra::nlyr(x)))

  names(lcats) <- nm
  cats_end <- dplyr::bind_rows(lcats, .id = "layer")

  # Get cols
  cols_alpha_l <- tt_terra_coltab(x)
  cols_alpha_l <- lapply(cols_alpha_l, function(j) {
    if (is_null(j)) {
      return(NULL)
    }

    df <- j[, seq_len(5)]
    names(df) <- c("id", "r", "g", "b", "a")

    df
  })
  names(cols_alpha_l) <- nm
  cols_end <- dplyr::bind_rows(cols_alpha_l, .id = "layer")

  # Join and create
  tojoin <- intersect(names(cats_end), names(cols_end))

  finaltab <- dplyr::left_join(cats_end, cols_end, by = tojoin)

  # Create palette
  colfields <- finaltab[, c("r", "g", "b", "a")]

  colfields <- tidyr::drop_na(colfields)

  # Check if alpha is relevant
  has_alpha <- any(colfields$a < 255)

  if (has_alpha) {
    namedpal <- rgb(
      red = colfields$r,
      green = colfields$g,
      blue = colfields$b,
      alpha = colfields$a,
      maxColorValue = 255
    )
  } else {
    namedpal <- rgb(colfields, maxColorValue = 255)
  }
  # Same length as names
  nms <- unique(finaltab[["label"]])

  # Complete NAs with terrain.cols
  if (!identical(length(namedpal), length(nms))) {
    namedpal <- c(namedpal, terrain.colors(length(nms)))
    namedpal <- namedpal[seq_along(nms)]
  }

  names(namedpal) <- nms

  namedpal
}

#' Read raster color tables with `terra::coltab()`
#'
#' @param x A `SpatRaster`.
#' @returns The layer color tables returned by `terra::coltab()`.
#' @noRd
tt_terra_coltab <- function(x) {
  terra::coltab(x)
}
