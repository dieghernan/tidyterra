# Reconstruction helpers ----
#' Reconstruct a spatial object from its source metadata
#'
#' @param x A spatial object or a table with reconstruction attributes.
#' @returns A `SpatRaster` or `SpatVector` matching the original source.
#' @noRd
as_spat_internal <- function(x) {
  if (
    any(inherits(x, "SpatRaster"), isTRUE(attr(x, "source") == "SpatRaster"))
  ) {
    return(as_spatrast_attr(x))
  } else if (
    any(inherits(x, "SpatVector"), isTRUE(attr(x, "source") == "SpatVector"))
  ) {
    return(as_spatvect_attr(x))
  }

  cli::cli_abort(paste(
    "Cannot convert {.arg x} back to a {.cls Spat*} object.",
    "Required reconstruction attributes are missing."
  ))
}

#' Restore missing attributes without replacing current values
#'
#' @param x The object to update.
#' @param template An object that supplies missing attributes.
#' @returns The input with any missing attributes copied from the template.
#' @noRd
restore_attr <- function(x, template) {
  init_attr <- attributes(x)
  temp_attr <- attributes(template)

  addatt <- setdiff(names(temp_attr), names(init_attr))

  finalattr <- c(init_attr, temp_attr[addatt])

  attributes(x) <- finalattr

  x
}

# Selection and name helpers ----
#' Select all grouping variables by name inside a \CRANpkg{dplyr} verb
#'
#' @param vars Names of columns that must be present in the data.
#' @returns The columns selected by `dplyr::across()`.
#' @noRd
across_all_of <- function(vars) {
  dplyr::across(dplyr::all_of(vars))
}

#' Find an unused index name by adding a suffix on collision
#'
#' @param x Base name for the index.
#' @param y Object whose names must be avoided.
#' @returns The original name if available or a unique name with a numeric
#'   suffix.
#' @noRd
make_safe_index <- function(x, y) {
  nams <- names(y)

  i <- 1

  init_x <- x

  is_safe <- !(x %in% nams)

  while (isFALSE(is_safe)) {
    x <- paste0(init_x, "_", sprintf("%03d", i))
    i <- i + 1
    is_safe <- !(x %in% nams)
  }

  x
}

# Validation and message helpers ----
#' Check that opacity lies between zero and one
#'
#' @param alpha An opacity value.
#' @param call The call to report in errors.
#' @returns Invisible `NULL` on success or an error for invalid input.
#' @noRd
check_alpha <- function(alpha, call = caller_env()) {
  check_number_decimal(alpha, call = call)

  if (alpha < 0 || alpha > 1) {
    cli::cli_abort(
      "{.arg alpha} must be between {.val {0}} and {.val {1}}.",
      call = call
    )
  }

  invisible(NULL)
}

#' Validate palette opacity and color order
#'
#' @param alpha An opacity value between zero and one.
#' @param direction Palette direction, either 1 or -1.
#' @param call The call to report in errors.
#' @returns Invisible `NULL` on success or an error for invalid input.
#' @noRd
check_alpha_direction <- function(alpha, direction, call = caller_env()) {
  check_alpha(alpha, call = call)

  check_number_decimal(direction, call = call)

  if (!direction %in% c(-1L, 1L)) {
    cli::cli_abort(
      "{.arg direction} must be either {.val {1}} or {.val {-1}}.",
      call = call
    )
  }

  invisible(NULL)
}

#' Validate the cell count used for raster sampling
#'
#' @param maxcell A positive whole number or `Inf` to skip sampling.
#' @param call The call to report in errors.
#' @returns Invisible `NULL` on success or an error for invalid input.
#' @noRd
check_maxcell <- function(maxcell, call = caller_env()) {
  check_number_whole(maxcell, allow_infinite = TRUE, call = call)

  if (maxcell < 1) {
    cli::cli_abort(
      "{.arg maxcell} must be a whole number larger than or equal to 1.",
      call = call
    )
  }
}

#' Validate arguments shared by color generators
#'
#' @param n Number of colors to generate.
#' @param alpha Opacity between zero and one.
#' @param rev Whether to reverse the palette.
#' @param n_arg Argument label for the color count.
#' @param rev_arg Argument label for the reversal flag.
#' @param call The call to report in errors.
#' @returns Invisible `NULL` on success or an error for invalid input.
#' @noRd
check_color_args <- function(
  n,
  alpha,
  rev,
  n_arg = caller_arg(n),
  rev_arg = caller_arg(rev),
  call = caller_env()
) {
  check_number_whole(n, arg = n_arg, call = call)
  check_alpha(alpha, call = call)
  check_bool(rev, arg = rev_arg, call = call)
}

#' Check for a single logical value or `NULL`
#'
#' @param x Value to validate.
#' @param arg Argument label for diagnostics.
#' @param call The call to report in errors.
#' @returns Invisible `NULL` on success or an error for invalid input.
#' @noRd
check_bool_or_null <- function(x, arg = caller_arg(x), call = caller_env()) {
  check_bool(x, allow_null = TRUE, arg = arg, call = call)
}

#' Require an object of the requested spatial class
#'
#' @param x Object to validate.
#' @param class Expected class name.
#' @param ... Additional arguments for the error message.
#' @param arg Argument label for diagnostics.
#' @param call The call to report in errors.
#' @returns Invisible `NULL` on success or an error for invalid input.
#' @noRd
check_spat_class <- function(
  x,
  class,
  ...,
  arg = caller_arg(x),
  call = caller_env()
) {
  if (inherits(x, class)) {
    return(invisible(NULL))
  }

  cli::cli_abort(
    "{.arg {arg}} must be a {.cls {class}} object, not {.cls {class(x)}}.",
    ...,
    call = call
  )
}

#' Check for finite whole numbers and an optional vector length
#'
#' @param x Vector to validate.
#' @param ... Additional arguments passed to `cli::cli_abort()`.
#' @param length Required size or `NULL` to accept any size.
#' @param arg Argument label for diagnostics.
#' @param call The call to report in errors.
#' @returns Invisible `NULL` on success or an error for invalid input.
#' @noRd
check_number_whole_vector <- function(
  x,
  ...,
  length = NULL,
  arg = caller_arg(x),
  call = caller_env()
) {
  if (!is_missing(x)) {
    is_number <- is.numeric(x) && is_null(dim(x))
    is_whole <- is_number && all(!is.na(x) & is.finite(x) & x == floor(x))
    is_length <- is_null(length) || length(x) == length

    if (is_number && is_whole && is_length) {
      return(invisible(NULL))
    }
  }

  # nolint start
  what <- if (is_null(length)) {
    "a numeric vector of whole numbers"
  } else {
    paste0("a numeric vector of ", length, " whole numbers")
  }
  # nolint end

  cli::cli_abort(
    "{.arg {arg}} must be {what}, not {.cls {class(x)}}.",
    ...,
    call = call
  )
}

#' Validate a character vector and its missing values
#'
#' @param x Vector to validate.
#' @param ... Additional arguments passed to `cli::cli_abort()`.
#' @param allow_na Whether missing values are allowed.
#' @param arg Argument label for diagnostics.
#' @param call The call to report in errors.
#' @returns Invisible `NULL` on success or an error for invalid input.
#' @noRd
check_character_vector <- function(
  x,
  ...,
  allow_na = TRUE,
  arg = caller_arg(x),
  call = caller_env()
) {
  if (!is_missing(x)) {
    is_character_vector <- is_character(x) && is_null(dim(x))
    has_valid_na <- allow_na || !anyNA(x)

    if (is_character_vector && has_valid_na) {
      return(invisible(NULL))
    }
  }

  cli::cli_abort(
    "{.arg {arg}} must be a character vector, not {.cls {class(x)}}.",
    ...,
    call = call
  )
}

#' Require raster data for a raster-specific function
#'
#' @param data Input object to validate.
#' @param fn Function name for diagnostics.
#' @param call The call to report in errors.
#' @returns Invisible `NULL` on success or an error for invalid input.
#' @noRd
check_spatraster <- function(data, fn, call = caller_env()) {
  if (!inherits(data, "SpatRaster")) {
    cli::cli_abort(
      paste(
        "{.fun tidyterra::{fn}} only works with",
        "{.cls SpatRaster} objects, not {.cls {class(data)}}.",
        "See {.help terra::rast}."
      ),
      call = call
    )
  }

  invisible(NULL)
}

#' Check a palette name against the available choices
#'
#' @param palette Palette name to validate.
#' @param choices Supported palette names.
#' @param help Optional help topic to include in the error.
#' @param call The call to report in errors.
#' @returns Invisible `NULL` on success or an error for invalid input.
#' @noRd
check_palette <- function(palette, choices, help = NULL, call = caller_env()) {
  check_string(palette, call = call)
  check_character_vector(choices, call = call)

  if (palette %in% choices) {
    return(invisible(NULL))
  }

  if (is_null(help)) {
    cli::cli_abort("{.arg palette} is not a known palette.", call = call)
  }

  cli::cli_abort(
    paste(
      "{.arg palette} {.val {palette}} is not a known palette.",
      "See {.help {help}}."
    ),
    call = call
  )
}

#' Report a missing geometry column after pivoting
#'
#' @param call The call to report in the error.
#' @returns Always raises an error because the vector cannot be reconstructed.
#' @noRd
abort_lost_geometry_after_pivot <- function(call = caller_env()) {
  cli::cli_abort(
    paste0(
      "Cannot rebuild the {.cls SpatVector}. ",
      "The {.val geometry} column was lost after pivoting."
    ),
    call = call
  )
}

#' Warn when raster layers may overlap in the same panel
#'
#' @param data Plot data with panel and layer identifiers.
#' @param fn Function name for the warning.
#' @returns Invisible `NULL`. Warns if multiple layers map to a different number
#'   of panels.
#' @noRd
warn_overlapping_layers <- function(data, fn) {
  if (length(unique(data$PANEL)) == length(unique(data$lyr))) {
    return(invisible(NULL))
  }

  nly <- length(unique(data$lyr))
  if (nly <= 1) {
    return(invisible(NULL)) # nolint
  }

  cli::cli_alert_warning(paste(
    "{.fun tidyterra::{fn}}:",
    "Plotting {.val {nly}} overlapping layer{?s}:",
    "{.val {unique(data$lyr)}}. Either:"
  ))
  cli::cli_bullets(c(
    "*" = "Use {.code facet_wrap(~lyr)} to facet layers.",
    "*" = paste0(
      "Use {.code aes(fill = <name_of_layer>)} ",
      "to display a single layer."
    )
  ))

  invisible(NULL)
}

# Scale helpers ----
#' Build a continuous gradient from a palette function
#'
#' @param pal A function that generates a requested number of colors.
#' @param n Number of colors to use as gradient stops.
#' @returns A function mapping positions in the unit interval to colors.
#' @noRd
gradient_pal <- function(pal, n) {
  scales::gradient_n_pal(pal(n))
}

#' Build a discrete scale with explicit missing value handling
#'
#' @param aesthetics Aesthetics controlled by the scale.
#' @param palette A function that generates discrete colors.
#' @param ... Additional arguments passed to `ggplot2::discrete_scale()`.
#' @param na.translate Whether to display missing values.
#' @param drop Whether to omit unused levels.
#' @returns A discrete scale.
#' @noRd
discrete_pal_scale <- function(
  aesthetics,
  palette,
  ...,
  na.translate = FALSE,
  drop = TRUE
) {
  ggplot2::discrete_scale(
    aesthetics = aesthetics,
    palette = palette,
    na.translate = na.translate,
    drop = drop,
    ...
  )
}

#' Validate palette options before building a discrete scale
#'
#' @param aesthetics Aesthetics controlled by the scale.
#' @param palette A function that generates discrete colors.
#' @param alpha Opacity between zero and one.
#' @param direction Palette direction, either 1 or -1.
#' @param ... Additional arguments passed to the discrete scale.
#' @param na.translate Whether to display missing values.
#' @param drop Whether to omit unused levels.
#' @param call The call to report in errors.
#' @returns A discrete scale.
#' @noRd
pal_discrete_scale <- function(
  aesthetics,
  palette,
  alpha,
  direction,
  ...,
  na.translate,
  drop,
  call = caller_env()
) {
  check_alpha_direction(alpha, direction, call = call)
  check_bool(na.translate, call = call)
  check_bool(drop, call = call)

  discrete_pal_scale(
    aesthetics,
    palette,
    na.translate = na.translate,
    drop = drop,
    ...
  )
}

#' Build a gradient scale from a fixed or computed color count
#'
#' @param scale The scale constructor.
#' @param aesthetics Aesthetics controlled by the scale.
#' @param palette A function that generates colors.
#' @param n A color count or a function that returns it.
#' @param alpha Opacity between zero and one.
#' @param direction Palette direction, either 1 or -1.
#' @param ... Additional arguments for the scale constructor.
#' @param na.value Color for missing values.
#' @param guide Guide for the scale.
#' @param call The call to report in errors.
#' @returns The scale returned by the constructor.
#' @noRd
pal_gradient_scale <- function(
  scale,
  aesthetics,
  palette,
  n,
  alpha,
  direction,
  ...,
  na.value,
  guide,
  call = caller_env()
) {
  check_alpha_direction(alpha, direction, call = call)

  if (is_function(n)) {
    n <- n()
  }

  scale(
    aesthetics = aesthetics,
    palette = gradient_pal(palette, n),
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' Match tint colors to positions within the scale limits
#'
#' @param coltab A table of palette names, colors and break values.
#' @param palette Name of the palette to extract.
#' @param alpha Opacity between zero and one.
#' @param direction Palette direction, either 1 or -1.
#' @param values Optional positions to use instead of the stored breaks.
#' @param limits Optional range for rescaling the positions.
#' @param help Help topic for invalid palette names.
#' @param call The call to report in errors.
#' @returns A list of colors, rescaled positions and limits.
#' @noRd
tint_scale_params <- function(
  coltab,
  palette,
  alpha,
  direction,
  values,
  limits,
  help,
  call = caller_env()
) {
  check_palette(palette, coltab$pal, help = help, call = call)

  pal_cols <- coltab[coltab$pal == palette, ]
  colors <- as.character(pal_cols$hex)
  if (direction == -1) {
    colors <- rev(colors)
  }
  if (alpha != 1) {
    colors <- ggplot2::alpha(colors, alpha = alpha)
  }

  if (is_null(values)) {
    values <- pal_cols$limit
  }
  if (is_null(limits)) {
    limits <- range(values)
  }

  list(
    colors = colors,
    values = scales::rescale(values, from = limits),
    limits = limits
  )
}
