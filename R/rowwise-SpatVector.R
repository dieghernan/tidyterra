#' Group [`SpatVector`][terra::vect] objects by rows
#'
#' @description
#'
#' `rowwise()` lets you compute on a [`SpatVector`][terra::vect] one row at a
#'   time.
#' This is most useful when a vectorized function does not exist.
#'
#' Most \CRANpkg{dplyr} verb implementations in \CRANpkg{tidyterra} preserve
#' row-wise grouping. The exception is [summarise.SpatVector()], which returns
#' a grouped [`SpatVector`][terra::vect]. You can explicitly ungroup with
#' [ungroup.SpatVector()] or [as_tibble()], or convert to a grouped
#' [`SpatVector`][terra::vect] with [group_by.SpatVector()].
#'
#' @details
#'
#' See **Details** on [dplyr::rowwise()].
#'
#' @rdname rowwise.SpatVector
#' @name rowwise.SpatVector
#'
#' @section Methods:
#'
#' Implementation of the **generic** [dplyr::rowwise()] method for
#' [`SpatVector`][terra::vect] objects.
#'
#' @param data A `SpatVector` object. See **Methods**.
#' @param ... <[`tidy-select`][dplyr::dplyr_tidy_select]> Variables to be
#'   preserved when calling [summarise.SpatVector()]. This is typically a set
#'   of variables whose combination uniquely identifies each row. See
#'   [dplyr::rowwise()].
#'
#'   Unlike [group_by.SpatVector()], you cannot create new variables here.
#'   Instead, you can select multiple variables, for example with
#'   [everything()].
#'
#' @returns A [`SpatVector`][terra::vect] object with updated grouping metadata.
#'
#' @seealso [dplyr::rowwise()].
#'
#' @family dplyr.groups
#'
#' @importFrom dplyr rowwise
#' @inheritSection group_by.SpatVector Grouping metadata
#'
#' @encoding UTF-8
#' @export
#' @examples
#' library(terra)
#' library(dplyr)
#'
#' v <- terra::vect(system.file("shape/nc.shp", package = "sf"))
#'
#' # Select new births
#' nb <- v |>
#'   select(starts_with("NWBIR")) |>
#'   glimpse()
#'
#' # Compute the mean of NWBIR for each geometry.
#' nb |>
#'   rowwise() |>
#'   mutate(nb_mean = mean(c(NWBIR74, NWBIR79)))
#'
#' # Additional examples
#' \donttest{
#' # Use c_across() to select many variables more easily.
#' nb |>
#'   rowwise() |>
#'   mutate(m = mean(c_across(NWBIR74:NWBIR79)))
#'
#' # Compute the minimum of x and y in each row
#'
#' nb |>
#'   rowwise() |>
#'   mutate(min = min(c_across(NWBIR74:NWBIR79)))
#'
#' # Summarize.
#' v |>
#'   rowwise() |>
#'   summarise(mean_bir = mean(BIR74, BIR79)) |>
#'   glimpse() |>
#'   autoplot(aes(fill = mean_bir))
#'
#' # Supply a variable to be kept
#' v |>
#'   mutate(id2 = as.integer(CNTY_ID / 100)) |>
#'   rowwise(id2) |>
#'   summarise(mean_bir = mean(BIR74, BIR79)) |>
#'   glimpse() |>
#'   autoplot(aes(fill = as.factor(id2)))
#' }
rowwise.SpatVector <- function(data, ...) {
  # Use the package method.
  x <- data

  data <- as_tibble(data)

  # Add rowwise
  newrow <- dplyr::rowwise(data, ...)

  regen <- cbind(x[, 0], newrow)

  # Add groups/rows metadata
  regen <- group_prepare_spat(regen, newrow)

  regen
}

#' @export
dplyr::rowwise

# Helpers
#' Detect rowwise data frames before restoring groups
#'
#' @param x An object to inspect.
#' @returns A logical scalar indicating whether the object inherits from
#'   `rowwise_df`.
#' @noRd
is_rowwise_df <- function(x) {
  inherits(x, "rowwise_df")
}

#' Detect rowwise grouping metadata on a spatial vector
#'
#' @param x A `SpatVector`.
#' @returns A logical scalar indicating whether the vector has rowwise groups.
#' @noRd
is_rowwise_spatvector <- function(x) {
  att <- attributes(x)

  if (all(att$tblclass == "rowwise_df", inherits(att$groups, "tbl_df"))) {
    return(TRUE)
  }

  FALSE
}
