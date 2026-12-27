#' Row operations for [`SpatVector`][terra::vect] objects
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Methods for the [dplyr::rows_insert()] family on [`SpatVector`][terra::vect]
#'   objects.
#'
#' @rdname rows.SpatVector
#' @name rows.SpatVector
#'
#' @seealso [dplyr::rows_insert()].
#'
#' @family dplyr.rows
#' @family dplyr.pairs
#'
#' @importFrom dplyr rows_insert
#'
#' @inheritParams dplyr::rows_insert
#'
#' @param x A `SpatVector`.
#' @param y A data frame, `sf` object or `SpatVector`.
#' @returns A [`SpatVector`][terra::vect] object.
#'
#' @section Methods:
#'
#' Implementation of the **generic** [dplyr::rows_insert()] method family for
#' [`SpatVector`][terra::vect] objects.
#'
#' Row operations update attributes while preserving the geometry column. When
#' inserting data frame rows without geometry, the output contains empty
#' geometries for the new rows.
#'
#' @encoding UTF-8
#' @export
#' @examples
#' v <- terra::vect(system.file("extdata/cyl.gpkg", package = "tidyterra"))
#'
#' rows_update(
#'   v,
#'   tibble::tibble(cpro = "05", name = "New name"),
#'   by = "cpro"
#' )
#'
#' rows_insert(
#'   v,
#'   tibble::tibble(cpro = "99", name = "New province"),
#'   by = "cpro"
#' )
rows_insert.SpatVector <- function(
  x,
  y,
  by = NULL,
  ...,
  conflict = c("error", "ignore"),
  copy = FALSE,
  in_place = FALSE
) {
  rows_apply_spat(
    x,
    y,
    dplyr::rows_insert,
    by = by,
    ...,
    conflict = conflict,
    copy = copy,
    in_place = in_place,
    empty_geometry = TRUE
  )
}

#' @export
dplyr::rows_insert

#' @rdname rows.SpatVector
#' @importFrom dplyr rows_append
#' @export
rows_append.SpatVector <- function(x, y, ..., copy = FALSE, in_place = FALSE) {
  rows_apply_spat(
    x,
    y,
    dplyr::rows_append,
    ...,
    copy = copy,
    in_place = in_place,
    empty_geometry = TRUE
  )
}

#' @export
dplyr::rows_append

#' @rdname rows.SpatVector
#' @importFrom dplyr rows_update
#' @export
rows_update.SpatVector <- function(
  x,
  y,
  by = NULL,
  ...,
  unmatched = c("error", "ignore"),
  copy = FALSE,
  in_place = FALSE
) {
  rows_apply_spat(
    x,
    y,
    dplyr::rows_update,
    by = by,
    ...,
    unmatched = unmatched,
    copy = copy,
    in_place = in_place
  )
}

#' @export
dplyr::rows_update

#' @rdname rows.SpatVector
#' @importFrom dplyr rows_patch
#' @export
rows_patch.SpatVector <- function(
  x,
  y,
  by = NULL,
  ...,
  unmatched = c("error", "ignore"),
  copy = FALSE,
  in_place = FALSE
) {
  rows_apply_spat(
    x,
    y,
    dplyr::rows_patch,
    by = by,
    ...,
    unmatched = unmatched,
    copy = copy,
    in_place = in_place
  )
}

#' @export
dplyr::rows_patch

#' @rdname rows.SpatVector
#' @importFrom dplyr rows_upsert
#' @export
rows_upsert.SpatVector <- function(
  x,
  y,
  by = NULL,
  ...,
  copy = FALSE,
  in_place = FALSE
) {
  rows_apply_spat(
    x,
    y,
    dplyr::rows_upsert,
    by = by,
    ...,
    copy = copy,
    in_place = in_place,
    empty_geometry = TRUE
  )
}

#' @export
dplyr::rows_upsert

#' @rdname rows.SpatVector
#' @importFrom dplyr rows_delete
#' @export
rows_delete.SpatVector <- function(
  x,
  y,
  by = NULL,
  ...,
  unmatched = c("error", "ignore"),
  copy = FALSE,
  in_place = FALSE
) {
  rows_apply_spat(
    x,
    y,
    dplyr::rows_delete,
    by = by,
    ...,
    unmatched = unmatched,
    copy = copy,
    in_place = in_place
  )
}

#' @export
dplyr::rows_delete

#' Apply a row operation and reconstruct the spatial result
#'
#' @param x The target `SpatVector`.
#' @param y Rows to apply to the target.
#' @param fun The row operation to run on the two tables.
#' @param ... Additional arguments passed to the row operation.
#' @param empty_geometry Whether to supply empty geometries for input rows.
#' @returns A `SpatVector` with grouping restored from the result.
#' @noRd
rows_apply_spat <- function(x, y, fun, ..., empty_geometry = FALSE) {
  x_tbl <- as_tbl_internal(x)
  y_tbl <- rows_y_tbl(y, x, empty_geometry = empty_geometry)

  out <- fun(x_tbl, y_tbl, ...)
  out <- restore_attr(out, x_tbl)

  spat <- as_spat_internal(out)
  group_prepare_spat(spat, out)
}

#' Prepare incoming rows for a spatial row operation
#'
#' @param y An object containing the incoming rows.
#' @param template The target vector that supplies spatial metadata.
#' @param empty_geometry Whether to supply empty geometries for input rows.
#' @returns A table of incoming rows compatible with the target.
#' @noRd
rows_y_tbl <- function(y, template, empty_geometry = FALSE) {
  if (inherits(y, "sf")) {
    y <- as_spatvector(y)
  }

  if (inherits(y, "SpatVector")) {
    y <- crs_compare(y, template, 2)
    return(as_tbl_internal(y))
  }

  y <- as_tibble(y)

  if (empty_geometry && !"geometry" %in% names(y)) {
    y$geometry <- NA_character_
  }

  if ("geometry" %in% names(y)) {
    attr(y, "source") <- "SpatVector"
    attr(y, "crs") <- terra::crs(template)
    attr(y, "geomtype") <- terra::geomtype(template)
  }

  y
}
