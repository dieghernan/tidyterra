#' Apply a function to each [`SpatVector`][terra::vect] group
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' [dplyr::group_map()] and [dplyr::group_modify()] are functions in the style
#' of \CRANpkg{purrr} that can be used to iterate on grouped
#' [`SpatVector`][terra::vect] objects.
#'
#' @details
#' Each conceptual group is exposed to `.f` with two pieces of information:
#' `.x`, the subset of rows for the group as a [`SpatVector`][terra::vect], and
#' `.y`, a one-row [tibble][tibble::tbl_df] with one column per grouping
#' variable that identifies the group.
#'
#' These methods also work on ungrouped [`SpatVector`][terra::vect] objects. In
#' that case, `.f` is applied to the entire object and `.y` is a one-row
#' [tibble][tibble::tbl_df] with no columns.
#'
#' @rdname group_map.SpatVector
#' @name group_map.SpatVector
#'
#' @section Methods:
#'
#' Implementation of the **generic** [dplyr::group_map()] method family for
#' [`SpatVector`][terra::vect] objects.
#'
#' `group_map()` applies `.f` to each group and returns a list.
#' `group_modify()` requires `.f` to return [`SpatVector`][terra::vect] objects
#'   and binds the
#' results.
#'
#' @inheritParams dplyr::group_map
#'
#' @param .data A grouped or ungrouped `SpatVector`.
#' @param .f A function called with `.x`, a `SpatVector` containing the rows
#'   for one group, and `.y`, a [tibble][tibble::tbl_df] with the group keys.
#' @returns
#' `group_map()` returns a list of results from calling `.f` on each group.
#' `group_modify()` returns a [`SpatVector`][terra::vect] object and requires
#' `.f` to return [`SpatVector`][terra::vect] objects.
#'
#' @seealso [dplyr::group_map()], [dplyr::group_modify()].
#'
#' @family dplyr.group_functions
#'
#' @importFrom dplyr group_map
#'
#' @keywords internal
#' @encoding UTF-8
#' @export
#' @examples
#' v <- terra::vect(system.file("extdata/cyl.gpkg", package = "tidyterra"))
#' v$grp <- rep(c("A", "B"), length.out = nrow(v))
#'
#' group_map(group_by(v, grp), ~ nrow(.x))
#'
#' group_modify(group_by(v, grp), ~ mutate(.x, key = .y$grp))
group_map.SpatVector <- function(.data, .f, ..., .keep = FALSE) {
  .f <- rlang::as_function(.f)

  keys <- dplyr::group_keys(.data)
  groups <- group_split(.data, .keep = .keep)

  Map(function(.x, .y) .f(.x, .y, ...), groups, split_keys(keys))
}

#' @export
dplyr::group_map

#' @rdname group_map.SpatVector
#' @importFrom dplyr group_modify
#' @export
group_modify.SpatVector <- function(.data, .f, ..., .keep = FALSE) {
  mapped <- group_map(.data, .f, ..., .keep = .keep)

  if (length(mapped) == 0) {
    return(.data[0, ])
  }

  if (!all(vapply(mapped, inherits, logical(1), "SpatVector"))) {
    cli::cli_abort(paste0(
      "{.fun group_modify.SpatVector} requires {.arg .f} to return ",
      "{.cls SpatVector} objects."
    ))
  }

  bind_spat_rows(mapped)
}

#' @export
dplyr::group_modify

#' Split a table of group keys into one tibble per group
#'
#' @param keys A tibble of distinct grouping keys.
#' @returns A list of single-row tibbles. Empty input yields a list containing
#'   one empty tibble.
#' @noRd
split_keys <- function(keys) {
  if (nrow(keys) == 0) {
    return(list(tibble::tibble()))
  }

  lapply(seq_len(nrow(keys)), function(i) keys[i, , drop = FALSE])
}
