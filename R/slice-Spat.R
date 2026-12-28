#' Subset cells/rows/columns/geometries using their positions
#'
#' @description
#'
#' `slice()` selects cells, rows, columns or geometries by integer position.
#' For a `SpatVector`, you can select, remove or duplicate geometries.
#' For a `SpatRaster`, repeated indices select each cell only once.
#'
#' To select cells by their coordinates, use [filter.SpatRaster()].
#'
#' It includes helpers for common use cases:
#'
#' - `slice_head()` and `slice_tail()` select the first or last
#'   cells/geometries.
#' - `slice_sample()` randomly selects cells/geometries.
#' - `slice_rows()` and `slice_cols()` subset entire rows or columns of a
#'   [`SpatRaster`][terra::rast].
#' - `slice_colrows()` subsets regions of the `SpatRaster` by row and column
#'   position of a `SpatRaster`.
#'
#' You can get a skeleton of your [`SpatRaster`][terra::rast] with the cell,
#'   column and row
#' index with [as_coordinates()].
#'
#' See **Methods** for details.
#'
#' @rdname slice.Spat
#' @name slice.Spat
#'
#' @section \CRANpkg{terra} equivalent:
#'
#' [terra::subset()] and [terra::spatSample()].
#'
#' @section Methods:
#'
#' Implementation of the **generic** [dplyr::slice()] methods for `Spat*`
#' objects.
#'
#' ## [`SpatRaster`][terra::rast]
#'
#' The result is a [`SpatRaster`][terra::rast] with the CRS and resolution of
#'   the input and
#' the values of the selected cells, columns or rows.
#'
#' Use `.keep_extent = TRUE` to preserve the extent of `.data` on the output.
#' The non-selected cells have a value of `NA`.
#' If `slice_min()` or `slice_max()` selects no cells, the result is an
#' all-`NA` raster with the original extent.
#'
#' ## [`SpatVector`][terra::vect]
#'
#' The result is a [`SpatVector`][terra::vect] where the attributes of the
#'   selected
#' geometries are preserved. If `.data` is a
#' [grouped][is_grouped_spatvector] `SpatVector`, the operation will be
#' performed on each group, so that (e.g.) `slice_head(df, n = 5)` will select
#' the first five rows in each group.
#'
#' @inheritParams mutate.Spat
#' @inheritParams dplyr::slice
#'
#' @param .preserve For a grouped `SpatVector`, `TRUE` retains the input
#'   grouping structure and `FALSE` (the default) recalculates it from the
#'   result. Ignored for `SpatRaster` objects.
#' @param .keep_extent Logical. If `TRUE`, preserve the extent of the input
#'   raster and set unselected cells to `NA`.
#' @param ... <[`data-masking`][rlang::args_data_masking]> Integer row values.
#'   Provide either positive values to keep or negative values to drop.
#'   The values provided must be either all positive or all negative. Indices
#'   beyond the number of rows in the input are silently ignored. See
#'   **Methods**.
#'
#' @param cols,rows Integer column and row values of the `SpatRaster`.
#' @param inverse If `TRUE`, `.data` is inverse-masked to the given selection.
#'   See [terra::mask()].
#' @param na.rm Logical. If `TRUE` (the default), exclude cells with a missing
#'   value in any layer before ranking them with `slice_min()` or
#'   `slice_max()`.
#'
#' @seealso
#' [dplyr::slice()], [terra::spatSample()], [as_coordinates()],
#' [filter.SpatRaster()].
#'
#' @family dplyr.rows
#'
#' @importFrom dplyr slice
#'
#' @inherit select.Spat return
#'
#' @encoding UTF-8
#' @export
#' @examples
#'
#' library(terra)
#'
#' f <- system.file("extdata/cyl_temp.tif", package = "tidyterra")
#' r <- rast(f)
#'
#' # Slice first 100 cells
#' r |>
#'   slice(1:100) |>
#'   plot()
#'
#' # Rows
#' r |>
#'   slice_rows(1:30) |>
#'   plot()
#'
#' # Cols
#' r |>
#'   slice_cols(-(20:50)) |>
#'   plot()
#'
#' # Spatial sample
#' r |>
#'   slice_sample(prop = 0.2) |>
#'   plot()
#'
#' # Slice regions
#' r |>
#'   slice_colrows(
#'     cols = c(20:40, 60:80),
#'     rows = -c(1:20, 30:50)
#'   ) |>
#'   plot()
#'
#' # Group-wise operation with SpatVector objects
#' v <- terra::vect(system.file("ex/lux.shp", package = "terra"))
#'
#' \donttest{
#' glimpse(v) |> autoplot(aes(fill = NAME_1))
#'
#' gv <- v |> group_by(NAME_1)
#' # All slice helpers operate per group, silently truncating to the group
#' # size.
#' gv |>
#'   slice_head(n = 1) |>
#'   glimpse() |>
#'   autoplot(aes(fill = NAME_1))
#' gv |>
#'   slice_tail(n = 1) |>
#'   glimpse() |>
#'   autoplot(aes(fill = NAME_1))
#' gv |>
#'   slice_min(AREA, n = 1) |>
#'   glimpse() |>
#'   autoplot(aes(fill = NAME_1))
#' gv |>
#'   slice_max(AREA, n = 1) |>
#'   glimpse() |>
#'   autoplot(aes(fill = NAME_1))
#' }
slice.SpatRaster <- function(
  .data,
  ...,
  .preserve = FALSE,
  .keep_extent = FALSE
) {
  check_bool(.keep_extent)

  # Create skeleton
  skeleton <- as_coordinates(.data)

  sliced <- dplyr::slice(skeleton, ...)

  keepcells <- sliced$cellindex

  # Mask cells outside the selection.

  tonas <- setdiff(skeleton$cellindex, keepcells)

  newrast <- .data
  newrast[tonas] <- NA

  # With keep_extent we just replaced the cells with NAs
  if (.keep_extent) {
    return(newrast)
  }

  # Crop to selected range
  range <- range(keepcells)
  keepindex <- seq(range[1], range[2], by = 1)
  newrast <- newrast[keepindex, drop = FALSE]

  newrast
}
#' @rdname slice.Spat
#' @export
slice.SpatVector <- function(.data, ..., .by = NULL, .preserve = FALSE) {
  # Use the package method.
  tbl <- as_tibble(.data)
  ind <- make_safe_index("tterra_index", tbl)
  tbl[[ind]] <- seq_len(nrow(tbl))
  sliced <- dplyr::slice(tbl, ..., .by = {{ .by }}, .preserve = .preserve)

  # Regenerate the `SpatVector`.
  vend <- .data[as.integer(sliced[[ind]]), ]

  vend <- group_prepare_spat(vend, sliced)

  vend
}
#' @rdname slice.Spat
#' @importFrom dplyr slice_head
#' @export
slice_head.SpatRaster <- function(.data, ..., n, prop, .keep_extent = FALSE) {
  check_bool(.keep_extent)

  # Create skeleton
  skeleton <- as_coordinates(.data)

  sliced <- dplyr::slice_head(skeleton, ..., n = n, prop = prop)

  keepcells <- sliced$cellindex

  # Mask cells outside the selection.
  tonas <- setdiff(skeleton$cellindex, keepcells)

  newrast <- .data
  newrast[tonas] <- NA

  # With keep_extent we just replaced the cells with NAs
  if (.keep_extent) {
    return(newrast)
  }

  newrast <- newrast[keepcells, drop = FALSE]

  newrast
}

#' @rdname slice.Spat
#' @export
slice_head.SpatVector <- function(.data, ..., n, prop, by = NULL) {
  # Use the package method.
  tbl <- as_tibble(.data)
  ind <- make_safe_index("tterra_index", tbl)
  tbl[[ind]] <- seq_len(nrow(tbl))

  sliced <- dplyr::slice_head(tbl, ..., n = n, prop = prop, by = {{ by }})

  # Regenerate the `SpatVector`.
  vend <- .data[as.integer(sliced[[ind]]), ]

  vend <- group_prepare_spat(vend, sliced)

  vend
}

#' @rdname slice.Spat
#' @importFrom dplyr slice_tail
#' @export
slice_tail.SpatRaster <- function(.data, ..., n, prop, .keep_extent = FALSE) {
  check_bool(.keep_extent)

  # Create skeleton
  skeleton <- as_coordinates(.data)

  sliced <- dplyr::slice_tail(skeleton, ..., n = n, prop = prop)

  keepcells <- sliced$cellindex

  # Mask cells outside the selection.
  tonas <- setdiff(skeleton$cellindex, keepcells)

  newrast <- .data
  newrast[tonas] <- NA

  # With keep_extent we just replaced the cells with NAs
  if (.keep_extent) {
    return(newrast)
  }

  newrast <- newrast[keepcells, drop = FALSE]

  newrast
}

#' @rdname slice.Spat
#' @export
slice_tail.SpatVector <- function(.data, ..., n, prop, by = NULL) {
  # Use the package method.
  tbl <- as_tibble(.data)
  ind <- make_safe_index("tterra_index", tbl)
  tbl[[ind]] <- seq_len(nrow(tbl))

  sliced <- dplyr::slice_tail(tbl, ..., n = n, prop = prop, by = {{ by }})

  # Regenerate the `SpatVector`.
  vend <- .data[as.integer(sliced[[ind]]), ]

  vend <- group_prepare_spat(vend, sliced)

  vend
}

#' @rdname slice.Spat
#' @importFrom dplyr slice_min
#' @export
slice_min.SpatRaster <- function(
  .data,
  order_by,
  ...,
  n,
  prop,
  with_ties = TRUE,
  .keep_extent = FALSE,
  na.rm = TRUE
) {
  check_bool(.keep_extent)
  check_bool(with_ties)
  check_bool(na.rm)

  # Create skeleton
  skeleton <- as_coordinates(.data)
  values <- as_tibble(.data, na.rm = FALSE, xy = FALSE)

  # Fix names just in case
  names(skeleton) <- paste0(names(skeleton), ".tidyterra")

  # Add values
  skeleton <- dplyr::bind_cols(skeleton, values)

  # Remove NAs
  if (na.rm) {
    skeleton <- tidyr::drop_na(skeleton)
  }

  sliced <- dplyr::slice_min(
    skeleton,
    order_by = {{ order_by }},
    ...,
    n = n,
    prop = prop,
    with_ties = with_ties
  )

  keepcells <- sliced$cellindex.tidyterra

  # Mask all unselected cells, including those excluded before ranking.
  tonas <- setdiff(seq_len(terra::ncell(.data)), keepcells)

  newrast <- .data
  newrast[tonas] <- NA

  # An empty selection has no extent to crop to.
  if (.keep_extent || length(keepcells) == 0L) {
    return(newrast)
  }

  # Crop to selected range
  range <- range(keepcells)
  keepindex <- seq(range[1], range[2], by = 1)
  newrast <- newrast[keepindex, drop = FALSE]

  newrast
}

#' @rdname slice.Spat
#' @export
slice_min.SpatVector <- function(
  .data,
  order_by,
  ...,
  n,
  prop,
  by = NULL,
  with_ties = TRUE,
  na_rm = FALSE
) {
  # Use the package method.
  tbl <- as_tibble(.data)
  ind <- make_safe_index("tterra_index", tbl)
  tbl[[ind]] <- seq_len(nrow(tbl))

  sliced <- dplyr::slice_min(
    tbl,
    order_by = {{ order_by }},
    ...,
    n = n,
    prop = prop,
    by = {{ by }},
    with_ties = with_ties,
    na_rm = na_rm
  )

  # Regenerate the `SpatVector`.
  vend <- .data[as.integer(sliced[[ind]]), ]

  vend <- group_prepare_spat(vend, sliced)

  vend
}

#' @rdname slice.Spat
#' @importFrom dplyr slice_max
#' @export
slice_max.SpatRaster <- function(
  .data,
  order_by,
  ...,
  n,
  prop,
  with_ties = TRUE,
  .keep_extent = FALSE,
  na.rm = TRUE
) {
  check_bool(.keep_extent)
  check_bool(with_ties)
  check_bool(na.rm)

  # Create skeleton
  skeleton <- as_coordinates(.data)
  values <- as_tibble(.data, na.rm = FALSE, xy = FALSE)

  # Fix names just in case
  names(skeleton) <- paste0(names(skeleton), ".tidyterra")

  # Add values
  skeleton <- dplyr::bind_cols(skeleton, values)

  # Remove NAs
  if (na.rm) {
    skeleton <- tidyr::drop_na(skeleton)
  }

  sliced <- dplyr::slice_max(
    skeleton,
    order_by = {{ order_by }},
    ...,
    n = n,
    prop = prop,
    with_ties = with_ties
  )

  keepcells <- sliced$cellindex.tidyterra

  # Mask all unselected cells, including those excluded before ranking.
  tonas <- setdiff(seq_len(terra::ncell(.data)), keepcells)

  newrast <- .data
  newrast[tonas] <- NA

  # An empty selection has no extent to crop to.
  if (.keep_extent || length(keepcells) == 0L) {
    return(newrast)
  }

  # Crop to selected range
  range <- range(keepcells)
  keepindex <- seq(range[1], range[2], by = 1)
  newrast <- newrast[keepindex, drop = FALSE]

  newrast
}

#' @rdname slice.Spat
#' @export
slice_max.SpatVector <- function(
  .data,
  order_by,
  ...,
  n,
  prop,
  by = NULL,
  with_ties = TRUE,
  na_rm = FALSE
) {
  # Use the package method.
  tbl <- as_tibble(.data)
  ind <- make_safe_index("tterra_index", tbl)
  tbl[[ind]] <- seq_len(nrow(tbl))

  sliced <- dplyr::slice_max(
    tbl,
    ...,
    order_by = {{ order_by }},
    ...,
    n = n,
    prop = prop,
    by = {{ by }},
    with_ties = with_ties,
    na_rm = na_rm
  )

  # Regenerate the `SpatVector`.
  vend <- .data[as.integer(sliced[[ind]]), ]

  vend <- group_prepare_spat(vend, sliced)

  vend
}

#' @rdname slice.Spat
#' @importFrom dplyr slice_sample
#' @export
slice_sample.SpatRaster <- function(
  .data,
  ...,
  n,
  prop,
  weight_by = NULL,
  replace = FALSE,
  .keep_extent = FALSE
) {
  check_bool(.keep_extent)
  check_bool(replace)

  # Create skeleton
  skeleton <- as_coordinates(.data)
  values <- as_tibble(.data, na.rm = FALSE, xy = FALSE)

  # Fix names just in case
  names(skeleton) <- paste0(names(skeleton), ".tidyterra")

  # Add values
  skeleton <- dplyr::bind_cols(skeleton, values)

  sliced <- dplyr::slice_sample(
    skeleton,
    ...,
    n = n,
    prop = prop,
    weight_by = weight_by,
    replace = replace
  )

  keepcells <- sliced$cellindex.tidyterra

  # Mask cells outside the selection.
  tonas <- setdiff(skeleton$cellindex.tidyterra, keepcells)

  newrast <- .data
  newrast[tonas] <- NA

  # With keep_extent we just replaced the cells with NAs
  if (.keep_extent) {
    return(newrast)
  }

  # Crop to selected range
  range <- range(keepcells)
  keepindex <- seq(range[1], range[2], by = 1)
  newrast <- newrast[keepindex, drop = FALSE]

  newrast
}

#' @rdname slice.Spat
#' @export
slice_sample.SpatVector <- function(
  .data,
  ...,
  n,
  prop,
  by = NULL,
  weight_by = NULL,
  replace = FALSE
) {
  # Use the package method.
  tbl <- as_tibble(.data)
  ind <- make_safe_index("tterra_index", tbl)
  tbl[[ind]] <- seq_len(nrow(tbl))

  sliced <- dplyr::slice_sample(
    tbl,
    ...,
    n = n,
    prop = prop,
    by = {{ by }},
    weight_by = {{ weight_by }},
    replace = replace
  )

  # Regenerate the `SpatVector`.
  vend <- .data[as.integer(sliced[[ind]]), ]

  vend <- group_prepare_spat(vend, sliced)

  vend
}
#' @rdname slice.Spat
#' @export
slice_rows <- function(.data, ...) {
  UseMethod("slice_rows")
}

#' @rdname slice.Spat
#' @export
slice_rows.SpatRaster <- function(.data, ..., .keep_extent = FALSE) {
  check_bool(.keep_extent)

  # Create skeleton
  skeleton <- as_coordinates(.data)

  index <- skeleton["rowindex"]
  index$rowindex <- sort(index$rowindex)
  index <- dplyr::distinct(index)

  slice_dim <- dplyr::slice(index, ...)

  # Get cells to make NA
  sliced <- dplyr::inner_join(skeleton, slice_dim, by = "rowindex")

  keepcells <- sliced$cellindex

  # Mask cells outside the selection.
  tonas <- setdiff(skeleton$cellindex, keepcells)

  newrast <- .data
  newrast[tonas] <- NA

  # With keep_extent we just replaced the cells with NAs
  if (.keep_extent) {
    return(newrast)
  }

  # Crop to selected range
  range <- range(slice_dim$rowindex)
  keepindex <- seq(range[1], range[2], by = 1)
  newrast <- newrast[keepindex, , drop = FALSE]

  newrast
}

#' @rdname slice.Spat
#' @export
slice_cols <- function(.data, ...) {
  UseMethod("slice_cols")
}

#' @rdname slice.Spat
#' @export
slice_cols.SpatRaster <- function(.data, ..., .keep_extent = FALSE) {
  check_bool(.keep_extent)

  # Create skeleton
  skeleton <- as_coordinates(.data)

  index <- skeleton["colindex"]
  index$colindex <- sort(index$colindex)
  index <- dplyr::distinct(index)

  slice_dim <- dplyr::slice(index, ...)

  # Get cells to make NA
  sliced <- dplyr::inner_join(skeleton, slice_dim, by = "colindex")

  keepcells <- sliced$cellindex

  # Mask cells outside the selection.
  tonas <- setdiff(skeleton$cellindex, keepcells)

  newrast <- .data
  newrast[tonas] <- NA

  # With keep_extent we just replaced the cells with NAs
  if (.keep_extent) {
    return(newrast)
  }

  # Crop to selected range
  range <- range(slice_dim$colindex)
  keepindex <- seq(range[1], range[2], by = 1)
  newrast <- newrast[, keepindex, drop = FALSE]

  newrast
}

#' @rdname slice.Spat
#' @export
slice_colrows <- function(.data, ...) {
  UseMethod("slice_colrows")
}

#' @rdname slice.Spat
#' @export
slice_colrows.SpatRaster <- function(
  .data,
  ...,
  cols,
  rows,
  .keep_extent = FALSE,
  inverse = FALSE
) {
  check_bool(.keep_extent)
  check_bool(inverse)

  # Create skeleton
  skeleton <- as_coordinates(.data)

  # Cols
  col_index <- skeleton["colindex"]
  col_index$colindex <- sort(col_index$colindex)
  col_index <- dplyr::distinct(col_index)

  slice_cols <- dplyr::slice(col_index, cols)

  # Rows
  row_index <- skeleton["rowindex"]
  row_index$rowindex <- sort(row_index$rowindex)
  row_index <- dplyr::distinct(row_index)

  slice_rows <- dplyr::slice(row_index, rows)

  # Get cells to make NA
  sliced <- dplyr::inner_join(skeleton, slice_cols, by = "colindex")

  sliced <- dplyr::inner_join(sliced, slice_rows, by = "rowindex")

  selected_cells <- sliced$cellindex
  keepcells <- if (inverse) {
    setdiff(skeleton$cellindex, selected_cells)
  } else {
    selected_cells
  }

  # Mask cells outside the selection.
  tonas <- setdiff(skeleton$cellindex, keepcells)

  newrast <- .data
  newrast[tonas] <- NA

  # With keep_extent we just replaced the cells with NAs
  if (.keep_extent) {
    return(newrast)
  }

  kept <- skeleton[skeleton$cellindex %in% keepcells, ]

  # Crop to selected range
  # Columns.
  range_col <- range(kept$colindex)
  keepindex_col <- seq(range_col[1], range_col[2], by = 1)

  range_row <- range(kept$rowindex)
  keepindex_row <- seq(range_row[1], range_row[2], by = 1)

  newrast <- newrast[keepindex_row, keepindex_col, drop = FALSE]

  newrast
}

#' @export
dplyr::slice

#' @export
dplyr::slice_head

#' @export
dplyr::slice_max

#' @export
dplyr::slice_min

#' @export
dplyr::slice_tail

#' @export
dplyr::slice_sample
