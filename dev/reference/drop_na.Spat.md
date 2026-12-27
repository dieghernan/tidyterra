# Drop geometries or mask raster cells with missing values

- [`SpatVector`](https://rspatial.github.io/terra/reference/vect.html):
  [`drop_na()`](https://tidyr.tidyverse.org/reference/drop_na.html)
  drops geometries when any attribute specified by `...` contains a
  missing value.

- [`SpatRaster`](https://rspatial.github.io/terra/reference/rast.html):
  [`drop_na()`](https://tidyr.tidyverse.org/reference/drop_na.html)
  masks cells with missing values in any selected layer, then trims
  empty outer rows and columns.

## Usage

``` r
# S3 method for class 'SpatVector'
drop_na(data, ...)

# S3 method for class 'SpatRaster'
drop_na(data, ...)
```

## Arguments

- data:

  A `SpatVector` created with
  [`terra::vect()`](https://rspatial.github.io/terra/reference/vect.html)
  or a `SpatRaster` created with
  [`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html).

- ...:

  \<[`tidy-select`](https://tidyr.tidyverse.org/reference/tidyr_tidy_select.html)\>
  Attributes or layers to inspect for missing values. By default,
  inspect all attributes or layers.

## Value

A `Spat*` object of the same class as `data`. See **Methods**.

## [terra](https://CRAN.R-project.org/package=terra) equivalent

[`terra::trim()`](https://rspatial.github.io/terra/reference/trim.html).

## Methods

Implementation of the **generic**
[`tidyr::drop_na()`](https://tidyr.tidyverse.org/reference/drop_na.html)
methods for `Spat*` objects.

### [`SpatVector`](https://rspatial.github.io/terra/reference/vect.html)

This method operates on attributes, meaning that `NA` values are
assessed in the attributes (columns) of each geometry (row). The result
is a
[`SpatVector`](https://rspatial.github.io/terra/reference/vect.html)
with potentially fewer geometries than the input.

### [`SpatRaster`](https://rspatial.github.io/terra/reference/rast.html)

**\[questioning\]**

If a cell has a missing value in any selected layer,
[`drop_na()`](https://tidyr.tidyverse.org/reference/drop_na.html) sets
that cell to `NA` in every layer (see
[`terra::mask()`](https://rspatial.github.io/terra/reference/mask.html)).
Interior cells stay on the raster grid.
[`terra::trim()`](https://rspatial.github.io/terra/reference/trim.html)
removes outer rows and columns that contain only missing values, so the
extent may change.

#### Feedback needed!

Visit <https://github.com/dieghernan/tidyterra/issues>. The
implementation of this method for
[`SpatRaster`](https://rspatial.github.io/terra/reference/rast.html) may
change in the future.

## See also

[`tidyr::drop_na()`](https://tidyr.tidyverse.org/reference/drop_na.html).

Other [tidyr](https://CRAN.R-project.org/package=tidyr) verbs for
handling missing values:
[`complete.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/complete.SpatVector.md),
[`expand.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/expand.SpatVector.md),
[`fill.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/fill.SpatVector.md),
[`replace_na.Spat`](https://dieghernan.github.io/tidyterra/dev/reference/replace_na.Spat.md)

## Examples

``` r

library(terra)

f <- system.file("extdata/cyl.gpkg", package = "tidyterra")

v <- terra::vect(f)

# Add missing values.
v <- v |> mutate(iso2 = ifelse(cpro <= "09", NA, cpro))

# Initial plot.
plot(v, col = "red")


# Drop geometries with missing values in iso2.
v |>
  drop_na(iso2) |>
  plot(col = "red")

# SpatRaster method

# \donttest{
r <- rast(
  crs = "EPSG:3857",
  extent = c(0, 10, 0, 10),
  nlyr = 3,
  resolution = c(2.5, 2.5)
)
terra::values(r) <- seq_len(ncell(r) * nlyr(r))

# Add missing values.
r[r > 13 & r < 22 | r > 31 & r < 45] <- NA

# Initial plot.
plot(r, nc = 3)


# Mask with lyr.1.
r |>
  drop_na(lyr.1) |>
  plot(nc = 3)


# Mask with lyr.2.
r |>
  drop_na(lyr.2) |>
  plot(nc = 3)


# Mask with lyr.3.
r |>
  drop_na(lyr.3) |>
  plot(nc = 3)


# Mask all layers.
r |>
  drop_na() |>
  plot(nc = 3)

# }
```
