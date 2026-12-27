# Compare attributes of two [`SpatRaster`](https://rspatial.github.io/terra/reference/rast.html) objects

To check whether you can combine raster layers with `c(x, y)`, this
function compares the CRS, extent and resolution of both rasters. The
CRS strings must match exactly. Differences in extent and resolution
must round to zero at the precision specified by `digits`. See
**Resolving differences**.

## Usage

``` r
compare_spatrasters(x, y, digits = 6)
```

## Arguments

- x, y:

  `SpatRaster` objects.

- digits:

  Integer to set the precision for comparing the extent and the
  resolution.

## Value

An invisible logical value indicating whether the
[`SpatRaster`](https://rspatial.github.io/terra/reference/rast.html)
objects are compatible, plus an informative message flagging any issues
found.

## [terra](https://CRAN.R-project.org/package=terra) equivalent

[`terra::compareGeom()`](https://rspatial.github.io/terra/reference/compareGeom.html).

## Resolving differences

- For a **different CRS**, try
  [`terra::project()`](https://rspatial.github.io/terra/reference/project.html).

- For a **different extent**, try
  [`terra::resample()`](https://rspatial.github.io/terra/reference/resample.html).

- For a **different resolution**, try
  [`terra::resample()`](https://rspatial.github.io/terra/reference/resample.html),
  [`terra::aggregate()`](https://rspatial.github.io/terra/reference/aggregate.html)
  or
  [`terra::disagg()`](https://rspatial.github.io/terra/reference/disaggregate.html).

## See also

[`terra::identical()`](https://rspatial.github.io/terra/reference/identical.html).

## Examples

``` r
library(terra)

x <- rast(matrix(1:90, ncol = 3), crs = "EPSG:3857")

# Nothing
compare_spatrasters(x, x)

# Different CRS
y_nocrs <- x
crs(y_nocrs) <- NA

compare_spatrasters(x, y_nocrs)
#> ! Results of `tidyterra::compare_spatrasters()`: 
#> The following attributes are not equal:
#> • CRS

# Different extent
compare_spatrasters(x, x[1:10, , drop = FALSE])
#> ! Results of `tidyterra::compare_spatrasters()`: 
#> The following attributes are not equal:
#> • extent

# Different resolution
y_newres <- x

res(y_newres) <- res(x) / 2
compare_spatrasters(x, y_newres)
#> ! Results of `tidyterra::compare_spatrasters()`: 
#> The following attributes are not equal:
#> • resolution

# Everything

compare_spatrasters(x, project(x, "epsg:3035"))
#> ! Results of `tidyterra::compare_spatrasters()`: 
#> The following attributes are not equal:
#> • CRS
#> • extent
#> • resolution
```
