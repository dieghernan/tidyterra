# tidyterra (development version)

- The minimum required **R** version is now 4.2.0 to match the requirements of current **ggplot2** releases.
- `distinct()` now supports computed keys for `SpatVector` objects and keeps the geometry of the first matching row.
- `geom_spatraster()` and `stat_spatraster(geom = "raster")` now resolve duplicate `fill` settings before passing them to **ggplot2**, so a fixed `fill` overrides a mapped `fill` without a warning.
- `geom_spatraster_contour_filled()` now takes its default `linetype` from the theme's `bordertype`, matching `ggplot2::geom_polygon()`.
- `pull_crs()` now accepts integer EPSG codes such as `4326L`.
- `slice_min()` and `slice_max()` now mask all layers of raster cells excluded by `na.rm = TRUE` and return an all-`NA` raster with the original extent when no cells are selected.

# tidyterra 1.3.1

- The documentation website now includes an experimental AI assistant powered by Cloudflare AI Search, with answers based on the published documentation.
- The minimum supported **rlang** version is now 1.2.0, ensuring that the imported input validation functions are available (#224).
- `geom_spatraster()` and `stat_spatraster()` now repair duplicated layer names, keeping each layer in a separate facet (#220).
- `geom_spatraster()` and related raster plotting helpers now avoid reprojecting raster values twice and detect layer classes without expanding raster values into a data frame, improving performance for large rasters and tile servers (@mdsumner, #222, #223).
- `geom_spatvector()` and related vector plotting helpers now ignore Z coordinates when plotting, including missing Z values (#225).

# tidyterra 1.3.0

- Argument validation has been improved across user-facing helpers and plotting functions, producing clearer errors for invalid inputs.
- The **pkgdown** site now links to the JOSS paper as an external article and uses `vignette("tidyterra")` as its introductory article.
- `geom_*()` defaults have been adjusted to match current **ggplot2** defaults.
- `geom_spatraster()`, `geom_spatraster_rgb()`, `geom_spatraster_contour()`, `geom_spatraster_contour_text()`, `stat_spatraster()`, `tidy()` and `fortify()` now consistently accept `maxcell = Inf` and validate related arguments earlier.
- `geom_spatraster()` and `stat_spatraster(geom = "raster")` now support mapping `alpha` to a different `SpatRaster` layer than `fill` (#154, #211).
- `geom_spatraster_rgb()` now accepts rasters with more than three layers without warning and uses only the selected red, green and blue layers.
- `hypso.colors()` now includes one additional palette: `"xkcd-painbow"`. See <https://xkcd.com/2537/>.

# tidyterra 1.2.0

This release adds **tidyverse**-style methods for `SpatVector` objects and
includes documentation reviewed with explicit AI-assisted editing.

- Package documentation was reviewed and updated with AI assistance, including **roxygen2** comments, generated Rd files, documentation chunks, prose documentation and user-facing **cli** messages.

## New methods

The following methods were generated with AI assistance.

- `complete.SpatVector()` turns implicit missing combinations of attributes into explicit rows with empty geometries.
- `cross_join.SpatVector()` matches each `SpatVector` feature in `x` with every row in `y`.
- `expand.SpatVector()` returns a tibble with all combinations of the selected `SpatVector` attributes.
- `group_map.SpatVector()` and `group_modify.SpatVector()` apply functions to grouped `SpatVector` objects.
- `group_nest.SpatVector()` and `nest_by.SpatVector()` create tibbles with `SpatVector` list-columns.
- `group_split.SpatVector()` splits grouped `SpatVector` objects into a list of `SpatVector` objects.
- `group_trim.SpatVector()` drops unused factor levels in grouping variables.
- `nest.SpatVector()` creates nested `SpatVector` list-columns.
- `nest_join.SpatVector()` returns a tibble with the attributes and geometry of `x`, plus a list-column with the matching rows from `y`.
- `reframe.SpatVector()` can return any number of rows per `SpatVector` group.
- `rows_insert.SpatVector()` and related `rows_*()` methods update `SpatVector` rows while preserving geometries.
- `uncount.SpatVector()` duplicates `SpatVector` features according to a weighting variable.
- `?unite.Spat` combines several `SpatRaster` layers or `SpatVector` attributes.

# tidyterra 1.1.0

- The minimum supported **dplyr** version is now 1.2.0.
- Vignettes and articles now use **Quarto**.

## New methods

- `add_count.SpatVector()` adds counts to `SpatVector` objects without dropping geometries (#195).
- `arrange.SpatVector()` now supports `.locale`, matching `dplyr::arrange()`.
- `count.SpatVector()` now supports weighted counts with `wt`. The `.drop` argument is deprecated because empty groups are always removed.
- `fill.SpatVector()` now supports `.by`, matching the stable **dplyr** 1.2.0 argument (#193).
- `filter.SpatVector()` now supports `.by`, matching the stable **dplyr** 1.2.0 argument (#193).
- `filter.SpatVector()` now supports `.preserve`, which was previously ignored.
- `filter_out.SpatVector()` filters out matching `SpatVector` geometries (#196).
- `?mutate.Spat` now supports `.keep`, `.before` and `.after`, matching `dplyr::mutate()`.
- `mutate.SpatVector()` now supports `.by`, matching the stable **dplyr** 1.2.0 argument (#193).
- `slice.SpatVector()` methods now support `.by`, matching the stable **dplyr** 1.2.0 argument (#193).
- `summarise.SpatVector()` keeps support for `.by`, which has moved from experimental to stable in **dplyr** 1.2.0 (#193).
- `?transmute.Spat` is now marked as superseded, following `dplyr::transmute()` in **dplyr** 1.1.0. Use `mutate(.keep = "none")` instead.

# tidyterra 1.0.0

- The minimum supported **R** version is now 4.1.0.
- The minimum supported **ggplot2** version is now 4.0.0.
- Deprecations in **ggplot2** 4.0.0 have been addressed. In `geom_spatvector_label()` and `geom_spatvector_text()`, `linewidth` replaces the `label.size` aesthetic, while `nudge_x` and `nudge_y` are no longer explicitly documented and are passed to `ggplot2::geom_sf_label()` and `ggplot2::geom_sf_text()` through dots (`...`).
- **generics** has been added to Imports, with new `?tidy.Spat` and `?required_pkgs.Spat` methods for `SpatRaster`, `SpatVector`, `SpatGraticule` and `SpatExtent` objects, and new `?glance.Spat` methods for `SpatRaster` and `SpatVector` objects.
- Snapshot tests have been moved to their own directory, `./tests/testthat/test_ci`, which is included in `.Rbuildignore`.
- `autoplot.SpatExtent()` and `autoplot.SpatGraticule()` methods have been added.
- `?fortify.Spat` methods now use the `?tidy.Spat` methods internally, including the new `fortify.SpatExtent()` method.
- `geom_spatraster_contour_text()` is now stable.
- `get_coltab_pal()` can now extract colors with alpha values (#180).
- `summarise.SpatVector()` now supports the `.by` argument.

# tidyterra 0.7.2

- Test errors on **CRAN** have been fixed.

# tidyterra 0.7.1

- Plots no longer crash after **terra** 1.8-42 when using `ggplot2::facet_wrap()` in combination with `coord_sf()` or with an implicit CRS change due to other `sf` or `Spat*` objects.
- `geom_spatraster_*()` functions gain a new `mask_projection` argument. When set to `TRUE`, it prevents `SpatRaster` objects from wrapping around on some projections (@dramanica, #115, #169).

# tidyterra 0.7.0

- The minimum supported **terra** version is now 1.8-10.
- **metR** has been removed from Suggests.
- Factors are now handled better when layers have different levels, using `terra::combineLevels()` from **terra** >= 1.8-10. See <https://stackoverflow.com/questions/79340152>.
- `geom_spatraster()` and other functions that pivot `SpatRaster` objects are now less strict about layer classes. Layers with different numeric classes (`double`, `integer` and `numeric`) can be pivoted, and therefore plotted, together, as in `tidyr::pivot_longer()`. See <https://stackoverflow.com/questions/79292989>.
- `scale_*_cross_blended_tint_c()`, `scale_*_cross_blended_tint_b()`, `scale_*_hypso_tint_c()`, `scale_*_hypso_tint_b()`, `scale_*_grass_c()` and `scale_*_grass_b()` now truncate the legend when the `limits` argument is provided (@Fan-iX, #165).

# tidyterra 0.6.2

- Limited support for `SpatGraticule` objects has been added. See `terra::graticule()` (#155).
- `geom_spatraster()` now suggests `geom_spatraster_rgb()` when it detects a `SpatRaster` with an RGB specification, that is, when `terra::has.RGB()` is `TRUE`.
- `geom_spatraster_rgb()` gains new `stretch` and `zlim` arguments. See `terra::plotRGB()` for details.

# tidyterra 0.6.1

- Tests have been fixed.
- `autoplot.SpatRaster()` now also uses `grass_db` as the default palette.
- `grass_db` and the `scale_fill_grass_c()` family have been added as an implementation of `terra::map.pal()`, the default palette for `terra::plot()` in **terra** > 1.7.78.
- `scale_fill_princess_c()` and its scale family have been added.

# tidyterra 0.6.0

- The minimum supported **ggplot2** version is now 3.5.0.
- Documentation has been tidied.
- **metR** has been added to Suggests.
- `as_sf()` now converts a `SpatVector` to an `sf` object with an additional `tbl_df` class for pretty printing.
- `fill.SpatVector()` has been added.
- `fortify.SpatRaster()` gains a new `pivot` argument, which wraps `tidyr::pivot_longer()` and makes the result easier to use with other **ggplot2** geoms.
- `geom_spatraster_contour_text()` has been implemented on top of `isoband::isolines_grob()` [![Experimental](https://dieghernan.github.io/tidyterra/reference/figures/lifecycle-experimental.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental).
- `glimpse.SpatRaster()` and `glimpse.SpatVector()` now display the header and footer in the style of `?tibble::print.tbl_df`. The body is still transposed, as in `dplyr::glimpse()`. See `pillar::tbl_format_header()` and `pillar::tbl_format_footer()` for examples.
- `pivot_longer.SpatVector()` and `pivot_wider.SpatVector()` have been added.

# tidyterra 0.5.2

- Tests have been adapted to **ggplot2** 3.5.0 (@teunbrand, #129).
- Package size has been reduced, mainly by shrinking the external raster `asia.tif`.

# tidyterra 0.5.1

- Tests for `as_sf()` have been adjusted (#124).

# tidyterra 0.5.0

**tidyterra** has been accepted on JOSS. Please use the result of
`citation("tidyterra")` or the following string:

> Hernangómez, D. (2023). "Using the tidyverse with terra objects: the tidyterra
> package." *Journal of Open Source Software*, *8*(91), 5751. ISSN 2475-9066,
> <https://doi.org/10.21105/joss.05751>

Other changes in this version:

- **tidyverse** verbs now keep the color table associated with a `SpatRaster`.
- By default, all discrete scales of **tidyterra** now have `na.translate = FALSE`.
- By default, all non-discrete scales of **tidyterra** now have `na.value = "transparent"` (#120).
- Messages now use the [**cli**](https://cli.r-lib.org/) package.
- `autoplot.SpatRaster()` and `geom_spatraster()` can now detect `SpatRaster` objects with color tables.
- `?glimpse.Spat` now shows metadata on geometry type, CRS and other fields.
- `scale_fill_coltab()` and its `scale_colour_*()` counterparts have been added for plotting `SpatRaster` objects with color tables.

# tidyterra 0.4.1

- This version was released for the JOSS paper and has no relevant changes.

# tidyterra 0.4.0

- This release focuses heavily on `SpatVector` objects, adding `glimpse.SpatVector()`, `arrange.SpatVector()`, `distinct.SpatVector()`, `inner_join.SpatVector()`, `left_join.SpatVector()`, `right_join.SpatVector()`, `full_join.SpatVector()`, `semi_join.SpatVector()`, `anti_join.SpatVector()`, `summarise.SpatVector()`, `rowwise.SpatVector()`, `group_by.SpatVector()`, `ungroup.SpatVector()`, `count.SpatVector()`, `tally.SpatVector()`, `bind_spat_cols()` and `bind_spat_rows()`.
- Existing methods now work with `dplyr::group_by()`.
- `SpatVector` methods no longer rely internally on coercion with `sf::st_as_sf()`, and coercion between object classes is avoided as much as possible.
- `as_sf()`, `as_spatvector()` and `is_grouped_spatvector()` have been added.
- `glimpse.SpatRaster()` has been added.

# tidyterra 0.3.2

- The dependency on the superseded **crayon** package has been removed in favor of **cli**.
- **tidyverse** has been removed from Suggests.
- `pull_crs()` no longer returns `"NA"` for `sf` objects with any field equal to `NA` (#74).
- `scale_*()` documentation has been improved (#73).

# tidyterra 0.3.1

- `ggplot2::aes_string()` is no longer used.
- `autoplot.SpatRaster()` and `autoplot.SpatVector()` methods have been added. `autoplot.SpatRaster()` is now better at identifying the type of plot to produce, and its choice can still be overridden with arguments.
- `fortify.SpatRaster()` and `fortify.SpatVector()` methods have been added.
- `geom_spatraster_contour()` and `geom_spatraster_contour_filled()` have been adapted to **ggplot2** 3.4.0. Most notably, they now use `linewidth = .2` by default.
- `hypso.colors()` now includes three additional palettes: `"arctic"`, `"meyers"` and `"nordisk-familjebok"`.
- `scale_colour_*()` scales have been added to all palettes.

# tidyterra 0.3.0

- The package is back on **CRAN**.
- **dplyr**, **tidyr** and **tibble** are no longer attached by default. The required functions are reexported instead.
- The size of external files has been reduced.
- `geom_spatraster()` can now omit the default `fill` of the layer with `geom_spatraster(fill = NA)` or `geom_spatraster(aes(fill = NULL))`.
- `geom_spatraster()` now supports `aes(fill = ggplot2::after_stat())`.
- `geom_spatraster()` now has improved internal handling of `aes()` and layers.
- `stat_spatraster()` has been added.

# tidyterra 0.2.2

- The way **dplyr**, **tibble** and **tidyr** are attached has changed. These packages are now listed in Depends and are attached before **tidyterra** when `library()` or `require()` is called. Messages on load can be suppressed with `suppressPackageStartupMessages(library(tidyterra))`.

# tidyterra 0.2.1

- Faceting has been improved for plots whose facets are created from non-`Spat*` layers.
- Vignettes have been precomputed.
- `geom_spatraster_rgb()` now works with `facet_wrap()` (#35).

# tidyterra 0.2.0

- `asia.tif` has been added to `extdata`.
- `extdata/volcano2.tif` has been recreated using official DEM information from New Zealand. Source: [Auckland LiDAR 1m DEM (2013)](https://data.linz.govt.nz/layer/53405-auckland-lidar-1m-dem-2013/).
- The `volcano2` dataset has been added.
- `scale_fill_cross_blended_c()`, `scale_fill_hypso_c()`, `scale_fill_whitebox_c()` and `scale_fill_wiki_c()` have been added as new gradient scales for hypsometry.
- `slice_min()` and `slice_max()` no longer error for `SpatRaster` objects and gain a new `na.rm` argument (#20).

# tidyterra 0.1.0

- A DOI has been added.
- The package has been released on **CRAN**.

# tidyterra 0.0.1

- Performance has been improved by using **data.table** objects internally instead of tibbles where possible and by adding compatibility with **dtplyr**.
- `as_spatraster()` now handles tibbles with characters and factors.
- `geom_spatraster()` and `geom_spatraster_rgb()` have been simplified and tested.
- `geom_spatraster_contour()` and its family have been added.
- `pull()`, `rename()` and `transmute()` methods have been added.
