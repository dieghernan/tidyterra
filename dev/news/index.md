# Changelog

## tidyterra (development version)

- The minimum required **R** version is now 4.2.0 to match the
  requirements of current **ggplot2** releases.
- [`distinct()`](https://dplyr.tidyverse.org/reference/distinct.html)
  now supports computed keys for `SpatVector` objects and keeps the
  geometry of the first matching row.
- [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  and `stat_spatraster(geom = "raster")` now resolve duplicate `fill`
  settings before passing them to **ggplot2**, so a fixed `fill`
  overrides a mapped `fill` without a warning.
- [`geom_spatraster_contour_filled()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spat_contour.md)
  now takes its default `linetype` from the theme’s `bordertype`,
  matching
  [`ggplot2::geom_polygon()`](https://ggplot2.tidyverse.org/reference/geom_polygon.html).
- [`pull_crs()`](https://dieghernan.github.io/tidyterra/dev/reference/pull_crs.md)
  now accepts integer EPSG codes such as `4326L`.
- [`slice_min()`](https://dplyr.tidyverse.org/reference/slice.html) and
  [`slice_max()`](https://dplyr.tidyverse.org/reference/slice.html) now
  mask all layers of raster cells excluded by `na.rm = TRUE` and return
  an all-`NA` raster with the original extent when no cells are
  selected.

## tidyterra 1.3.1

CRAN release: 2026-11-06

- The documentation website now includes an experimental AI assistant
  powered by Cloudflare AI Search, with answers based on the published
  documentation.
- The minimum supported **rlang** version is now 1.2.0, ensuring that
  the imported input validation functions are available
  ([\#224](https://github.com/dieghernan/tidyterra/issues/224)).
- [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  and
  [`stat_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  now repair duplicated layer names, keeping each layer in a separate
  facet ([\#220](https://github.com/dieghernan/tidyterra/issues/220)).
- [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  and related raster plotting helpers now avoid reprojecting raster
  values twice and detect layer classes without expanding raster values
  into a data frame, improving performance for large rasters and tile
  servers ([@mdsumner](https://github.com/mdsumner),
  [\#222](https://github.com/dieghernan/tidyterra/issues/222),
  [\#223](https://github.com/dieghernan/tidyterra/issues/223)).
- [`geom_spatvector()`](https://dieghernan.github.io/tidyterra/dev/reference/ggspatvector.md)
  and related vector plotting helpers now ignore Z coordinates when
  plotting, including missing Z values
  ([\#225](https://github.com/dieghernan/tidyterra/issues/225)).

## tidyterra 1.3.0

CRAN release: 2026-08-24

- Argument validation has been improved across user-facing helpers and
  plotting functions, producing clearer errors for invalid inputs.
- The **pkgdown** site now links to the JOSS paper as an external
  article and uses
  [`vignette("tidyterra")`](https://dieghernan.github.io/tidyterra/dev/articles/tidyterra.md)
  as its introductory article.
- `geom_*()` defaults have been adjusted to match current **ggplot2**
  defaults.
- [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md),
  [`geom_spatraster_rgb()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster_rgb.md),
  [`geom_spatraster_contour()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spat_contour.md),
  [`geom_spatraster_contour_text()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spat_contour.md),
  [`stat_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`fortify()`](https://ggplot2.tidyverse.org/reference/fortify.html)
  now consistently accept `maxcell = Inf` and validate related arguments
  earlier.
- [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  and `stat_spatraster(geom = "raster")` now support mapping `alpha` to
  a different `SpatRaster` layer than `fill`
  ([\#154](https://github.com/dieghernan/tidyterra/issues/154),
  [\#211](https://github.com/dieghernan/tidyterra/issues/211)).
- [`geom_spatraster_rgb()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster_rgb.md)
  now accepts rasters with more than three layers without warning and
  uses only the selected red, green and blue layers.
- [`hypso.colors()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_hypso.md)
  now includes one additional palette: `"xkcd-painbow"`. See
  <https://xkcd.com/2537/>.

## tidyterra 1.2.0

CRAN release: 2026-06-17

This release adds **tidyverse**-style methods for `SpatVector` objects
and includes documentation reviewed with explicit AI-assisted editing.

- Package documentation was reviewed and updated with AI assistance,
  including **roxygen2** comments, generated Rd files, documentation
  chunks, prose documentation and user-facing **cli** messages.

### New methods

The following methods were generated with AI assistance.

- [`complete.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/complete.SpatVector.md)
  turns implicit missing combinations of attributes into explicit rows
  with empty geometries.
- [`cross_join.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/cross_join.SpatVector.md)
  matches each `SpatVector` feature in `x` with every row in `y`.
- [`expand.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/expand.SpatVector.md)
  returns a tibble with all combinations of the selected `SpatVector`
  attributes.
- [`group_map.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/group_map.SpatVector.md)
  and
  [`group_modify.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/group_map.SpatVector.md)
  apply functions to grouped `SpatVector` objects.
- [`group_nest.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/group_nest.SpatVector.md)
  and
  [`nest_by.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/group_nest.SpatVector.md)
  create tibbles with `SpatVector` list-columns.
- [`group_split.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/group_split.SpatVector.md)
  splits grouped `SpatVector` objects into a list of `SpatVector`
  objects.
- [`group_trim.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/group_trim.SpatVector.md)
  drops unused factor levels in grouping variables.
- [`nest.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/nest.SpatVector.md)
  creates nested `SpatVector` list-columns.
- [`nest_join.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/nest_join.SpatVector.md)
  returns a tibble with the attributes and geometry of `x`, plus a
  list-column with the matching rows from `y`.
- [`reframe.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/reframe.SpatVector.md)
  can return any number of rows per `SpatVector` group.
- [`rows_insert.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/rows.SpatVector.md)
  and related `rows_*()` methods update `SpatVector` rows while
  preserving geometries.
- [`uncount.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/uncount.SpatVector.md)
  duplicates `SpatVector` features according to a weighting variable.
- [`?unite.Spat`](https://dieghernan.github.io/tidyterra/dev/reference/unite.Spat.md)
  combines several `SpatRaster` layers or `SpatVector` attributes.

## tidyterra 1.1.0

CRAN release: 2026-03-11

- The minimum supported **dplyr** version is now 1.2.0.
- Vignettes and articles now use **Quarto**.

### New methods

- [`add_count.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/count.SpatVector.md)
  adds counts to `SpatVector` objects without dropping geometries
  ([\#195](https://github.com/dieghernan/tidyterra/issues/195)).
- [`arrange.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/arrange.SpatVector.md)
  now supports `.locale`, matching
  [`dplyr::arrange()`](https://dplyr.tidyverse.org/reference/arrange.html).
- [`count.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/count.SpatVector.md)
  now supports weighted counts with `wt`. The `.drop` argument is
  deprecated because empty groups are always removed.
- [`fill.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/fill.SpatVector.md)
  now supports `.by`, matching the stable **dplyr** 1.2.0 argument
  ([\#193](https://github.com/dieghernan/tidyterra/issues/193)).
- [`filter.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/filter.Spat.md)
  now supports `.by`, matching the stable **dplyr** 1.2.0 argument
  ([\#193](https://github.com/dieghernan/tidyterra/issues/193)).
- [`filter.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/filter.Spat.md)
  now supports `.preserve`, which was previously ignored.
- [`filter_out.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/filter.Spat.md)
  filters out matching `SpatVector` geometries
  ([\#196](https://github.com/dieghernan/tidyterra/issues/196)).
- [`?mutate.Spat`](https://dieghernan.github.io/tidyterra/dev/reference/mutate.Spat.md)
  now supports `.keep`, `.before` and `.after`, matching
  [`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html).
- [`mutate.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/mutate.Spat.md)
  now supports `.by`, matching the stable **dplyr** 1.2.0 argument
  ([\#193](https://github.com/dieghernan/tidyterra/issues/193)).
- [`slice.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/slice.Spat.md)
  methods now support `.by`, matching the stable **dplyr** 1.2.0
  argument
  ([\#193](https://github.com/dieghernan/tidyterra/issues/193)).
- [`summarise.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/summarise.SpatVector.md)
  keeps support for `.by`, which has moved from experimental to stable
  in **dplyr** 1.2.0
  ([\#193](https://github.com/dieghernan/tidyterra/issues/193)).
- [`?transmute.Spat`](https://dieghernan.github.io/tidyterra/dev/reference/transmute.Spat.md)
  is now marked as superseded, following
  [`dplyr::transmute()`](https://dplyr.tidyverse.org/reference/transmute.html)
  in **dplyr** 1.1.0. Use `mutate(.keep = "none")` instead.

## tidyterra 1.0.0

CRAN release: 2026-01-23

- The minimum supported **R** version is now 4.1.0.
- The minimum supported **ggplot2** version is now 4.0.0.
- Deprecations in **ggplot2** 4.0.0 have been addressed. In
  [`geom_spatvector_label()`](https://dieghernan.github.io/tidyterra/dev/reference/ggspatvector.md)
  and
  [`geom_spatvector_text()`](https://dieghernan.github.io/tidyterra/dev/reference/ggspatvector.md),
  `linewidth` replaces the `label.size` aesthetic, while `nudge_x` and
  `nudge_y` are no longer explicitly documented and are passed to
  [`ggplot2::geom_sf_label()`](https://ggplot2.tidyverse.org/reference/ggsf.html)
  and
  [`ggplot2::geom_sf_text()`](https://ggplot2.tidyverse.org/reference/ggsf.html)
  through dots (`...`).
- **generics** has been added to Imports, with new
  [`?tidy.Spat`](https://dieghernan.github.io/tidyterra/dev/reference/tidy.Spat.md)
  and
  [`?required_pkgs.Spat`](https://dieghernan.github.io/tidyterra/dev/reference/required_pkgs.Spat.md)
  methods for `SpatRaster`, `SpatVector`, `SpatGraticule` and
  `SpatExtent` objects, and new
  [`?glance.Spat`](https://dieghernan.github.io/tidyterra/dev/reference/glance.Spat.md)
  methods for `SpatRaster` and `SpatVector` objects.
- Snapshot tests have been moved to their own directory,
  `./tests/testthat/test_ci`, which is included in `.Rbuildignore`.
- [`autoplot.SpatExtent()`](https://dieghernan.github.io/tidyterra/dev/reference/autoplot.Spat.md)
  and
  [`autoplot.SpatGraticule()`](https://dieghernan.github.io/tidyterra/dev/reference/autoplot.Spat.md)
  methods have been added.
- [`?fortify.Spat`](https://dieghernan.github.io/tidyterra/dev/reference/fortify.Spat.md)
  methods now use the
  [`?tidy.Spat`](https://dieghernan.github.io/tidyterra/dev/reference/tidy.Spat.md)
  methods internally, including the new
  [`fortify.SpatExtent()`](https://dieghernan.github.io/tidyterra/dev/reference/fortify.Spat.md)
  method.
- [`geom_spatraster_contour_text()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spat_contour.md)
  is now stable.
- [`get_coltab_pal()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_coltab.md)
  can now extract colors with alpha values
  ([\#180](https://github.com/dieghernan/tidyterra/issues/180)).
- [`summarise.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/summarise.SpatVector.md)
  now supports the `.by` argument.

## tidyterra 0.7.2

CRAN release: 2025-04-14

- Test errors on **CRAN** have been fixed.

## tidyterra 0.7.1

CRAN release: 2025-04-07

- Plots no longer crash after **terra** 1.8-42 when using
  [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
  in combination with
  [`coord_sf()`](https://ggplot2.tidyverse.org/reference/ggsf.html) or
  with an implicit CRS change due to other `sf` or `Spat*` objects.
- `geom_spatraster_*()` functions gain a new `mask_projection` argument.
  When set to `TRUE`, it prevents `SpatRaster` objects from wrapping
  around on some projections
  ([@dramanica](https://github.com/dramanica),
  [\#115](https://github.com/dieghernan/tidyterra/issues/115),
  [\#169](https://github.com/dieghernan/tidyterra/issues/169)).

## tidyterra 0.7.0

CRAN release: 2025-02-03

- The minimum supported **terra** version is now 1.8-10.
- **metR** has been removed from Suggests.
- Factors are now handled better when layers have different levels,
  using
  [`terra::combineLevels()`](https://rspatial.github.io/terra/reference/factors.html)
  from **terra** \>= 1.8-10. See
  <https://stackoverflow.com/questions/79340152>.
- [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  and other functions that pivot `SpatRaster` objects are now less
  strict about layer classes. Layers with different numeric classes
  (`double`, `integer` and `numeric`) can be pivoted, and therefore
  plotted, together, as in
  [`tidyr::pivot_longer()`](https://tidyr.tidyverse.org/reference/pivot_longer.html).
  See <https://stackoverflow.com/questions/79292989>.
- `scale_*_cross_blended_tint_c()`, `scale_*_cross_blended_tint_b()`,
  `scale_*_hypso_tint_c()`, `scale_*_hypso_tint_b()`,
  `scale_*_grass_c()` and `scale_*_grass_b()` now truncate the legend
  when the `limits` argument is provided
  ([@Fan-iX](https://github.com/Fan-iX),
  [\#165](https://github.com/dieghernan/tidyterra/issues/165)).

## tidyterra 0.6.2

CRAN release: 2025-01-08

- Limited support for `SpatGraticule` objects has been added. See
  [`terra::graticule()`](https://rspatial.github.io/terra/reference/graticule.html)
  ([\#155](https://github.com/dieghernan/tidyterra/issues/155)).
- [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  now suggests
  [`geom_spatraster_rgb()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster_rgb.md)
  when it detects a `SpatRaster` with an RGB specification, that is,
  when
  [`terra::has.RGB()`](https://rspatial.github.io/terra/reference/RGB.html)
  is `TRUE`.
- [`geom_spatraster_rgb()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster_rgb.md)
  gains new `stretch` and `zlim` arguments. See
  [`terra::plotRGB()`](https://rspatial.github.io/terra/reference/plotRGB.html)
  for details.

## tidyterra 0.6.1

CRAN release: 2024-06-08

- Tests have been fixed.
- [`autoplot.SpatRaster()`](https://dieghernan.github.io/tidyterra/dev/reference/autoplot.Spat.md)
  now also uses `grass_db` as the default palette.
- `grass_db` and the
  [`scale_fill_grass_c()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_grass.md)
  family have been added as an implementation of
  [`terra::map.pal()`](https://rspatial.github.io/terra/reference/mappal.html),
  the default palette for
  [`terra::plot()`](https://rspatial.github.io/terra/reference/plot.html)
  in **terra** \> 1.7.78.
- [`scale_fill_princess_c()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_princess.md)
  and its scale family have been added.

## tidyterra 0.6.0

CRAN release: 2024-04-22

- The minimum supported **ggplot2** version is now 3.5.0.
- Documentation has been tidied.
- **metR** has been added to Suggests.
- [`as_sf()`](https://dieghernan.github.io/tidyterra/dev/reference/as_sf.md)
  now converts a `SpatVector` to an `sf` object with an additional
  `tbl_df` class for pretty printing.
- [`fill.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/fill.SpatVector.md)
  has been added.
- [`fortify.SpatRaster()`](https://dieghernan.github.io/tidyterra/dev/reference/fortify.Spat.md)
  gains a new `pivot` argument, which wraps
  [`tidyr::pivot_longer()`](https://tidyr.tidyverse.org/reference/pivot_longer.html)
  and makes the result easier to use with other **ggplot2** geoms.
- [`geom_spatraster_contour_text()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spat_contour.md)
  has been implemented on top of
  [`isoband::isolines_grob()`](http://isoband.r-lib.org/reference/isolines_grob.md)
  [![Experimental](https://dieghernan.github.io/tidyterra/reference/figures/lifecycle-experimental.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental).
- [`glimpse.SpatRaster()`](https://dieghernan.github.io/tidyterra/dev/reference/glimpse.Spat.md)
  and
  [`glimpse.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/glimpse.Spat.md)
  now display the header and footer in the style of
  [`?tibble::print.tbl_df`](https://tibble.tidyverse.org/reference/formatting.html).
  The body is still transposed, as in
  [`dplyr::glimpse()`](https://pillar.r-lib.org/reference/glimpse.html).
  See
  [`pillar::tbl_format_header()`](https://pillar.r-lib.org/reference/tbl_format_header.html)
  and
  [`pillar::tbl_format_footer()`](https://pillar.r-lib.org/reference/tbl_format_footer.html)
  for examples.
- [`pivot_longer.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/pivot_longer.SpatVector.md)
  and
  [`pivot_wider.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/pivot_wider.SpatVector.md)
  have been added.

## tidyterra 0.5.2

CRAN release: 2024-01-19

- Tests have been adapted to **ggplot2** 3.5.0
  ([@teunbrand](https://github.com/teunbrand),
  [\#129](https://github.com/dieghernan/tidyterra/issues/129)).
- Package size has been reduced, mainly by shrinking the external raster
  `asia.tif`.

## tidyterra 0.5.1

CRAN release: 2023-12-15

- Tests for
  [`as_sf()`](https://dieghernan.github.io/tidyterra/dev/reference/as_sf.md)
  have been adjusted
  ([\#124](https://github.com/dieghernan/tidyterra/issues/124)).

## tidyterra 0.5.0

CRAN release: 2023-11-21

**tidyterra** has been accepted on JOSS. Please use the result of
`citation("tidyterra")` or the following string:

> Hernangómez, D. (2023). “Using the tidyverse with terra objects: the
> tidyterra package.” *Journal of Open Source Software*, *8*(91), 5751.
> ISSN 2475-9066, <https://doi.org/10.21105/joss.05751>

Other changes in this version:

- **tidyverse** verbs now keep the color table associated with a
  `SpatRaster`.
- By default, all discrete scales of **tidyterra** now have
  `na.translate = FALSE`.
- By default, all non-discrete scales of **tidyterra** now have
  `na.value = "transparent"`
  ([\#120](https://github.com/dieghernan/tidyterra/issues/120)).
- Messages now use the [**cli**](https://cli.r-lib.org/) package.
- [`autoplot.SpatRaster()`](https://dieghernan.github.io/tidyterra/dev/reference/autoplot.Spat.md)
  and
  [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  can now detect `SpatRaster` objects with color tables.
- [`?glimpse.Spat`](https://dieghernan.github.io/tidyterra/dev/reference/glimpse.Spat.md)
  now shows metadata on geometry type, CRS and other fields.
- [`scale_fill_coltab()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_coltab.md)
  and its `scale_colour_*()` counterparts have been added for plotting
  `SpatRaster` objects with color tables.

## tidyterra 0.4.1

- This version was released for the JOSS paper and has no relevant
  changes.

## tidyterra 0.4.0

CRAN release: 2023-03-17

- This release focuses heavily on `SpatVector` objects, adding
  [`glimpse.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/glimpse.Spat.md),
  [`arrange.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/arrange.SpatVector.md),
  [`distinct.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/distinct.SpatVector.md),
  [`inner_join.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/mutate-joins.SpatVector.md),
  [`left_join.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/mutate-joins.SpatVector.md),
  [`right_join.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/mutate-joins.SpatVector.md),
  [`full_join.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/mutate-joins.SpatVector.md),
  [`semi_join.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/filter-joins.SpatVector.md),
  [`anti_join.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/filter-joins.SpatVector.md),
  [`summarise.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/summarise.SpatVector.md),
  [`rowwise.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/rowwise.SpatVector.md),
  [`group_by.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/group_by.SpatVector.md),
  [`ungroup.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/group_by.SpatVector.md),
  [`count.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/count.SpatVector.md),
  [`tally.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/count.SpatVector.md),
  [`bind_spat_cols()`](https://dieghernan.github.io/tidyterra/dev/reference/bind_cols.SpatVector.md)
  and
  [`bind_spat_rows()`](https://dieghernan.github.io/tidyterra/dev/reference/bind_rows.SpatVector.md).
- Existing methods now work with
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html).
- `SpatVector` methods no longer rely internally on coercion with
  [`sf::st_as_sf()`](https://r-spatial.github.io/sf/reference/st_as_sf.html),
  and coercion between object classes is avoided as much as possible.
- [`as_sf()`](https://dieghernan.github.io/tidyterra/dev/reference/as_sf.md),
  [`as_spatvector()`](https://dieghernan.github.io/tidyterra/dev/reference/as_spatvector.md)
  and
  [`is_grouped_spatvector()`](https://dieghernan.github.io/tidyterra/dev/reference/is_grouped_spatvector.md)
  have been added.
- [`glimpse.SpatRaster()`](https://dieghernan.github.io/tidyterra/dev/reference/glimpse.Spat.md)
  has been added.

## tidyterra 0.3.2

CRAN release: 2023-02-24

- The dependency on the superseded **crayon** package has been removed
  in favor of **cli**.
- **tidyverse** has been removed from Suggests.
- [`pull_crs()`](https://dieghernan.github.io/tidyterra/dev/reference/pull_crs.md)
  no longer returns `"NA"` for `sf` objects with any field equal to `NA`
  ([\#74](https://github.com/dieghernan/tidyterra/issues/74)).
- `scale_*()` documentation has been improved
  ([\#73](https://github.com/dieghernan/tidyterra/issues/73)).

## tidyterra 0.3.1

CRAN release: 2022-11-09

- [`ggplot2::aes_string()`](https://ggplot2.tidyverse.org/reference/aes_.html)
  is no longer used.
- [`autoplot.SpatRaster()`](https://dieghernan.github.io/tidyterra/dev/reference/autoplot.Spat.md)
  and
  [`autoplot.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/autoplot.Spat.md)
  methods have been added.
  [`autoplot.SpatRaster()`](https://dieghernan.github.io/tidyterra/dev/reference/autoplot.Spat.md)
  is now better at identifying the type of plot to produce, and its
  choice can still be overridden with arguments.
- [`fortify.SpatRaster()`](https://dieghernan.github.io/tidyterra/dev/reference/fortify.Spat.md)
  and
  [`fortify.SpatVector()`](https://dieghernan.github.io/tidyterra/dev/reference/fortify.Spat.md)
  methods have been added.
- [`geom_spatraster_contour()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spat_contour.md)
  and
  [`geom_spatraster_contour_filled()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spat_contour.md)
  have been adapted to **ggplot2** 3.4.0. Most notably, they now use
  `linewidth = .2` by default.
- [`hypso.colors()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_hypso.md)
  now includes three additional palettes: `"arctic"`, `"meyers"` and
  `"nordisk-familjebok"`.
- `scale_colour_*()` scales have been added to all palettes.

## tidyterra 0.3.0

CRAN release: 2022-10-12

- The package is back on **CRAN**.
- **dplyr**, **tidyr** and **tibble** are no longer attached by default.
  The required functions are reexported instead.
- The size of external files has been reduced.
- [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  can now omit the default `fill` of the layer with
  `geom_spatraster(fill = NA)` or `geom_spatraster(aes(fill = NULL))`.
- [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  now supports `aes(fill = ggplot2::after_stat())`.
- [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  now has improved internal handling of
  [`aes()`](https://ggplot2.tidyverse.org/reference/aes.html) and
  layers.
- [`stat_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  has been added.

## tidyterra 0.2.2

CRAN release: 2022-09-29

- The way **dplyr**, **tibble** and **tidyr** are attached has changed.
  These packages are now listed in Depends and are attached before
  **tidyterra** when [`library()`](https://rdrr.io/r/base/library.html)
  or [`require()`](https://rdrr.io/r/base/library.html) is called.
  Messages on load can be suppressed with
  `suppressPackageStartupMessages(library(tidyterra))`.

## tidyterra 0.2.1

CRAN release: 2022-09-23

- Faceting has been improved for plots whose facets are created from
  non-`Spat*` layers.
- Vignettes have been precomputed.
- [`geom_spatraster_rgb()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster_rgb.md)
  now works with
  [`facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
  ([\#35](https://github.com/dieghernan/tidyterra/issues/35)).

## tidyterra 0.2.0

CRAN release: 2022-06-21

- `asia.tif` has been added to `extdata`.
- `extdata/volcano2.tif` has been recreated using official DEM
  information from New Zealand. Source: [Auckland LiDAR 1m DEM
  (2013)](https://data.linz.govt.nz/layer/53405-auckland-lidar-1m-dem-2013/).
- The `volcano2` dataset has been added.
- [`scale_fill_cross_blended_c()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_cross_blended.md),
  [`scale_fill_hypso_c()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_hypso.md),
  [`scale_fill_whitebox_c()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_whitebox.md)
  and
  [`scale_fill_wiki_c()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_wiki.md)
  have been added as new gradient scales for hypsometry.
- [`slice_min()`](https://dplyr.tidyverse.org/reference/slice.html) and
  [`slice_max()`](https://dplyr.tidyverse.org/reference/slice.html) no
  longer error for `SpatRaster` objects and gain a new `na.rm` argument
  ([\#20](https://github.com/dieghernan/tidyterra/issues/20)).

## tidyterra 0.1.0

CRAN release: 2022-05-24

- A DOI has been added.
- The package has been released on **CRAN**.

## tidyterra 0.0.1

- Performance has been improved by using **data.table** objects
  internally instead of tibbles where possible and by adding
  compatibility with **dtplyr**.
- [`as_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/as_spatraster.md)
  now handles tibbles with characters and factors.
- [`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
  and
  [`geom_spatraster_rgb()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster_rgb.md)
  have been simplified and tested.
- [`geom_spatraster_contour()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spat_contour.md)
  and its family have been added.
- [`pull()`](https://dplyr.tidyverse.org/reference/pull.html),
  [`rename()`](https://dplyr.tidyverse.org/reference/rename.html) and
  [`transmute()`](https://dplyr.tidyverse.org/reference/transmute.html)
  methods have been added.
