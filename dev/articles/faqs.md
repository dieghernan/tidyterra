# tidyterra FAQs

This article collects [frequently asked
questions](https://github.com/dieghernan/tidyterra/discussions) about
using **tidyterra**, with a focus on the integration of **terra** and
**ggplot2**. You can ask for help or search existing questions using the
following links.

You can also ask on [Stack Overflow](https://stackoverflow.com/) using
the tag
[`tidyterra`](https://stackoverflow.com/questions/tagged/tidyterra).

- Report a bug
  \[[link](https://github.com/dieghernan/tidyterra/issues)\].
- Ask a question
  \[[link](https://github.com/dieghernan/tidyterra/discussions)\].

### Example data

#### Source

This article uses a sample of **LiDAR for Scotland Phase 5 - DSM**
provided by [The Scottish Remote Sensing
Portal](https://remotesensingdata.gov.scot/). These data are made
available under the [Open Government Licence
v3](http://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/).

#### About the file

The file `holyroodpark.tif` represents the DSM[^1] of [Holyrood Park,
Edinburgh (Scotland)](https://en.wikipedia.org/wiki/Holyrood_Park),
including [Arthur’s
Seat](https://en.wikipedia.org/wiki/Arthur%27s_Seat), an extinct
volcano, much like the well-known [Maungawhau / Mount
Eden](https://en.wikipedia.org/wiki/Maungawhau_/_Mount_Eden) volcano
represented in
[`datasets::volcano`](https://rdrr.io/r/datasets/volcano.html).

The original file has been cropped and downsampled for demonstration
purposes. `holyroodpark.tif` is available online in the `data-raw`
folder at <https://github.com/dieghernan/tidyterra/tree/main/data-raw>.

## Can I ask questions about tidyterra documentation?

The experimental **tidyterra** AI assistant answers questions using the
published release documentation. Open the chat button in the lower-right
corner of the [documentation
website](https://dieghernan.github.io/tidyterra/) or its [development
version](https://dieghernan.github.io/tidyterra/dev/). You can ask in
your preferred language and include the type of spatial object, the
function you are using and what you want to do.

Each answer can include a **Sources consulted** dropdown linking to the
documentation retrieved for that question. Open these sources to check
the answer. Code blocks have a **Copy code** button.

The assistant can give incorrect answers or examples and does not
execute R code. Check generated code before using it. Questions are sent
to Cloudflare for processing, so avoid including private data. You can
also use the FAQs, site search or community support links above.

## `NA` values are shown in gray

This is the default behavior of **ggplot2**. **tidyterra** color scales,
such as
[`scale_fill_whitebox_c()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_whitebox.md),
have `na.value = "transparent"` by default, which prevents `NA` values
from being filled[^2].

``` r

library(terra)
library(tidyterra)
library(ggplot2)

# Get raster data from Holyrood Park, Edinburgh.
holyrood <- "holyroodpark.tif"

r <- holyrood |>
  rast() |>
  filter(elevation > 80 & elevation < 180)

# Default behavior.
def <- ggplot() +
  geom_spatraster(data = r)

def +
  labs(
    title = "Default in ggplot2",
    subtitle = "NA values in gray"
  )

# Modify with scales.
def +
  scale_fill_continuous(na.value = "transparent") +
  labs(
    title = "Default colors in ggplot2",
    subtitle = "But NA values are not plotted"
  )

# Use a different scale provided by ggplot2.
def +
  scale_fill_viridis_c(na.value = "orange") +
  labs(
    title = "Use any ggplot2 fill scale",
    subtitle = "na.value = 'orange'"
  )
```

![Raster map of Holyrood Park elevation between 80 and 180 meters. Cells
outside that range appear gray, the default color for missing
values.](faqs_files/figure-html/fig-remove_nas-1.png)

\(a\) Default **ggplot2** color for `NA` values.

![Raster map of Holyrood Park elevation between 80 and 180 meters. Cells
outside that range are transparent, leaving only the selected terrain
visible.](faqs_files/figure-html/fig-remove_nas-2.png)

\(b\) Plot with transparent `NA` values.

![Raster map of Holyrood Park elevation between 80 and 180 meters. Cells
outside that range appear orange, distinguishing missing values from
mapped elevations.](faqs_files/figure-html/fig-remove_nas-3.png)

\(c\) `NA` values mapped with another color.

Figure 1: `NA` values in **ggplot2**.

## Labeling contours

Use
[`geom_spatraster_contour_text()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spat_contour.md)
for contour labels.

``` r

library(terra)
library(tidyterra)
library(ggplot2)

holyrood <- "holyroodpark.tif"

r <- rast(holyrood)

ggplot() +
  geom_spatraster_contour_text(data = r) +
  labs(title = "Labeling contours")

# With options and aesthetics.

# Use a labeler function so only selected breaks are labeled.
labeller <- function(labs) {
  # Must return a function.
  function(x) {
    x[!x %in% labs] <- NA
    scales::label_comma(suffix = " m.")(x)
  }
}

# Common labels across the plot.

labs <- c(100, 140, 180, 220)

ggplot(r) +
  geom_spatraster_contour_text(
    data = r,
    aes(
      linewidth = after_stat(level),
      size = after_stat(level),
      color = after_stat(level)
    ),
    breaks = seq(100, 250, 10),
    # Label selected isolines.
    label_format = labeller(labs = labs),
    family = "mono",
    fontface = "bold"
  ) +
  scale_linewidth_continuous(range = c(0.1, 0.5), breaks = labs) +
  scale_color_gradient(low = "grey50", high = "grey10", breaks = labs) +
  scale_size_continuous(range = c(2, 3), breaks = labs) +
  # Integrate scales.
  guides(
    linewidth = guide_legend("meters"),
    size = guide_legend("meters"),
    color = guide_legend("meters")
  ) +
  # Theme and titles.
  theme_bw() +
  theme(text = element_text(family = "mono")) +
  labs(
    title = "Labeling contours",
    subtitle = "With options: black-and-white plot"
  )
```

![Contour map of Holyrood Park surface elevation. Labeled lines trace
locations at equal elevation across the
terrain.](faqs_files/figure-html/fig-textcontour-1.png)

\(a\) Simple contour labels.

![Contour map of Holyrood Park surface elevation with lines every 10
meters from 100 to 250 meters. Selected lines at 100, 140, 180 and 220
meters carry labels. Darker, thicker lines mark higher
elevations.](faqs_files/figure-html/fig-textcontour-2.png)

\(b\) Alternative: labeled contours.

Figure 2: Contour labels with **tidyterra**.

### Contour labels with metR

With
[`fortify.SpatRaster()`](https://dieghernan.github.io/tidyterra/dev/reference/fortify.Spat.md),
you can use your `SpatRaster` directly with **metR** (see [Hexagonal
grids and other geoms](#fort)). Use `bins`, `binwidth` or `breaks` to
align both labels and lines:

``` r

library(metR)
br <- seq(100, 250, 10)
labs <- c(100, 140, 180, 220)

# Replicate the previous map with tidyterra and metR.
ggplot(r, aes(x, y)) +
  geom_spatraster_contour(
    data = r,
    aes(
      linewidth = after_stat(level),
      color = after_stat(level)
    ),
    breaks = br,
    # Do not inherit fortified aesthetics.
    inherit.aes = FALSE
  ) +
  geom_text_contour(
    aes(
      z = elevation,
      color = after_stat(level),
      size = after_stat(level)
    ),
    breaks = br,
    # Text options.
    check_overlap = TRUE,
    label.placer = label_placer_minmax(),
    stroke = 0.3,
    stroke.colour = "white",
    family = "mono",
    fontface = "bold",
    key_glyph = "path"
  ) +
  scale_linewidth_continuous(range = c(0.1, 0.5), breaks = labs) +
  scale_color_gradient(low = "grey50", high = "grey10", breaks = labs) +
  scale_size_continuous(range = c(2, 3), breaks = labs) +
  # Integrate scales.
  guides(
    linewidth = guide_legend("meters"),
    size = guide_legend("meters"),
    color = guide_legend("meters")
  ) +
  # Theme and titles.
  theme_bw() +
  theme(text = element_text(family = "mono")) +
  labs(
    title = "Labeling contours",
    subtitle = "tidyterra and metR: black-and-white plot",
    x = "",
    y = ""
  )
```

![Contour map of Holyrood Park surface elevation. Lines run every 10
meters from 100 to 250 meters, with selected levels labeled and higher
elevations shown by darker, thicker
lines.](faqs_files/figure-html/fig-metr-1.png)

Figure 3: Alternative (**metR**): contour labeling combining
**tidyterra** and the **metR** package with customized styling.

## Using a different color scale

Since **tidyterra** builds on **ggplot2**, refer to **ggplot2**
documentation on scales.

The following example illustrates hillshading, a terrain visualization
technique based on simulated illumination of a surface ([Horn
1981](#ref-horn1981hillshading)).

``` r

library(terra)
library(tidyterra)
library(ggplot2)

holyrood <- "holyroodpark.tif"

r <- rast(holyrood)

# Hillshade with gray colors.
slope <- terrain(r, "slope", unit = "radians")
aspect <- terrain(r, "aspect", unit = "radians")
# Multidirectional shadows.
hill <- shade(slope, aspect, 10, c(270, 15, 60, 330)) |> mean()

ggplot() +
  geom_spatraster(data = hill, show.legend = FALSE) +
  # Use a grayscale palette.
  scale_fill_gradientn(
    colours = grey(0:100 / 100),
    na.value = "transparent"
  ) +
  labs(title = "A hillshade plot with gray colors")
```

![Grayscale hillshade map of Holyrood Park. Light and dark shading
reveals slopes and relief without a color
legend.](faqs_files/figure-html/fig-greys-1.png)

Figure 4: Hillshade plot using grayscale colors to enhance terrain
relief.

## Can I change the default palette of my maps?

Set the `ggplot2.continuous.fill` option to change the session default
for continuous fill when the plot uses an implicit scale. For example,
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
can add its own scale, and
[`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md)
can use a raster’s color table.

``` r

library(terra)
library(tidyterra)
library(ggplot2)

holyrood <- "holyroodpark.tif"

r <- rast(holyrood)

p <- ggplot() +
  geom_spatraster(data = r)

# Set options.
tmp <- getOption("ggplot2.continuous.fill") # store current setting
options(ggplot2.continuous.fill = scale_fill_grass_c)

p

# Restore the previous setting.
options(ggplot2.continuous.fill = tmp)

p
```

![Raster map of Holyrood Park elevation using the GRASS color scale as
the session default. Color varies with
elevation.](faqs_files/figure-html/fig-default-1.png)

\(a\) Use the new default palette through options.

![Raster map of Holyrood Park elevation using the restored default
continuous color scale. Color varies with elevation across the
terrain.](faqs_files/figure-html/fig-default-2.png)

\(b\) Restoring the default palette.

Figure 5: Changing default **ggplot2** color palettes.

## My map tiles are blurry

Raster tiles can appear blurry after reprojection or downsampling.

Important

For Web Mercator tiles, keep the provider’s native CRS (EPSG:3857) with
`maptiles::get_tiles(project = FALSE)` and use the same CRS for the plot
with `ggplot2::coord_sf(crs = 3857)`. Use `maxcell = Inf` to skip
**tidyterra**’s sampling step. A change in CRS can still resample the
tile.

``` r

library(terra)
library(tidyterra)
library(ggplot2)
library(sf)
library(maptiles)

# Get a tile from a point in sf format.
p <- st_point(c(-3.166011, 55.945235)) |>
  st_sfc(crs = 4326) |>
  st_buffer(500)

tile1 <- get_tiles(
  p,
  provider = "OpenStreetMap",
  zoom = 14,
  cachedir = ".",
  crop = TRUE
)

ggplot() +
  geom_spatraster_rgb(data = tile1, maxcell = Inf) +
  labs(title = "CRS EPSG:4326") +
  theme_void()

st_crs(tile1)$epsg
#> [1] 4326

# Keep the tile in its native CRS (EPSG:3857).
tile2 <- get_tiles(
  p,
  provider = "OpenStreetMap",
  zoom = 14,
  cachedir = ".",
  crop = TRUE,
  project = FALSE
)

st_crs(tile2)$epsg
#> [1] 3857

# Now the tile is EPSG:3857.

ggplot() +
  geom_spatraster_rgb(data = tile2, maxcell = Inf) +
  # Force the CRS to EPSG:3857.
  coord_sf(crs = 3857) +
  labs(title = "CRS EPSG:3857") +
  theme_void()
```

![OpenStreetMap tile near Holyrood Park after resampling to EPSG:4326.
Roads and labels appear softer than in the native
tile.](faqs_files/figure-html/fig-blurrytile-1.png)

\(a\) Plot with resampled raster (EPSG:4326).

![OpenStreetMap tile near Holyrood Park in its native EPSG:3857
projection. Roads and labels appear sharp without extra
resampling.](faqs_files/figure-html/fig-blurrytile-2.png)

\(b\) Plot with native CRS, not resampled (EPSG:3857).

Figure 6: Impact of resampling on tile blurriness.

## Avoid degree labels on axes

By default,
[`ggplot2::coord_sf()`](https://ggplot2.tidyverse.org/reference/ggsf.html)
labels the axes in degrees. To show coordinates in the projected units
of the raster `r`, use `coord_sf(datum = pull_crs(r))`:

``` r

library(terra)
library(tidyterra)
library(ggplot2)
library(sf)

holyrood <- "holyroodpark.tif"

r <- rast(holyrood)

ggplot() +
  geom_spatraster(data = r) +
  labs(
    title = "Axis auto-converted to lon/lat",
    subtitle = paste("But SpatRaster is EPSG:", st_crs(r)$epsg)
  )

# Use datum.

ggplot() +
  geom_spatraster(data = r) +
  coord_sf(datum = pull_crs(r)) +
  labs(
    title = "Axis in the units of the SpatRaster",
    subtitle = paste("EPSG:", st_crs(r)$epsg)
  )
```

![Elevation raster map of Holyrood Park with longitude and latitude
labels on the axes, although the raster uses a projected coordinate
system.](faqs_files/figure-html/fig-modifydatum-1.png)

\(a\) Automatic longitude/latitude axes.

![Elevation raster map of Holyrood Park with axes labeled in the
raster's projected coordinate units. Color encodes surface
elevation.](faqs_files/figure-html/fig-modifydatum-2.png)

\(b\) Native coordinate system units.

Figure 7: Degree labels with **ggplot2**.

## Modify the number of axis breaks

Use
[`scales::breaks_extended()`](https://scales.r-lib.org/reference/breaks_extended.html)
to request an approximate number of breaks. The final count depends on
the coordinate range.

``` r

library(terra)
library(tidyterra)
library(ggplot2)
library(sf)

holyrood <- "holyroodpark.tif"

r <- rast(holyrood)

ggplot() +
  geom_spatraster(data = r) +
  labs(title = "Default axis breaks")

# Modify breaks on x and y.
ggplot() +
  geom_spatraster(data = r) +
  scale_y_continuous(breaks = scales::breaks_extended(n = 5)) +
  scale_x_continuous(breaks = scales::breaks_extended(n = 5)) +
  labs(title = "Fewer breaks with scales::breaks_extended()")
```

![Elevation raster map of Holyrood Park with the default number of
spatial axis ticks.](faqs_files/figure-html/fig-breaks-1.png)

\(a\) Default axis breaks.

![Elevation raster map of Holyrood Park with fewer, more widely spaced
ticks on both spatial axes. Fill color encodes surface
elevation.](faqs_files/figure-html/fig-breaks-2.png)

\(b\) Breaks modified using the **scales** package.

Figure 8: Spatial axis breaks with **ggplot2**.

## Plotting a `SpatRaster` with color tables

Note

We omitted the legends in this section’s figures to improve readability.

**tidyterra** provides several methods for handling `SpatRaster` objects
with color tables. This example uses `clc_edinburgh.tif`, available
online in the [data-raw
folder](https://github.com/dieghernan/tidyterra/tree/main/data-raw). It
contains data from the CORINE Land Cover dataset (2018) for
Edinburgh[^3].

``` r

library(terra)
library(tidyterra)
library(ggplot2)

# Get a SpatRaster with a color table.
r_coltab <- rast("clc_edinburgh.tif")

has.colors(r_coltab)
#> [1] TRUE

r_coltab
#> class       : SpatRaster
#> size        : 196, 311, 1  (nrow, ncol, nlyr)
#> resolution  : 178.8719, 177.9949  (x, y)
#> extent      : -380397.3, -324768.1, 7533021, 7567908  (xmin, xmax, ymin, ymax)
#> coord. ref. : WGS 84 / Pseudo-Mercator (EPSG:3857)
#> source      : clc_edinburgh.tif
#> color table : 1
#> categories  : label
#> name        :                   label
#> min value   : Continuous urban fabric
#> max value   :           Sea and ocean

# Native handling by terra.
plot(r_coltab, legend = FALSE)
```

![Categorical land-cover map of Edinburgh using the raster's stored
color table. Differently colored areas mark land-cover
classes.](faqs_files/figure-html/fig-coltab-1.png)

Figure 9: Color tables: native plot with the **terra** package.

``` r

# Plot with `autoplot()`.
autoplot(r_coltab, maxcell = Inf, show.legend = FALSE) +
  labs(title = "autoplot()")

# Plot with `geom_spatraster()`.
ggplot() +
  geom_spatraster(data = r_coltab, maxcell = Inf, show.legend = FALSE) +
  labs(title = "geom_spatraster()")

# Add the color table with `scale_fill_coltab()`.
ggplot() +
  geom_spatraster(
    data = r_coltab,
    use_coltab = FALSE,
    maxcell = Inf,
    show.legend = FALSE
  ) +
  scale_fill_coltab(data = r_coltab) +
  labs(title = "scale_fill_coltab()")

# Extract named colors and use `scale_fill_manual()`.
cols <- get_coltab_pal(r_coltab)

cols |> head()
#>                    Continuous urban fabric 
#>                                  "#E6004D" 
#>                 Discontinuous urban fabric 
#>                                  "#FF0000" 
#>             Industrial or commercial units 
#>                                  "#CC4DF2" 
#> Road and rail networks and associated land 
#>                                  "#CC0000" 
#>                                 Port areas 
#>                                  "#E6CCCC" 
#>                                   Airports 
#>                                  "#E6CCE6"

# Use the extracted colors.
ggplot() +
  geom_spatraster(
    data = r_coltab,
    use_coltab = FALSE,
    maxcell = Inf,
    show.legend = FALSE
  ) +
  scale_fill_manual(
    values = cols,
    na.value = "transparent",
    na.translate = FALSE
  ) +
  labs(title = "scale_fill_manual() method")
```

![Categorical land-cover map of Edinburgh using autoplot and the
raster's stored colors. Colored regions distinguish land-cover
classes.](faqs_files/figure-html/fig-tidyterra-1.png)

\(a\)
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).

![Categorical land-cover map of Edinburgh using geom_spatraster and the
raster's stored colors. Colored regions distinguish land-cover
classes.](faqs_files/figure-html/fig-tidyterra-2.png)

\(b\)
[`geom_spatraster()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster.md).

![Categorical land-cover map of Edinburgh using an explicit color-table
scale. Colored regions distinguish land-cover
classes.](faqs_files/figure-html/fig-tidyterra-3.png)

\(c\)
[`scale_fill_coltab()`](https://dieghernan.github.io/tidyterra/dev/reference/scale_coltab.md).

![Categorical land-cover map of Edinburgh using extracted named colors.
Colored regions distinguish land-cover
classes.](faqs_files/figure-html/fig-tidyterra-4.png)

\(d\) Named colors with
[`scale_fill_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html).

Figure 10: Plotting with raster color tables.

## Use with gganimate

You can animate **tidyterra** maps with **gganimate**, as shown in this
example from [@frzambra](https://github.com/frzambra):

``` r

library(gganimate)
library(tidyterra)
library(geodata)
library(ggplot2)

temp <- worldclim_country("che", "tavg", path = ".")

che_cont <- gadm("che", level = 0, path = ".")

temp_m <- crop(temp, che_cont, mask = TRUE)
names(temp_m) <- month.name

anim <- ggplot() +
  geom_spatraster(data = temp_m) +
  scale_fill_viridis_c(
    option = "inferno",
    na.value = "transparent",
    labels = scales::label_number(suffix = "º C")
  ) +
  transition_manual(lyr) +
  theme_bw() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank()
  ) +
  labs(
    title = "Avg temp Switzerland: {current_frame}",
    fill = ""
  )

gganimate::animate(anim, duration = 12, device = "ragg_png")
```

![Animated raster maps of average monthly temperature across
Switzerland. Each frame shows one month, with color encoding temperature
in degrees Celsius.](che_temp.gif)

Figure 11: Animation of average monthly temperatures.

## North arrows and scale bars

**tidyterra** does not provide north arrows or scale bars directly for
**ggplot2** plots, but you can use **ggspatial** functions
([`ggspatial::annotation_north_arrow()`](https://paleolimbot.github.io/ggspatial/reference/annotation_north_arrow.html)
and
[`ggspatial::annotation_scale()`](https://paleolimbot.github.io/ggspatial/reference/annotation_scale.html)):

``` r

library(terra)
library(tidyterra)
library(ggplot2)
library(ggspatial)

holyrood <- "holyroodpark.tif"

r <- rast(holyrood)

autoplot(r) +
  annotation_north_arrow(
    which_north = "true",
    pad_x = unit(0.8, "npc"),
    pad_y = unit(0.75, "npc"),
    style = north_arrow_fancy_orienteering()
  ) +
  annotation_scale(
    height = unit(0.015, "npc"),
    width_hint = 0.5,
    pad_x = unit(0.07, "npc"),
    pad_y = unit(0.07, "npc"),
    text_cex = 0.8
  )
```

![Elevation raster map of Holyrood Park with a north arrow in the upper
right and a distance scale in the lower left. Color encodes surface
elevation.](faqs_files/figure-html/fig-northarrow-1.png)

Figure 12: Map with north arrow (top right) and scale bar (bottom left)
annotations added using **ggspatial**.

## How to overlay a `SpatRaster` on an RGB tile

Use
[`geom_spatraster_rgb()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spatraster_rgb.md)
for the RGB `SpatRaster` background tile, then add your data layers on
top. Use **ggblend** to blend the layers, as shown below. For more
examples, see [My ggplot2 blending
adventure](https://barney.fly.dev/2026/01/27/ggplot2-blending-adventure/)
by Barney Harris.

The example uses
[`geodata::worldclim_country()`](https://rspatial.github.io/geodata/reference/worldclim.html)
to retrieve monthly precipitation data for Switzerland from WorldClim 2
([Fick and Hijmans 2017](#ref-fick2017worldclim)). It averages the 12
monthly layers and overlays the result on a shaded relief basemap from
Esri.

``` r

library(terra)
library(tidyterra)
library(ggplot2)
library(sf)
# Get example data.
library(maptiles)
library(geodata)
library(ggblend)

# Area of interest.
aoi <- gadm(country = "CHE", path = ".", level = 0) |>
  project("EPSG:3857")

# Tile.
rgb_tile <- get_tiles(
  aoi,
  crop = TRUE,
  provider = "Esri.WorldShadedRelief",
  zoom = 8,
  project = FALSE,
  cachedir = "."
)

# Climate data (mean precipitation).
clim <- worldclim_country("CHE", var = "prec", path = ".") |>
  project(rgb_tile) |>
  mask(aoi) |>
  terra::mean()

# Labels.
cap_lab <- paste0(
  c(
    "Tiles © Esri - Source: Esri",
    "Data: © Copyright 2020-2022, WorldClim.org."
  ),
  collapse = "\n"
)
tit_lab <- "Average precipitation in Switzerland"

ggplot(aoi) +
  list(
    geom_spatraster_rgb(data = rgb_tile, maxcell = Inf),
    geom_spatraster(data = clim, maxcell = Inf)
  ) |>
  blend("multiply") +
  geom_spatvector(fill = NA) +
  scale_fill_whitebox_c(
    palette = "deep",
    labels = scales::label_number(suffix = " mm.")
  ) +
  coord_sf(expand = FALSE) +
  labs(
    title = tit_lab,
    subtitle = "With continuous overlay",
    fill = "Precipitation",
    caption = cap_lab
  )
```

![Map of Switzerland with mean monthly precipitation blended with a
shaded relief background. Fill color encodes precipitation in
millimeters, and the country boundary outlines the
data.](faqs_files/figure-html/fig-overlay_cont-1.png)

Figure 13: Continuous precipitation data blended with an RGB shaded
relief tile using **ggblend**.

You can create variations with binned legends and filled contours using
[`geom_spatraster_contour_filled()`](https://dieghernan.github.io/tidyterra/dev/reference/geom_spat_contour.md):

``` r

# Binned legend.
ggplot(aoi) +
  list(
    geom_spatraster_rgb(data = rgb_tile, maxcell = Inf),
    geom_spatraster(data = clim, maxcell = Inf)
  ) |>
  blend("multiply") +
  geom_spatvector(fill = NA) +
  scale_fill_whitebox_b(
    palette = "deep",
    n.breaks = 4,
    labels = scales::label_number(suffix = " mm.")
  ) +
  coord_sf(expand = FALSE) +
  labs(
    title = tit_lab,
    subtitle = "With overlay: binned legend",
    fill = "Precipitation",
    caption = cap_lab
  )

# Filled contour.
ggplot(aoi) +
  list(
    geom_spatraster_rgb(data = rgb_tile, maxcell = Inf),
    geom_spatraster_contour_filled(data = clim, bins = 4, maxcell = Inf)
  ) |>
  blend("multiply") +
  geom_spatvector(fill = NA) +
  coord_sf(expand = FALSE) +
  scale_fill_whitebox_d(
    palette = "deep",
    guide = guide_legend(reverse = TRUE)
  ) +
  labs(
    title = tit_lab,
    subtitle = "With overlay and filled contour",
    fill = "Precipitation (mm)",
    caption = cap_lab
  )
```

![Map of Switzerland with shaded relief blended with a precipitation
raster. Fill color groups mean monthly precipitation into discrete
ranges.](faqs_files/figure-html/fig-overlay_alt-1.png)

\(a\) Binned precipitation legend.

![Map of Switzerland with shaded relief beneath four filled
precipitation contour bands. The country boundary outlines the
bands.](faqs_files/figure-html/fig-overlay_alt-2.png)

\(b\) Contour representation.

Figure 14: Alternative overlay approaches.

## Hexagonal grids and other geoms

Use
[`stat_summary_hex()`](https://ggplot2.tidyverse.org/reference/stat_summary_2d.html)
to aggregate raster cell centers into hexagonal bins. The plot uses the
coordinates supplied by
[`fortify.SpatRaster()`](https://dieghernan.github.io/tidyterra/dev/reference/fortify.Spat.md).
Set `coord_sf(crs = pull_crs(r))` to use the raster’s CRS.

``` r

library(terra)
library(tidyterra)
library(ggplot2)

holyrood <- "holyroodpark.tif"

r <- rast(holyrood)

# With a hexagonal grid.
ggplot(r, aes(x, y, z = elevation)) +
  stat_summary_hex(
    fun = mean,
    color = NA,
    linewidth = 0,
    # Set the number of bins used to aggregate cell centers.
    bins = 30
  ) +
  coord_sf(crs = pull_crs(r)) +
  labs(
    title = "Hexagonal SpatRaster",
    subtitle = "Using implicit fortify() and stat_summary_hex()",
    x = NULL,
    y = NULL
  )
```

![Hexagonal tile map of Holyrood Park. Fill color encodes the mean
surface elevation in each
hexagon.](faqs_files/figure-html/fig-hex_grid-1.png)

Figure 15: Elevation data aggregated and visualized as hexagonal grid
cells.

You do not need to call
[`fortify.SpatRaster()`](https://dieghernan.github.io/tidyterra/dev/reference/fortify.Spat.md)
directly because **ggplot2** invokes it implicitly when you use
`ggplot(data = a_spatraster)`.

Thanks to this extension mechanism, you can use additional geoms and
stats from **ggplot2**:

``` r

# Point plot.
ggplot(r, aes(x, y, z = elevation), maxcell = 1000) +
  geom_point(
    aes(size = elevation, alpha = elevation),
    fill = "darkblue",
    color = "grey50",
    shape = 21
  ) +
  coord_sf(crs = pull_crs(r)) +
  scale_radius(range = c(1, 5)) +
  scale_alpha(range = c(0.01, 1)) +
  labs(
    title = "SpatRaster as points",
    subtitle = "Using implicit fortify()",
    x = NULL,
    y = NULL
  )
```

![Point map of Holyrood Park surface elevation. Larger, less transparent
points represent higher elevations. Smaller, fainter points represent
lower elevations.](faqs_files/figure-html/fig-alt_points-1.png)

Figure 16: Elevation data represented as points with size and
transparency scaled by elevation values.

### tidyterra and metR

**metR** provides **ggplot2** extensions, primarily for meteorological
data visualization. As shown previously (see [Labeling
contours](#label-contour)), you can combine both packages to create
rich, complex plots.

``` r

# Load libraries and files.
library(terra)
library(tidyterra)
library(ggplot2)
library(metR)

holyrood <- "holyroodpark.tif"

r <- rast(holyrood)

ggplot(r, aes(x, y)) +
  geom_relief(aes(z = elevation)) +
  geom_spatraster(
    data = r,
    inherit.aes = FALSE,
    aes(alpha = after_stat(value))
  ) +
  scale_fill_cross_blended_c(breaks = seq(0, 250, 25)) +
  scale_alpha(range = c(1, 0.25)) +
  guides(alpha = "none", fill = guide_legend(reverse = TRUE)) +
  labs(x = "", y = "", title = "tidyterra and metR: reliefs")
```

![Relief map of Holyrood Park with shaded terrain beneath a colored
elevation raster. Higher elevations are more transparent, exposing more
of the underlying relief.](faqs_files/figure-html/fig-metrdemo-1.png)

Figure 17: Relief rendering combining **tidyterra** for raster plotting
and **metR** for terrain relief representation.

### tidyterra and ggblend

**ggblend** provides operations for blending, copying, adjusting and
compositing layers in **ggplot2**. As shown in [How to overlay a
`SpatRaster` on an RGB tile](#overlay), you can use **ggblend** with
**tidyterra** to blend raster layers. The following example combines a
multidirectional hillshade as described by ([Royé
2022](#ref-roye_hillshade_2022)) with a colored elevation raster to
highlight terrain relief.

``` r

library(terra)
library(tidyterra)
library(ggplot2)
library(metR)
library(ggblend)

holyrood <- "holyroodpark.tif"

r <- rast(holyrood)

# Hillshade with gray colors.
slope <- terrain(r, "slope", unit = "radians")
aspect <- terrain(r, "aspect", unit = "radians")

# Multidirectional shadows.
hill <- shade(slope, aspect, 45, direction = c(225, 270, 315, 360)) |> mean()

# Additional stretching to increase contrast.
q <- as.numeric(
  quantile(values(hill), c(0.25, 0.75), na.rm = TRUE)
)

hill_stretch <- clamp((hill - q[1]) / diff(q), 0, 1)

hill_plot <- ggplot() +
  geom_spatraster(data = hill_stretch, show.legend = FALSE, maxcell = Inf) +
  scale_fill_gradient(
    high = "white",
    low = "gray80",
    na.value = "transparent"
  )

# Extract the hillshade colors.
hill_cols <- layer_data(hill_plot) |>
  pull(fill)

# Use the extracted colors to blend the hillshade with the elevation raster.

ggplot() +
  list(
    geom_spatraster(data = r),
    scale_fill_cross_blended_c(breaks = seq(0, 250, 25)),
    geom_spatraster(data = hill_stretch, fill = hill_cols)
  ) |>
  blend("multiply") +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(x = "", y = "", title = "tidyterra and ggblend: Hillshade")
```

![Map of Holyrood Park with a grayscale hillshade blended with a colored
elevation raster to highlight terrain
relief.](faqs_files/figure-html/fig-blenddemo-1.png)

Figure 18: Elevation and hillshade layers plotted with **tidyterra** and
blended using **ggblend**.

## References

Fick, Stephen E., and Robert J. Hijmans. 2017. “WorldClim 2: New 1-Km
Spatial Resolution Climate Surfaces for Global Land Areas.”
*International Journal of Climatology* 37 (12): 4302–15.
<https://doi.org/10.1002/joc.5086>.

Harris, Barney. 2026. “My ggplot2 Blending Adventure.” January 27.
<https://barney.fly.dev/2026/01/27/ggplot2-blending-adventure/>.

Hernangómez, Diego. 2022a. “Hillshade, Colors and Marginal Plots with
tidyterra (I): How to Overlay SpatRasters.” October 17.
<https://dieghernan.github.io/202210_tidyterra-hillshade/>.

Hernangómez, Diego. 2022b. “Hillshade, Colors and Marginal Plots with
tidyterra (II): The Rain in Spain Does Not Stay Mainly in the Plain.”
December 12.
<https://dieghernan.github.io/202212_tidyterra-hillshade-2/>.

Horn, Berthold K. P. 1981. “Hill Shading and the Reflectance Map.”
*Proceedings of the IEEE* 69 (1): 14–47.
<https://doi.org/10.1109/PROC.1981.11918>.

Royé, Dominic. 2022. “Hillshade Effects.” July 20.
<https://dominicroye.github.io/blog/hillshade-effect/>.

[^1]: Digital surface model, representing the elevation of the visible
    surface in the corresponding area.

[^2]: `na.value = NA` can also be used for the same purpose in most
    cases. However, when the proportion of non-`NA` cells is small, it
    can produce unwanted results. See
    [\#120](https://github.com/dieghernan/tidyterra/issues/120).

[^3]: The original file has been cropped, the numeric values have been
    converted to their corresponding labels and factors and the
    corresponding color table has been added as described in
    <https://collections.sentinel-hub.com/corine-land-cover/readme.html>.
