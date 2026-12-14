# Interactive Visualization of Occurrence Flags with mapview

This function creates an interactive map of occurrence records using
**mapview**, visually highlighting flags. This tool helps users explore
which records were flagged by one or more validation functions and
inspect them directly on the map.

## Usage

``` r
map_here(
  occ,
  species = NULL,
  long = "decimalLongitude",
  lat = "decimalLatitude",
  flags = "all",
  additional_flags = NULL,
  names_additional_flags = NULL,
  col_additional_flags = NULL,
  show_no_flagged = TRUE,
  cex = 6,
  lwd = 2,
  col_points = NULL,
  label = NULL,
  map.types = c("OpenStreetMap", "Esri.WorldImagery", "OpenTopoMap", "CartoDB.Positron",
    "CartoDB.DarkMatter"),
  ...
)
```

## Arguments

- occ:

  (data.frame or data.table) a dataset containing occurrence records
  that has been processed by one or more flagging functions. See
  *Details* for available flag types.

- species:

  (character) name(s) of the species to subset and plot. Default is
  `NULL`, meaning that all records for all species are plotted.

- long:

  (character) the name of the column in `occ` that contains the
  longitude values. Default is `"decimalLongitude"`.

- lat:

  (character) the name of the column in `occ` that contains the latitude
  values. Default is `"decimalLatitude"`.

- flags:

  (character) the flags to be used for coloring the records. Use `"all"`
  to display all available flags. See *Details* for all options. Default
  is `"all"`.

- additional_flags:

  (character) an optional character vector with the names of additional
  logical columns in `occ` to be used as flags. Default is `NULL`.

- names_additional_flags:

  (character) display names for the flags provided in `additional_flags`
  to be shown in the map legend. Required when `additional_flags` is not
  `NULL` and must have the same length as `additional_flags`. Default is
  `NULL`.

- col_additional_flags:

  (character) colors for the records flagged in `additional_flags`.
  Required when `additional_flags` is not `NULL` and must have the same
  length as `additional_flags`. Default is `NULL`.

- show_no_flagged:

  (logical) whether to display records that did not receive any flag.
  Default is `TRUE`.

- cex:

  (numeric) point size for plotting occurrences. Default is `6`.

- lwd:

  (numeric) line width for point borders. Default is `2`.

- col_points:

  (character) a **named vector** assigning colors to each flag. If
  `NULL`, default colors from the internal object
  [`RuHere::flag_colors`](https://wevertonbio.github.io/RuHere/reference/flag_colors.md)
  are used.

- label:

  (character) column name in `occ` to use as the mouseover label.
  Default is `NULL`, in which case the record's row number is displayed.

- map.types:

  (character) background map layers to display. Defaults to
  `c("OpenStreetMap", "Esri.WorldImagery", "OpenTopoMap", "CartoDB.Positron", "CartoDB.DarkMatter")`.
  See
  [`?mapview::mapview`](https://r-spatial.github.io/mapview/reference/mapView.html)
  for additional options.

- ...:

  additional arguments passed to
  [`mapview::mapview()`](https://r-spatial.github.io/mapview/reference/mapView.html).

## Value

An interactive `mapview` object displaying flagged and optionally
unflagged occurrence records.

## Details

The following built-in flags are recognized when `flags = "all"` (or can
be passed individually without the `_flag` suffix): `correct_country`,
`correct_state`, `cultivated`, `fossil`, `inaturalist`, `faunabr`,
`florabr`, `wcvp`, `iucn`, `bien`, `duplicated`, `thin_geo`, `thin_env`,
`consensus`, `year`, as well as `CoordinateCleaner` flags (`.val`,
`.equ`, `.zer`, `.cap`, `.cen`, `.sea`, `.urb`, `.otl`, `.gbf`, `.inst`,
and `.aohi`).

Users may also supply additional logical columns using
`additional_flags`, providing corresponding display names
(`names_additional_flags`) and colors (`col_additional_flags`).

## Examples

``` r
# \donttest{
# Load example data
data("occ_flagged", package = "RuHere")
# Visualize flags interactively
map_here(occ = occ_flagged, label = "record_id")
# }
```
