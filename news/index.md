# Changelog

## RuHere 1.1.2 (December 2026)

- Fix additional_predicates in
  [`request_gbif()`](https://wevertonbio.github.io/RuHere/reference/request_gbif.md)
  to allow combinations of `pred_and()` and `pred_or()`.
- RuHere now depends on rgbif (\>= 3.9.0) due to changes in taxon keys,
  which were switched from the GBIF Backbone to the COL (Catalogue of
  Life) Extended Release.
- In
  [`standardize_countries()`](https://wevertonbio.github.io/RuHere/reference/standardize_countries.md)
  and
  [`standardize_states()`](https://wevertonbio.github.io/RuHere/reference/standardize_states.md),
  sanitize non-alphabetic strings (e.g., “?”) to NA before fuzzy
  matching to prevent row expansion on merge.
- New function
  [`fix_species_names()`](https://wevertonbio.github.io/RuHere/reference/fix_species_names.md):
  replaces misspelled, outdated, or unstandardized species names in an
  occurrence dataset using a user-supplied reference dictionary.
- Handle NA coordinates, fix positional args, and optimize
  c`heck_countries()` and
  [`check_states()`](https://wevertonbio.github.io/RuHere/reference/check_states.md).
- In
  [`flag_duplicates()`](https://wevertonbio.github.io/RuHere/reference/flag_duplicates.md),
  `replace terra::extract()` with
  [`terra::cellFromXY()`](https://rspatial.github.io/terra/reference/xyCellFrom.html),
  deduplicate via `!duplicated(..., by = to_group)` on a lightweight
  subset, preserve original row order and input class, and avoid
  grouping NA coordinates/cells as duplicates.
- In
  [`check_countries()`](https://wevertonbio.github.io/RuHere/reference/check_countries.md)
  &
  [`check_states()`](https://wevertonbio.github.io/RuHere/reference/check_states.md):
  Use `data.table` radix grouping and two-stage buffering (applying
  [`terra::buffer()`](https://rspatial.github.io/terra/reference/buffer.html)
  only when points fall outside the raw polygon), filter out NA
  coordinates before spatialization, and use `DT[, ("col") := ...]` with
  `setcolorder()` to avoid column reallocation errors.
- In
  [`flag_fossil()`](https://wevertonbio.github.io/RuHere/reference/flag_fossil.md),
  [`flag_cultivated()`](https://wevertonbio.github.io/RuHere/reference/flag_cultivated.md),
  &
  [`flag_inaturalist()`](https://wevertonbio.github.io/RuHere/reference/flag_inaturalist.md),
  perform case-insensitive regex matching on unique column values only
  to speed up performance.
- In
  [`remove_invalid_coordinates()`](https://wevertonbio.github.io/RuHere/reference/remove_invalid_coordinates.md)
  &
  [`flag_year()`](https://wevertonbio.github.io/RuHere/reference/flag_year.md):
  Standardize input argument checks, suppress numeric coercion warnings,
  and ensure consistent return types when `return_invalid = TRUE`.
- Handle missing distribution data as `NA` and use `fill = TRUE` in
  [`flag_faunabr()`](https://wevertonbio.github.io/RuHere/reference/flag_faunabr.md)
  and
  [`flag_florabr()`](https://wevertonbio.github.io/RuHere/reference/flag_florabr.md)
  (Issue [\#23](https://github.com/wevertonbio/RuHere/issues/23))
- Resolve origin/column bugs and optimize spatial checks in
  [`flag_bien()`](https://wevertonbio.github.io/RuHere/reference/flag_bien.md),
  [`flag_iucn()`](https://wevertonbio.github.io/RuHere/reference/flag_iucn.md),
  and
  [`flag_wcvp()`](https://wevertonbio.github.io/RuHere/reference/flag_wcvp.md).
- In
  [`standardize_countries()`](https://wevertonbio.github.io/RuHere/reference/standardize_countries.md)
  and
  [`standardize_states()`](https://wevertonbio.github.io/RuHere/reference/standardize_states.md),
  resolve ambiguous fuzzy matches via coordinates and handle all-NA
  coordinate columns to prevent row expansion.
- Prevent duplicate field name errors in
  [`map_here()`](https://wevertonbio.github.io/RuHere/reference/map_here.md).
- Remove idigio from package because the legacy iDigBio API has been
  retired.

## RuHere 1.1.1 (October 2026)

CRAN release: 2026-10-20

- Add datasets from GABI and from Vascular epiphytes of the South
  America Dry Diagonal to
  [`get_datapaper()`](https://wevertonbio.github.io/RuHere/reference/get_datapaper.md)
  and
  [`cite_datapaper()`](https://wevertonbio.github.io/RuHere/reference/cite_datapaper.md).
- In
  [`faunabr_here()`](https://wevertonbio.github.io/RuHere/reference/faunabr_here.md)
  and
  [`florabr_here()`](https://wevertonbio.github.io/RuHere/reference/florabr_here.md),
  add the `get_fixed_version` argument to allow users to download fixed
  versions of faunabr and florabr, with `TRUE` as the default.
- In
  [`map_here()`](https://wevertonbio.github.io/RuHere/reference/map_here.md),
  add the `map.types` argument to allow users to select which background
  map layers to display, with “OpenStreetMap” as the default layer.
- RuHere now depends on faunabr (\>= 1.1.2) and florabr(\>= 1.4.0.).
- Update datasets to be compatible with florabr 1.4.0.
- Fix bug in
  [`flag_consensus()`](https://wevertonbio.github.io/RuHere/reference/flag_consensus.md)
  when using “bien” as one of the flags.
- Fix bug in
  [`map_here()`](https://wevertonbio.github.io/RuHere/reference/map_here.md)
  when the column flags have NA.
- Fix bug when using additional/user flags in
  [`summarize_flags()`](https://wevertonbio.github.io/RuHere/reference/summarize_flags.md).
- Add new function:
  [`request_gbif_specieslist()`](https://wevertonbio.github.io/RuHere/reference/request_gbif_specieslist.md).
- Fig bug in
  [`remove_flagged()`](https://wevertonbio.github.io/RuHere/reference/remove_flagged.md)
  when occ is a data.table.
- In
  [`ggmap_here()`](https://wevertonbio.github.io/RuHere/reference/ggmap_here.md),
  add option to remove records with coordinates outside the Earth.

## RuHere 1.1.0 (August 2026)

CRAN release: 2026-08-27

- Fix bug in
  [`remove_flagged()`](https://wevertonbio.github.io/RuHere/reference/remove_flagged.md)
  when flag is not “all”.
- Add new functions:
  [`inventory_completeness()`](https://wevertonbio.github.io/RuHere/reference/inventory_completeness.md),
  [`count_flags()`](https://wevertonbio.github.io/RuHere/reference/count_flags.md),
  [`get_datapaper()`](https://wevertonbio.github.io/RuHere/reference/get_datapaper.md),
  and
  [`cite_datapaper()`](https://wevertonbio.github.io/RuHere/reference/cite_datapaper.md).
- Add new dataset `atlantic_amphibians` to run example of
  [`inventory_completeness()`](https://wevertonbio.github.io/RuHere/reference/inventory_completeness.md)
- [`request_gbif()`](https://wevertonbio.github.io/RuHere/reference/request_gbif.md)
  now checks for GBIF credentials and returns a clear error pointing to
  [`set_gbif_credentials()`](https://wevertonbio.github.io/RuHere/reference/set_gbif_credentials.md)
  if missing, instead of an uninformative error from rgbif.
- Clarify in the documentation that TRUE/FALSE semantics are consistent
  across all flagging functions: `TRUE` means the record passed the test
  and is eligible for retention.
- Standardize terminology to “specialists’ range information” across
  function documentation.
- Clarify in
  [`bien_here()`](https://wevertonbio.github.io/RuHere/reference/bien_here.md)
  that BIEN range polygons are derived from ecological niche models,
  unlike the taxonomist-curated data from IUCN, WCVP, florabr, and
  faunabr.
- Add authentication notes and updated examples to
  [`request_gbif()`](https://wevertonbio.github.io/RuHere/reference/request_gbif.md),
  [`get_specieslink()`](https://wevertonbio.github.io/RuHere/reference/get_specieslink.md),
  and
  [`iucn_here()`](https://wevertonbio.github.io/RuHere/reference/iucn_here.md).
- Fix incorrect documentation of the `verbose` argument in
  [`flag_wcvp()`](https://wevertonbio.github.io/RuHere/reference/flag_wcvp.md).
- RuHere now depends on **faunabr** (\>= 1.1.1).
- Update vignette for obtaining data: add GBIF citation guidelines and
  instructions for using
  [`get_datapaper()`](https://wevertonbio.github.io/RuHere/reference/get_datapaper.md).
- Add GBIF references in `occurrences`, `occ_gbif`, and `occ_flagged`.
- Fix bug in
  [`flag_bien()`](https://wevertonbio.github.io/RuHere/reference/flag_bien.md)
  when `occ` is a `data.table` object.
- In
  [`bind_here()`](https://wevertonbio.github.io/RuHere/reference/bind_here.md),
  add argument `ignore.attr` to allow binding columns with different
  attributes (e.g. class).
- In
  [`format_columns()`](https://wevertonbio.github.io/RuHere/reference/format_columns.md),
  force column `eventDate` to be a character.
- Add new function
  [`request_gbif_specieslist()`](https://wevertonbio.github.io/RuHere/reference/request_gbif_specieslist.md).

## RuHere 1.0.1 (February 2026)

CRAN release: 2026-02-17

- Initial CRAN submission.
