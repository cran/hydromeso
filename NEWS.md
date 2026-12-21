# hydromeso 0.1.1

## Bug fixes

* `classify_mesohabitat_raster()` now respects `overwrite = FALSE` and refuses
  to replace an existing `filename`. Previously it always overwrote.
* `summarize_mesohabitat()`, `modal_mesohabitat()`, `write_mesohabitat()`, and
  `plot_mesohabitat()` now take class labels from the classified object (a
  raster's category table, or a table's or vector's class and label columns).
  Previously, results from a custom scheme that had been written to a file and
  read back were silently relabelled with the default scheme's class names.
  `summarize_mesohabitat()` and `modal_mesohabitat()` gain a `scheme` argument,
  and `write_mesohabitat()` and `plot_mesohabitat()` default to `scheme = NULL`.
* Classified rasters now carry a colour table keyed by class ID, and
  `plot_mesohabitat()` draws each class in its own colour. Previously colours
  shifted when a class was absent, so maps disagreed with the shared legend.
  The colour table is kept in GeoTIFF output, so GIS software shows the same
  colours.
* Table files are now read with `utils::read.csv()` (`.csv`),
  `utils::read.delim()` (`.tsv`), or `utils::read.table()` with the same quoting
  rules (other extensions). Previously apostrophes and `#` in text fields could
  silently drop rows.
* `compare_mesohabitat()` now reports cells that are classified in one raster
  but not the other (for example, cells that dried or newly wetted) as
  transitions to or from an unclassified state. They count as change by
  default and are summarized in the new `newly_unclassified_area_m2` and
  `newly_classified_area_m2` elements. Use `include_unclassified = FALSE` for
  the previous behaviour. Previously such cells were dropped without notice.
  `compare_mesohabitat()` also checks that both rasters use the same class
  table, and its transitions, gains, and losses now include class labels.

## Minor improvements

* `classify_mesohabitat_vector()` now returns the label attribute as an
  unordered factor, matching `classify_mesohabitat_table()`.
* `mesohabitat_from_median_hydraulics()` also returns `valid_scenarios`, the
  number of scenarios with both depth and velocity in each cell, and documents
  how `na.rm = TRUE` affects cells that are often dry.
* `convert_hydraulic_units()` documents exactly how round imperial values fall
  at the metric thresholds of the default scheme.
* Documentation: `denominator = "non_na"` is documented as an alias of
  `"classified"`; more functions have examples.

## Documentation and metadata

* The default scheme is now cited to its peer-reviewed publication: Cordero, E.
  and Harris, A. (2026). Satellite-based surface water change detection and
  mesohabitat classification at Big Blue—Kansas Rivers confluence. *Ecological
  Informatics*, 99, 104110. <https://doi.org/10.1016/j.ecoinf.2026.104110>.
  This replaces the earlier SSRN preprint citation throughout.
* `citation("hydromeso")` now includes the package's CRAN DOI and the
  published article.
* The README now gives CRAN installation instructions.

# hydromeso 0.1.0

* Initial package release.
* Replaced synthetic raster examples with a compact sample derived from the
  Cordero-Harris HEC-RAS depth and velocity data for the Big Blue-Kansas Rivers
  confluence.
* Added the exact eight-class Cordero-Harris default scheme and validated custom rectangular schemes.
* Added classification for numeric, tabular, vector, raster, and scenario inputs.
* Added summaries, scenario comparison, plotting, unit conversion, and GIS/table export.
