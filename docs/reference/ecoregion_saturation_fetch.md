# Fetch GBIF occurrences per taxon until its ecoregion set saturates

Fetch GBIF occurrences per taxon until its ecoregion set saturates

## Usage

``` r
ecoregion_saturation_fetch(
  taxnames = NULL,
  gbif_taxa = NULL,
  n_occur = 1000,
  batch_size = 250,
  min_points = 100,
  patience = 2,
  clean_coord = FALSE,
  time_to_sleep = 0.3,
  verbose = TRUE,
  fetch_page = NULL,
  key_fun = NULL,
  country = NULL,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL
)
```

## Arguments

- taxnames:

  (character) Query names. Ignored when `gbif_taxa` is supplied.

- gbif_taxa:

  (tibble or `NULL`) Resolved GBIF taxa with columns `usageKey` and
  `verbatim_name` (as returned by
  [`rgbif::name_backbone_checklist()`](https://docs.ropensci.org/rgbif/reference/name_backbone_checklist.html)).
  When `NULL`, `taxnames` are resolved through the GBIF backbone
  (network).

- n_occur:

  (numeric) Hard cap on the number of occurrences fetched per taxon.

- batch_size:

  (numeric) Page size of each `fetch_page` call.

- min_points:

  (numeric) Minimum number of points fetched per taxon before the
  saturation rule may fire.

- patience:

  (numeric) Consecutive batches without a new ecoregion tolerated before
  stopping.

- clean_coord:

  (logical) If `TRUE`, run
  [`CoordinateCleaner::clean_coordinates()`](https://ropensci.github.io/CoordinateCleaner/reference/clean_coordinates.html)
  on the result.

- time_to_sleep:

  (numeric) Courtesy delay between GBIF calls (used by the default
  `fetch_page`).

- verbose:

  (logical) Progress messages.

- fetch_page:

  (function or `NULL`) `function(taxon_key, limit, start)` returning one
  page of occurrences. Defaults to
  [`gbif_occ_search_page()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_occ_search_page.md).

- key_fun:

  (function or `NULL`) `function(batch)` returning the grouping keys
  (ecoregion names) of one batch of points. Defaults to a WWF/TNC lookup
  through
  [`points_to_ecoregions()`](https://adrientaudiere.github.io/taxinfo/reference/points_to_ecoregions.md).

- country:

  (character or `NULL`) ISO 3166-1 alpha-2 country codes used as a
  server-side filter by the default `fetch_page`.

- gbif_higherrank:

  (logical, default `FALSE`) What to do with a name that GBIF does not
  know and only matches at a higher rank (e.g. the genus of an unknown
  species, `matchType` `"HIGHERRANK"`). If `FALSE` (recommended), the
  name is left out and gets `NA`. If `TRUE`, the name is kept and gets
  the values of the higher-rank taxon, e.g. the occurrences of the whole
  genus. GBIF also falls back to a higher rank for a name shared by
  homonyms (same name, different authors): whatever the value of
  `gbif_higherrank`, such a name gets its homonym if exactly one of them
  is accepted and the others are synonyms (e.g. *Tremella mesenterica*
  (Schaeff.) Pers., where *Tremella mesenterica* Retz. is a synonym of
  *Auricularia* species).

- gbif_kingdom:

  (character of length 1, default `NULL`) Kingdom sent to GBIF with
  every name (e.g. `"Fungi"`), to match a name shared by taxa of several
  kingdoms (e.g. *Clavulina rugosa* matches nothing without
  `gbif_kingdom = "Fungi"`). If `NULL`, names are matched without
  kingdom.

## Value

A tibble of occurrences with `taxon_name` and `usageKey`, with
`attr(, "missing_taxa")` (query names without any occurrence) and
`attr(, "saturation")` (one row per fetched taxon: `taxon_name`,
`n_points`, `n_ecoregions`, `n_batches`, `status` in
`c("saturated", "exhausted", "cap")`).

## Author

Adrien Taudiere
