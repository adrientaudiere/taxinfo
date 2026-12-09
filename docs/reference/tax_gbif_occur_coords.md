# Get GBIF occurrence coordinates for a vector of taxa

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

Retrieves georeferenced GBIF occurrences for each name in `taxnames` and
returns them as a long tibble. Taxa are resolved to GBIF usage keys once
via
[`rgbif::name_backbone_checklist()`](https://docs.ropensci.org/rgbif/reference/name_backbone_checklist.html)
(keeping the `"EXACT"` matches, and the `"HIGHERRANK"` ones with
`gbif_higherrank = TRUE`), then occurrences are fetched with one of
three methods (see `method`). Rows with missing coordinates are dropped.

## Usage

``` r
tax_gbif_occur_coords(
  taxnames,
  n_occur = 1000,
  method = c("download", "download_sql", "search"),
  country = NULL,
  year_gte = NULL,
  year_lte = NULL,
  geometry = NULL,
  clean_coord = FALSE,
  verbose = TRUE,
  time_to_sleep = 0.3,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL
)
```

## Arguments

- taxnames:

  (character vector) Scientific names of the taxa to query.

- n_occur:

  (numeric, default `1000`). Maximum number of occurrences to keep per
  taxon. With `method = "search"` this is a server-side limit; with the
  download methods it is applied as a local sample after import (a
  warning is issued when a taxon exceeded `n_occur`).

- method:

  (character, default `"download"`). How occurrences are fetched.
  **Prefer `"download"` whenever GBIF credentials are available**: a
  single asynchronous request for all taxa is much lighter for the GBIF
  infrastructure than repeated
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  calls, it is not capped, it mints a citable DOI and `n_occur` is then
  a random sample of all the records. Keep `"search"` for quick looks at
  a few taxa.

  - `"download"`: a single
    [`rgbif::occ_download()`](https://docs.ropensci.org/rgbif/reference/occ_download.html)
    request for all taxa at once (no 100,000-record cap, mints a citable
    DOI). **Requires GBIF credentials** (see
    [`check_gbif_credentials()`](https://adrientaudiere.github.io/taxinfo/reference/check_gbif_credentials.md)).

  - `"download_sql"`:
    [`rgbif::occ_download_sql()`](https://docs.ropensci.org/rgbif/reference/occ_download_sql.html)
    with server-side column selection and `WHERE` filtering (gated
    preview, must be enabled for your account). **Requires GBIF
    credentials.** Because GBIF SQL `taxonkey` is not hierarchical, this
    method matches `taxonkey`/`specieskey` directly and may under-return
    records for names matched at a higher rank (`HIGHERRANK`); use
    `"download"` if you need full hierarchical coverage.

  - `"search"`: the legacy per-taxon
    [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
    loop (fast, capped at 100,000 records, no credentials). The
    `n_occur` records are the first ones returned by GBIF, **not a
    random sample**.

- country:

  (character vector, default `NULL`). Optional ISO 3166-1 alpha-2
  country codes (e.g. `"FR"` or `c("FR", "CH")`) used as a server-side
  filter by the three methods.

- year_gte, year_lte:

  (numeric, default `NULL`). Optional inclusive year bounds used as
  server-side filters for the download methods.

- geometry:

  (character, default `NULL`). Optional WKT polygon used as a
  server-side spatial filter for `method = "download"` (via
  [`rgbif::pred_within()`](https://docs.ropensci.org/rgbif/reference/download_predicate_dsl.html)).
  Not supported with `method = "download_sql"`.

- clean_coord:

  (logical, default `FALSE`). If `TRUE`, run
  [`CoordinateCleaner::clean_coordinates()`](https://ropensci.github.io/CoordinateCleaner/reference/clean_coordinates.html)
  on the result (requires the `CoordinateCleaner` package).

- verbose:

  (logical, default `TRUE`). If `TRUE`, print progress messages.

- time_to_sleep:

  (numeric, default `0.3`). Seconds to pause between
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  calls to avoid GBIF rate-limiting. Only used when `method = "search"`.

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

A tibble with columns `taxon_name`, `usageKey`, `decimalLongitude`,
`decimalLatitude`, `countryCode`, `year`, `gbifID`. Taxa with zero valid
occurrences are listed in `attr(result, "missing_taxa")`.

## Coordinate cleaning

With `clean_coord = TRUE`, the occurrences are converted to a plain data
frame before they are passed to
[`CoordinateCleaner::clean_coordinates()`](https://ropensci.github.io/CoordinateCleaner/reference/clean_coordinates.html).
Given a tibble that holds several species, the outlier test of
CoordinateCleaner (seen in version 3.0.1) numbers the rows within each
species, then removes the flagged row numbers from the whole table. The
outliers of one species are thus removed from another one: the result
depends on the order of the rows, and a taxon with few records can lose
all of them when it is queried along with a taxon with many records.
Results obtained with `clean_coord = TRUE` and an earlier version of
taxinfo may be affected, e.g. a number of occurrences that decreases
when the search radius increases.

## See also

[`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md),
[`rgbif::occ_download()`](https://docs.ropensci.org/rgbif/reference/occ_download.html),
[`rgbif::occ_download_sql()`](https://docs.ropensci.org/rgbif/reference/occ_download_sql.html),
[`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
# Default: GBIF Download API (requires GBIF_USER, GBIF_PWD, GBIF_EMAIL)
tax_gbif_occur_coords(
  c("Xylobolus subpileatus", "Amanita muscaria"),
  n_occur = 200
)

# Narrow the download server-side to reduce transfer
tax_gbif_occur_coords(
  c("Amanita muscaria"),
  country = "FR",
  year_gte = 2000
)

# Legacy fast path (no credentials, capped at 100,000 records)
tax_gbif_occur_coords(
  c("Xylobolus subpileatus"),
  method = "search",
  n_occur = 200
)
} # }
```
