# Check whether GPS points fall in ecoregions occupied by a set of taxa

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

For each name in `taxnames` (or for each taxon of a `physeq` object),
checks whether a set of test GPS points lie within a WWF/TNC terrestrial
ecoregion that is present in the taxon's GBIF range. The test points are
mapped to ecoregions with
[`points_to_ecoregions()`](https://adrientaudiere.github.io/taxinfo/reference/points_to_ecoregions.md);
the GBIF occurrences of the taxa are fetched as set by `method` and
`sampling`.

**Prefer `method = "download"` whenever GBIF credentials are available**
(see
[`check_gbif_credentials()`](https://adrientaudiere.github.io/taxinfo/reference/check_gbif_credentials.md)):
a single download request for all taxa is much lighter for the GBIF
infrastructure than repeated searches, and the answer rests on a random
sample of all the records of each taxon.

## Usage

``` r
tax_check_ecoregion(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  longitudes,
  latitudes,
  n_occur = 1000,
  min_nb_occur = 0,
  min_proportion = 0,
  clean_coord = FALSE,
  verbose = TRUE,
  time_to_sleep = 0.3,
  saturation = FALSE,
  batch_size = 250,
  min_points = 100,
  patience = 2,
  method = c("search", "download", "download_sql"),
  sampling = c("points", "first"),
  country = NULL,
  discard_genus_alone = identical(taxonomic_rank, "currentCanonicalSimple"),
  discard_NA = TRUE,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL
)
```

## Arguments

- physeq:

  (optional) A phyloseq object. Either `physeq` or `taxnames` must be
  provided, but not both.

- taxnames:

  (optional) A character vector of taxonomic names.

- taxonomic_rank:

  (character, default `"currentCanonicalSimple"`). The column(s) of
  `physeq@tax_table` to paste together as taxon names.

- longitudes:

  (numeric vector) Longitudes of the points to test.

- latitudes:

  (numeric vector) Latitudes of the points to test. Must have the same
  length as `longitudes`.

- n_occur:

  (numeric, default `1000`). Maximum number of occurrences to keep per
  taxon. With `method = "search"` this is a server-side limit; with the
  download methods it is applied as a local sample after import (a
  warning is issued when a taxon exceeded `n_occur`).

- min_nb_occur:

  (numeric, default `0`). Keep only (taxon, ecoregion) pairs with at
  least this many occurrences.

- min_proportion:

  (numeric, default `0`). Keep only (taxon, ecoregion) pairs whose share
  of the taxon's total occurrences is `>= min_proportion` (a number in
  `[0, 1]`). Combined with `min_nb_occur` via AND.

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

- saturation:

  (logical, default `FALSE`). If `TRUE` (and `method = "search"`),
  occurrences are fetched in batches of `batch_size` and fetching stops
  as soon as the taxon's ecoregion set has stopped growing for
  `patience` consecutive batches (and at least `min_points` points were
  fetched). This directly minimises the number of GBIF points needed per
  taxon: once the ecoregion set is stable, the remaining GBIF records
  cannot change the profile and are not downloaded. Use
  `saturation = FALSE` to always fetch the full `n_occur` budget.
  Ignored with the download methods (a GBIF download is a single
  one-shot request). The per-taxon fetch summary is the `"saturation"`
  attribute of the long tibble built by
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md):
  `attr(result, "saturation")` for
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md)
  and for
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md)
  with `add_to_phyloseq = FALSE`, and
  `attr(result$taxon_ecoregions, "saturation")` for
  `tax_check_ecoregion()`. It is not returned when
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md)
  outputs a phyloseq object (`add_to_phyloseq = TRUE`).

- batch_size:

  (numeric, default `250`). Page size of each GBIF fetch when
  `saturation = TRUE`.

- min_points:

  (numeric, default `100`). Minimum number of points fetched per taxon
  before the saturation rule is allowed to fire.

- patience:

  (numeric, default `2`). Number of consecutive batches without a new
  ecoregion tolerated before fetching stops.

- method:

  (character, default `"search"`). How GBIF occurrences are fetched,
  passed to
  [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md).
  The default `"search"` needs no credentials, but **prefer `"download"`
  (or `"download_sql"`) whenever GBIF credentials are available**: a
  single download request for all taxa is much lighter for the GBIF
  infrastructure than repeated searches, and `n_occur` is then a random
  sample of all the records. With `"search"`, the `n_occur` records are
  the first ones returned by GBIF, **not a random sample**: they can
  come from a few datasets and countries (e.g. the first 300 records of
  *Amanita muscaria* are from the United States, New Zealand and
  Portugal), so an ecoregion where a widespread taxon does occur can be
  missing from the result.

- sampling:

  (character, default `"points"`). Which occurrences are fetched when
  `method = "search"`; not used with the download methods.

  - `"points"`: one request per taxon and per distinct ecoregion of the
    test points, restricted to the bounding box of that ecoregion.
    `n_occur` is shared equally between these ecoregions. The number of
    requests does not depend on the number of GBIF records of the taxon,
    and `taxon_ecoregions` only describes the occurrences fetched around
    the ecoregions of the points, not the whole range of the taxon. A
    bounding box is larger than its ecoregion: when a request reaches
    its limit without any record inside the ecoregion, the absence is
    not certain and a warning says so.

  - `"first"`: the first `n_occur` records returned by GBIF for the
    taxon, wherever they are (see
    [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md)).
    Not a random sample: an ecoregion where a widespread taxon does
    occur can be missing.

- country:

  (character vector, default `NULL`). Optional ISO 3166-1 alpha-2
  country codes (e.g. `"FR"` or `c("FR", "CH")`) used as a server-side
  filter by the three methods.

- discard_genus_alone:

  (logical, default `TRUE` when
  `taxonomic_rank == "currentCanonicalSimple"`). Passed to
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md).

- discard_NA:

  (logical, default `TRUE`). Passed to
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md).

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

A list with four elements:

- `taxon_ecoregions`: the long tibble produced by
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md).
  When `saturation = TRUE` (which needs `sampling = "first"`),
  `attr(result$taxon_ecoregions, "saturation")` holds the per-taxon
  fetch summary.

- `points_ecoregion`: the tibble produced by
  [`points_to_ecoregions()`](https://adrientaudiere.github.io/taxinfo/reference/points_to_ecoregions.md).

- `is_in_ecoregion`: a logical matrix with rownames = taxon names and
  colnames = `"point_<i>"`, shape `n_taxa x n_points`. `TRUE` means the
  ecoregion of the point is among the taxon's ecoregions that pass
  `min_nb_occur` / `min_proportion`.

- `ecoregion`: a named list (one named integer vector per taxon) kept
  for backward compatibility with earlier versions; prefer
  `taxon_ecoregions`.

## Details

The previous positional signature
`tax_check_ecoregion(taxa_name, lon, lat)` is no longer supported: the
first argument is now `physeq`. Use
`tax_check_ecoregion(taxnames = "Sp.", longitudes = lon, latitudes = lat)`
for single-species calls.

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
[`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md),
[`points_to_ecoregions()`](https://adrientaudiere.github.io/taxinfo/reference/points_to_ecoregions.md),
[`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
requireNamespace("rgbif")
res <- tax_check_ecoregion(
  taxnames = "Xylobolus subpileatus",
  longitudes = c(2.3522, 4.2),
  latitudes  = c(48.8566, 33),
  n_occur = 200
)
res$is_in_ecoregion
} # }
```
