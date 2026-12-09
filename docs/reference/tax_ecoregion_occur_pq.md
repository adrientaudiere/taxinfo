# Count GBIF occurrences per ecoregion for the taxa of a phyloseq object

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

Phyloseq wrapper around
[`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md).
Extracts taxon names from `physeq` using the column(s) named in
`taxonomic_rank` (default `"currentCanonicalSimple"`, the output of
[`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md);
use `"genusSpeciesEpithet"` to match the column produced by
`gna_verifier_pq(..., genus_species_canonical_col = TRUE)`), then
queries GBIF and maps occurrences to WWF/TNC terrestrial ecoregions.

## Usage

``` r
tax_ecoregion_occur_pq(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  add_to_phyloseq = NULL,
  col_prefix = NULL,
  overwrite = FALSE,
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
  method = "search",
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

- add_to_phyloseq:

  (logical, default `TRUE` when `physeq` is provided, `FALSE`
  otherwise). If `TRUE`, add three columns (`<col_prefix>top`,
  `<col_prefix>n`, `<col_prefix>list`) to `physeq@tax_table` and return
  the updated phyloseq object. If `FALSE`, return the long tibble from
  [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md).

- col_prefix:

  (character, default `NULL`). Prefix for the new tax_table columns.
  Defaults to `"ecoregion_"` if `NULL` (yielding `ecoregion_top` /
  `ecoregion_n` / `ecoregion_list`). The prefix replaces `"ecoregion_"`:
  `col_prefix = "x_"` yields `x_top` / `x_n` / `x_list`.

- overwrite:

  (logical, default `FALSE`) What to do when a new column already exists
  in the `tax_table`, for instance when the function is run a second
  time on its own result. If `FALSE`, the function stops; if `TRUE`, the
  existing columns are replaced. A `col_prefix` adds the new columns
  under other names instead.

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
  and for `tax_ecoregion_occur_pq()` with `add_to_phyloseq = FALSE`, and
  `attr(result$taxon_ecoregions, "saturation")` for
  [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md).
  It is not returned when `tax_ecoregion_occur_pq()` outputs a phyloseq
  object (`add_to_phyloseq = TRUE`).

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

Either a phyloseq object with three new tax_table columns (if
`add_to_phyloseq = TRUE`) or the long tibble produced by
[`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md)
(otherwise). In the latter case, `attr(result, "tax_summary")` holds the
one-row-per-taxon summary used to build the phyloseq columns, and
`attr(result, "saturation")` the per-taxon fetch summary when
`saturation = TRUE` (see
[`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md);
not available on the phyloseq output).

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
[`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md),
[`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
data_fungi_mini_clean <- gna_verifier_pq(data_fungi_mini)
tax_ecoregion_occur_pq(
  data_fungi_mini_clean,
  taxonomic_rank = "genusSpeciesEpithet",
  n_occur = 100
)
} # }
```
