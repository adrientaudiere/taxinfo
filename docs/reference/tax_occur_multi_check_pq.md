# Check for taxa occurrences within a radius around multiple samples using GBIF data

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

This function performs a species range check for taxa contained in a
phyloseq object, for multiple samples based on their geographic
coordinates (longitude and latitude).

## Usage

``` r
tax_occur_multi_check_pq(
  physeq = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  min_occur = 0,
  verbose = TRUE,
  lon_column = NULL,
  longitudes = NULL,
  lat_column = NULL,
  latitudes = NULL,
  radius_km = 50,
  n_occur = 1000,
  method = c("download", "search"),
  circle_form = TRUE,
  clean_coord = TRUE,
  clean_coord_verbose = FALSE,
  discard_genus_alone = identical(taxonomic_rank, "currentCanonicalSimple"),
  discard_NA = TRUE,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL,
  ...
)
```

## Arguments

- physeq:

  (required) A phyloseq object.

- taxonomic_rank:

  The taxonomic rank to use for the check, as a single column of the
  `tax_table`. Default is "currentCanonicalSimple" which corresponds to
  the cleaned scientific names in the phyloseq object if
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  was used with default parameter.

- min_occur:

  A taxon is kept in a sample when it has more than `min_occur`
  occurrences in the radius (default: 0, i.e. at least one occurrence).

- verbose:

  (Logical, default: TRUE). Whether to print progress messages.

- lon_column:

  Column name in sample_data containing longitudes.

- longitudes:

  Vector of longitudes corresponding to samples in the phyloseq object.
  If provided, it overrides lon_column.

- lat_column:

  Column name in sample_data containing latitudes.

- latitudes:

  Vector of latitudes corresponding to samples in the phyloseq object.
  If provided, it overrides lat_column.

- radius_km:

  Numeric. Search radius in kilometers (default: 50). See
  ?[`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md).

- n_occur:

  Numeric (default: 1000). Maximum number of occurrences to retrieve
  from GBIF for each taxon.

- method:

  (character, default `"download"`). How occurrences are fetched.
  `"download"` issues a **single**
  [`rgbif::occ_download()`](https://docs.ropensci.org/rgbif/reference/occ_download.html)
  covering all taxa over the bounding box of every GPS point (**requires
  GBIF credentials**); `"search"` uses a per-taxon
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  loop. See
  [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md).

- circle_form:

  (Logical, default: TRUE). Whether to use a circular search area. If
  FALSE, a square bounding box is used.

- clean_coord:

  (Logical, default: TRUE). Whether to clean coordinates using
  `CoordinateCleaner`.

- clean_coord_verbose:

  (Logical, default: FALSE). Whether to print messages from
  `CoordinateCleaner`.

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

- ...:

  Additional parameters (currently unused; reserved for forward
  compatibility).

## Value

A list of three elements:

- `tax_range_list`: A tibble resulting from the concatenation of result
  of function
  [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md)
  for each GPS position.

- `otu_matrix_occurence`: A matrix of taxa (rows) x samples (columns)
  with the number of occurrences in the radius for each case of the
  matrix.

- `new_physeq`: A new phyloseq object with taxa filtered based on
  min_occur. Be careful, the filtering may be very stringent.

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

[`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md),
[`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
data_fungi_mini_cleanNames <-
  gna_verifier_pq(data_fungi_mini,
    data_sources = 210
  )
res_occur_check <-
  tax_occur_multi_check_pq(subset_samples(data_fungi_mini_cleanNames, Diameter == 52),
    longitudes = c(8.31, 8.31, 8.64, -1.19, 7.03),
    latitudes = c(47.38, 47.38, 45.83, 43.65, 43.93)
  )
} # }
```
