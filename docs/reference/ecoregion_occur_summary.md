# Count occurrences per (taxon, ecoregion)

Count occurrences per (taxon, ecoregion)

## Usage

``` r
ecoregion_occur_summary(occ, taxnames, min_nb_occur = 0, min_proportion = 0)
```

## Arguments

- occ:

  A tibble of occurrences with `taxon_name`, `decimalLongitude` and
  `decimalLatitude`, and the optional attributes `"missing_taxa"` and
  `"saturation"`.

- taxnames:

  (character vector) Scientific names of the taxa to query.

- min_nb_occur:

  (numeric, default `0`). Keep only (taxon, ecoregion) pairs with at
  least this many occurrences.

- min_proportion:

  (numeric, default `0`). Keep only (taxon, ecoregion) pairs whose share
  of the taxon's total occurrences is `>= min_proportion` (a number in
  `[0, 1]`). Combined with `min_nb_occur` via AND.

## Value

The long tibble documented in
[`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md).

## Author

Adrien Taudiere
