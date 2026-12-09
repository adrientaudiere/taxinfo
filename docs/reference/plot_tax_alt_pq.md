# Violin plot of GBIF altitudes with the altitude of the samples

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

For each taxon, draw the distribution of the altitudes of its GBIF
occurrences as a violin, and the altitude of each sample in which the
taxon is present as a horizontal line. The standardized effect size
(SES) computed by
[`tax_alt_ses_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_alt_ses_pq.md)
is written to the right of the highest altitude of each taxon, and taxa
are ordered by SES.

## Usage

``` r
plot_tax_alt_pq(
  physeq,
  sample_alt_col,
  occ_alt,
  taxonomic_rank = "currentCanonicalSimple",
  taxa_col = "canonicalName",
  elevation_col = "elevation",
  min_records = 10,
  order_by_ses = TRUE,
  show_ses = TRUE,
  sample_color = "#C0392B",
  points_jitter = TRUE
)
```

## Arguments

- physeq:

  (phyloseq, required) A phyloseq object with a `sam_data` slot.

- sample_alt_col:

  (character, required) Name of the numeric column of the `sam_data`
  slot giving the altitude of each sample (in meters).

- occ_alt:

  (data.frame, required) GBIF altitudes of the taxa, with one row per
  occurrence (as returned by
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md)
  with `return_raw = TRUE`), with columns `taxa_col` and
  `elevation_col`.

- taxonomic_rank:

  (character, default `"currentCanonicalSimple"`) The column(s) of the
  `tax_table` giving the taxonomic names, matched against the `taxa_col`
  column of `occ_alt`. Can be a vector of two columns (e.g.
  `c("Genus", "Species")`).

- taxa_col:

  (character, default `"canonicalName"`) Name of the column of `occ_alt`
  with the taxonomic names.

- elevation_col:

  (character, default `"elevation"`) Name of the column of `occ_alt`
  with the occurrence altitudes (long format only).

- min_records:

  (integer, default `10`) Minimum number of GBIF altitudes for a taxon
  to be plotted.

- order_by_ses:

  (logical, default `TRUE`) If TRUE, taxa are ordered by increasing SES,
  else alphabetically.

- show_ses:

  (logical, default `TRUE`) If TRUE, the SES is written to the right of
  the highest altitude of each taxon (GBIF occurrences and samples).

- sample_color:

  (character, default `"#C0392B"`) Color of the lines depicting the
  altitude of the samples.

- points_jitter:

  (logical, default `TRUE`) If TRUE, the altitude of each GBIF
  occurrence is plotted as a jittered point behind the violin.

## Value

A ggplot2 object.

## See also

[`tax_alt_ses_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_alt_ses_pq.md),
[`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini,
  data_sources = 11
)
# Requires GBIF credentials (see ?tax_gbif_alt)
occ_alt <- tax_gbif_alt(data_fungi_mini_cleanNames, return_raw = TRUE)

# data_fungi_mini has no altitude: add a fictive one value
sample_data(data_fungi_mini_cleanNames)$altitude <- 150


plot_tax_alt_pq(data_fungi_mini_cleanNames, "altitude", occ_alt)
} # }
```
