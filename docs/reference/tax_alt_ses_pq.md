# Standardized effect size of sample altitude against GBIF altitudes

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

For each taxon, compare the altitude of the samples where it is present
with the altitudes of its GBIF occurrences, using a standardized effect
size (SES, a z-score):

`SES = (sample_alt_mean - gbif_alt_mean) / gbif_alt_sd`

where `sample_alt_mean` is the mean altitude of the samples in which the
taxon is present (presence/absence, not weighted by abundance) and
`gbif_alt_mean` / `gbif_alt_sd` are the mean and standard deviation of
the altitudes of its GBIF occurrences. A positive SES means that the
taxon was found higher than usual according to GBIF, a negative SES
lower than usual.

## Usage

``` r
tax_alt_ses_pq(
  physeq,
  sample_alt_col,
  occ_alt,
  taxonomic_rank = "currentCanonicalSimple",
  taxa_col = "canonicalName",
  elevation_col = "elevation"
)
```

## Arguments

- physeq:

  (phyloseq, required) A phyloseq object with a `sam_data` slot.

- sample_alt_col:

  (character, required) Name of the numeric column of the `sam_data`
  slot giving the altitude of each sample (in meters).

- occ_alt:

  (data.frame, required) GBIF altitudes of the taxa, either:

  - a long table with one row per occurrence (as returned by
    [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md)
    with `return_raw = TRUE`), with columns `taxa_col` and
    `elevation_col`;

  - or a per-taxon summary (as returned by
    [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md)
    with `add_to_phyloseq = FALSE`), with columns `taxa_col`,
    `altitude_mean`, `altitude_sd` and `altitude_n_records`.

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

## Value

A tibble with one row per taxonomic name of `physeq`, sorted by
decreasing SES: `taxa_name`, `n_samples` (number of samples with an
altitude where the taxon is present), `sample_alt_mean`,
`gbif_alt_mean`, `gbif_alt_sd`, `gbif_n_records` and `ses` (`NA` when
the taxon has no GBIF altitude, is absent from all samples, or when
`gbif_alt_sd` is `NA` or zero).

## See also

[`plot_tax_alt_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_alt_pq.md),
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

# data_fungi_mini has no altitude: add a fictive one
sample_data(data_fungi_mini_cleanNames)$altitude <-
  runif(nsamples(data_fungi_mini_cleanNames), 0, 1500)
tax_alt_ses_pq(data_fungi_mini_cleanNames, "altitude", occ_alt)
} # }
```
