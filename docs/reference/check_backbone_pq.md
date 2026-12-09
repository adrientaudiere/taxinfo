# Check that taxa were verified against the backbone queried downstream

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

[`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
records, for each taxon, the Global Names Architecture (GNA) data source
of its best match, in columns named after the column they document:
`currentCanonicalSimple_dataSourceId` and
`currentCanonicalSimple_dataSourceTitleShort` (prefixed like the other
columns when `col_prefix` is used, e.g.
`taxref_currentCanonicalSimple_dataSourceId`). This function compares
these data sources with the backbone queried by a downstream function
and emits an informative message when they differ. Mixing two sources of
taxonomic truth (e.g. names verified against TAXREF then queried in the
GBIF backbone) silently lowers match rates, because each backbone has
its own synonymy and spelling.

By default the expected backbone is the GBIF checklist used by the GBIF
functions of taxinfo (see the `taxinfo.gbif_checklist` option in
[`gbif_key_to_col()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_key_to_col.md)):
the GBIF backbone (GNA data source `11`) or the Catalogue of Life
Extended Release (GNA data source `13`, Catalogue of Life XR; names
verified against the base Catalogue of Life, GNA data source `1`, are
also accepted). The GBIF functions
([`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
[`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
[`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
[`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md),
[`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
[`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md))
call this check automatically when a phyloseq object is provided. So do
[`tax_retroblast_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_retroblast_pq.md)
(expected data source: NCBI, `4`),
[`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md)
and
[`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md)
with `source = "wikitaxa"` (expected data source: Wikidata, `207`). See
[`vignette("data-sources")`](https://adrientaudiere.github.io/taxinfo/articles/data-sources.md)
for the data source matching each function.

## Usage

``` r
check_backbone_pq(
  physeq,
  expected_source = NULL,
  checklist = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  source_col = NULL,
  verbose = TRUE
)
```

## Arguments

- physeq:

  (phyloseq, required) A phyloseq object, typically the output of
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md).

- expected_source:

  (integer vector, default `NULL`) GNA data source id(s) of the backbone
  queried downstream (e.g. `11` for the GBIF backbone, `4` for NCBI,
  `210` for TaxRef). If `NULL`, it is derived from `checklist`.

- checklist:

  (character, default `NULL`) GBIF checklist spec used when
  `expected_source` is `NULL`: `"backbone"`, `"colxr"` or `NULL` (use
  the `taxinfo.gbif_checklist` option). A custom checklist UUID cannot
  be mapped to a GNA data source, so the check is skipped.

- taxonomic_rank:

  (character, default `"currentCanonicalSimple"`) The `tax_table`
  column(s) used as taxonomic names by the downstream function. The data
  source column is `<taxonomic_rank>_dataSourceId`. For the other
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  output columns (e.g. `"genusEpithet"` or
  `"taxref_genusSpeciesEpithet"`), the source column of the
  `currentCanonicalSimple` column with the same prefix is used. When no
  source column applies (e.g. `c("Genus", "Species")`), nothing is
  checked.

- source_col:

  (character, default `NULL`) Name of the data source column, to bypass
  the lookup from `taxonomic_rank`.

- verbose:

  (logical, default `TRUE`) If `TRUE`, prompt the messages.

## Value

Invisibly, a tibble with one row per data source: `dataSourceId`,
`dataSourceTitleShort`, `n_taxa` and `expected` (logical, `NA` for
unmatched taxa), or `NULL` when no data source column is found.

## See also

[`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md),
[`gbif_key_to_col()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_key_to_col.md)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
data_fungi_mini_taxref <- gna_verifier_pq(data_fungi_mini, data_sources = 210)
# Names verified against TAXREF but queried in the GBIF backbone
check_backbone_pq(data_fungi_mini_taxref, checklist = "backbone")

# Expected backbone given explicitly
check_backbone_pq(data_fungi_mini_taxref, expected_source = 210)

# Two verifications kept side by side, each with its own data source
data_fungi_mini_2 <- data_fungi_mini_taxref |>
  gna_verifier_pq(data_sources = 11, col_prefix = "gbif_")
check_backbone_pq(
  data_fungi_mini_2,
  checklist = "backbone",
  taxonomic_rank = "gbif_currentCanonicalSimple"
)
} # }
```
