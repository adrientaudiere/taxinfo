# Add FunEndo endophytic-fungi information to a phyloseq object

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

Augments the `tax_table` slot of a phyloseq object (or a vector of
taxonomic names) with summary information from the FunEndo global fungal
endophyte repository (Moghaddam 2026,
<https://doi.org/10.65390/fdiv.2026.136016>). FunEndo is a *long* table:
one row per (reference, accession) endophyte record, so a taxon usually
matches many rows. This function aggregates the matching records into
per-taxon summary columns: record/reference/accession counts and the
distinct values (collapsed to a single string) of the organ colonised,
study type, reference type, country and host genus.

Matching is done species-first with a genus fallback (as in
[`tax_metatraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_metatraits_pq.md)):
a taxonomic name containing an epithet is matched against the FunEndo
`Species` column (binomials of the form `"Genus epithet"`), and names
without a species match (or genus-only names) fall back to all the
FunEndo records of their genus. The column `match_level` records where
the aggregation happened (`"species"`, `"genus"` or `NA` for no match).

## Usage

``` r
tax_funendo_pq(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  file_name = NULL,
  match_level = c("species", "genus"),
  max_levels = 30,
  collapse = " | ",
  col_prefix = "fe_",
  overwrite = FALSE,
  add_to_phyloseq = NULL,
  verbose = TRUE,
  discard_genus_alone = identical(taxonomic_rank, "currentCanonicalSimple"),
  discard_NA = TRUE
)
```

## Arguments

- physeq:

  (optional) A phyloseq object. Either `physeq` or `taxnames` must be
  provided, but not both.

- taxnames:

  (optional) A character vector of taxonomic names.

- taxonomic_rank:

  (Character, default `"currentCanonicalSimple"`) The column(s) of the
  `tax_table` slot of the phyloseq object used to build the query names.
  See
  [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md).

- file_name:

  (Character, default `NULL`) Path to a CSV file following the FunEndo
  column schema. If `NULL`, the FunEndo v0.1 repository bundled with
  taxinfo (`funendo_v0.1.csv.gz`) is used. The smaller
  `funendo_mini.csv` file bundled with the package is handy for examples
  and quick tests.

- match_level:

  (Character vector, default `c("species", "genus")`). Matching levels
  allowed. Their order does not matter: a species match always wins over
  the genus fallback. Use `"species"` alone to forbid genus-level
  aggregation.

- max_levels:

  (Integer, default `30`) Maximum number of distinct values kept in each
  collapsed column (e.g. `countries`). When truncated, the string ends
  with `"(+N more)"`.

- collapse:

  (Character, default `" | "`) Separator used to collapse the distinct
  values of a multi-valued field into one string.

- col_prefix:

  (Character, default `"fe_"`) Prefix added to every new column of the
  `tax_table`.

- overwrite:

  (logical, default `FALSE`) What to do when a new column already exists
  in the `tax_table`, for instance when the function is run a second
  time on its own result. If `FALSE`, the function stops; if `TRUE`, the
  existing columns are replaced. A `col_prefix` adds the new columns
  under other names instead.

- add_to_phyloseq:

  (Logical, default `TRUE` when `physeq` is provided, `FALSE` when
  `taxnames` is provided) If `TRUE`, return a new phyloseq object with
  new columns in the `tax_table` slot. If `FALSE`, return a tibble of
  the augmented `tax_table` (physeq input) or of the per-name summary
  (taxnames input).

- verbose:

  (Logical, default `TRUE`) If `TRUE`, prompt some messages.

- discard_genus_alone:

  (Logical, default `TRUE` when
  `taxonomic_rank == "currentCanonicalSimple"`) Passed to
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md).

- discard_NA:

  (Logical, default `TRUE`) Passed to
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md).

## Value

Either an updated phyloseq object (when `add_to_phyloseq = TRUE`) or a
tibble. The added columns are `fe_match_level`, `fe_n_records`,
`fe_n_references`, `fe_n_accessions`, `fe_organs`, `fe_study_types`,
`fe_ref_types`, `fe_countries` and `fe_host_genera`. As everywhere in
the `tax_*_pq` family, all summary columns are character (they live in a
`tax_table` matrix); use
[`as.numeric()`](https://rdrr.io/r/base/numeric.html) on the count
columns as needed.

## Details

The genus-level aggregation pools **all** the FunEndo records of the
genus (species-level records included), so `fe_n_records` at genus level
counts every endophyte record attributed to the genus. Records are
de-duplicated (exact duplicates removed) before aggregation.
`fe_n_references` counts distinct references: records are grouped by
their DOI when the `DOI` field contains one (normalised, so
`https://doi.org/10.x/y` and `http://dx.doi.org/10.x/y` are the same
reference), and by their `Reference` text otherwise (e.g. the many
`"Unpublished"` GenBank submissions, each counted once per distinct
title). As in the rest of the `tax_*_pq` family, query names are matched
verbatim (after `"_"` to `" "` normalisation): run
[`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
first to obtain `currentCanonicalSimple` names.

The bundled `funendo_v0.1.csv.gz` (converted from `FunEndo_V.0.1.xlsx`)
and its `funendo_mini.csv` subset are redistributed with the permission
of the FunEndo authors (M. S. H. Moghaddam and L. Tedersoo, September
2026). Please cite Moghaddam (2026) when using FunEndo data.

## References

Moghaddam, M. S. H. (2026). FunEndo: A Comprehensive Global-Scale Fungal
Endophyte Repository. *Fungal Diversity*.
[doi:10.65390/fdiv.2026.136016](https://doi.org/10.65390/fdiv.2026.136016)

## See also

[`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md),
[`tax_metatraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_metatraits_pq.md),
[`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md)

## Author

Adrien Taudiere

## Examples

``` r
# \donttest{
data(data_fungi_mini)

# The bundled mini version keeps the example fast and fully offline
fe_mini <- tax_funendo_pq(data_fungi_mini,
  taxonomic_rank = "Genus_species",
  file_name = system.file("extdata", "funendo_mini.csv",
    package = "taxinfo"
  ),
  add_to_phyloseq = FALSE,
  verbose = FALSE
)
head(fe_mini[, c("taxa_name", "fe_match_level", "fe_n_records", "fe_organs")])
#> # A tibble: 6 × 4
#>   taxa_name            fe_match_level fe_n_records fe_organs                  
#>   <chr>                <chr>          <chr>        <chr>                      
#> 1 NA_NA                NA             NA           NA                         
#> 2 Stereum_ostrea       genus          11           Leaf | Root | Branch (Twig)
#> 3 Xylodon_raduloides   genus          1            Leaf                       
#> 4 Stereum_ostrea       genus          11           Leaf | Root | Branch (Twig)
#> 5 Ossicaulis_lachnopus NA             NA           NA                         
#> 6 Stereum_hirsutum     species        4            Root | Branch (Twig) | Leaf
# }

if (FALSE) { # \dontrun{
# Full FunEndo repository (~104 000 endophyte records)
data(data_fungi_mini)
res <- tax_funendo_pq(data_fungi_mini,
  taxonomic_rank = "Genus_species",
  add_to_phyloseq = TRUE
)
table(res@tax_table[, "fe_match_level"], useNA = "ifany")
table(res@tax_table[, "fe_organs"], useNA = "ifany")
} # }
```
