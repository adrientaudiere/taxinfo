# Get biotic interactions for taxa present in a phyloseq object using rglobi

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

A wrapper of
[`rglobi::get_interactions_by_taxa()`](https://docs.ropensci.org/rglobi/reference/get_interactions_by_taxa.html)
function to get biotic interactions for each taxa of a phyloseq object

## Usage

``` r
tax_globi_pq(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  discard_synonym = TRUE,
  add_to_phyloseq = NULL,
  col_prefix = NULL,
  overwrite = FALSE,
  interaction_types = NULL,
  valid_taxo_target_taxon = TRUE,
  add_target_canonical = TRUE,
  data_sources = 1,
  verbose = FALSE,
  strict_interaction_types = TRUE,
  max_interactions = 1000,
  batch_size_gna_verifier = 50,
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

  (Character, default "currentCanonicalSimple") The column(s) present in
  the @tax_table slot of the phyloseq object. Can be a vector of two
  columns (e.g. c("Genus", "Species")).

- discard_synonym:

  (logical, default TRUE) If TRUE, discard interactions where the
  source_taxon_name is a synonym of the taxon name used to query

- add_to_phyloseq:

  (logical, default TRUE when physeq is provided, FALSE when taxnames is
  provided) If TRUE, return a new phyloseq object with new columns in
  the tax_table slot. If FALSE, return a tibble with the interactions
  found for each taxon. Automatically set to TRUE when a phyloseq object
  is provided and FALSE when taxnames is provided. Cannot be TRUE if
  `taxnames` is provided.

- col_prefix:

  A character string to be added as a prefix to the new columns names
  added to the tax_table slot of the phyloseq object (default: NULL).

- overwrite:

  (logical, default `FALSE`) What to do when a new column already exists
  in the `tax_table`, for instance when the function is run a second
  time on its own result. If `FALSE`, the function stops; if `TRUE`, the
  existing columns are replaced. A `col_prefix` adds the new columns
  under other names instead.

- interaction_types:

  A character vector of interaction types to query. See
  [`rglobi::get_interaction_types()`](https://docs.ropensci.org/rglobi/reference/get_interaction_types.html).
  If NULL (default), all interaction types are queried.

- valid_taxo_target_taxon:

  (logical, default TRUE) If TRUE, verify the scientific names of the
  target_taxon_name using
  [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)
  function and keep only valid names.

- add_target_canonical:

  (logical, default TRUE) Only used if `valid_taxo_target_taxon` is
  TRUE. If TRUE, the interaction columns hold the current accepted name
  (resolve the synonymie) of the target taxa, given by
  [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html).
  If FALSE, they hold the verified names as GloBI returns them.

- data_sources:

  (integer, default `1`, Catalogue of Life) GNA data source used to
  verify the target taxon names. Use a single data source: several ids
  mix several taxonomic backbones (see
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  and
  [`vignette("data-sources")`](https://adrientaudiere.github.io/taxinfo/articles/data-sources.md)).

- verbose:

  (logical, default FALSE) If TRUE, prompt some messages.

- strict_interaction_types:

  (logical, default TRUE) If TRUE, keep only interactions exactly
  matching the interaction_types provided. If FALSE, keep all
  interactions returned by rglobi for the queried taxon. For example,
  rglobi for interaction_types = "hasHost" will also return interactions
  with interaction_type = "pathogenOf" and "parasiteOf" if
  strict_interaction_types is set to FALSE.

- max_interactions:

  (numeric, default 1000) The maximum number of interactions to query
  for each taxon.

- batch_size_gna_verifier:

  (numeric, default 50) The number of names to verify at once with'
  [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)
  function. Its a hack because gna_verifier seems to fail when too many
  names are sent at once including strange ones such as what is obtain
  with rglobi. Only used if `valid_taxo_target_taxon` is set to TRUE.

- discard_genus_alone:

  (logical, default `TRUE` when
  `taxonomic_rank == "currentCanonicalSimple"`). Passed to
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md).

- discard_NA:

  (logical, default `TRUE`). Passed to
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md).

## Value

Either a tibble (if add_to_phyloseq = FALSE) or a new phyloseq object,
if add_to_phyloseq = TRUE, with new column(s) in the tax_table. When no
interaction is found for any taxon, `NULL` (if add_to_phyloseq = FALSE)
or the unchanged phyloseq object.

## Details

This function is mainly a wrapper of the work of others. Please cite
`rglobi` and `taxize` packages.

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini,
  data_sources = 210
)

data_fungi_mini_cleanNames <- tax_globi_pq(data_fungi_mini_cleanNames,
  interaction_types = c("hasHost")
)

res_globi <- tax_globi_pq(data_fungi_mini,
  taxonomic_rank = c("Genus", "Species"),
  interaction_types = list("parasiteOf", "hasHost"),
  verbose = TRUE,
  max_interactions = 10
)
} # }
```
