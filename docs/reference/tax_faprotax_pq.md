# Add FAPROTAX functional-group annotations to a phyloseq object

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

Annotates the taxa of a phyloseq object with the ecological/metabolic
functional groups of the FAPROTAX database (Louca et al. 2016,
[doi:10.1126/science.aaf4507](https://doi.org/10.1126/science.aaf4507)
). FAPROTAX maps cultured prokaryotic taxa (mostly at the genus and
species level) to functions such as `methanogenesis`,
`aerobic_ammonia_oxidation`, `sulfate_respiration`, etc.

The bundled database file is parsed and every functional group is
matched against the taxonomic lineage of each taxon. A taxon is assigned
to a group when one of the group's `*level*level*` patterns is found, in
order, along its lineage (matching is case-insensitive, exactly as in
FAPROTAX). The `add_group:` / `remove_group:` / `intersect_group:` set
operations used to build composite groups are evaluated in file order.

By default a single summary column (`faprotax_groups`, a `;`-separated
list of assigned groups) and a count column (`faprotax_n_groups`) are
added to the `tax_table`. Set `binary = TRUE` to additionally get one
logical `TRUE`/`FALSE`/`NA` column per functional group that was
assigned to at least one taxon. Taxa that matched no group
(`faprotax_groups` is `NA`) receive `NA` (not found in the database)
rather than `FALSE` (a real "definitely not in this group").

## Usage

``` r
tax_faprotax_pq(
  physeq,
  faprotax_file = system.file("extdata", "FAPROTAX.txt", package = "taxinfo"),
  tax_levels = c("Kingdom", "Phylum", "Class", "Order", "Family", "Genus", "Species"),
  col_prefix = "faprotax_",
  overwrite = FALSE,
  binary = FALSE,
  valid_word_symbols = "-",
  add_to_phyloseq = TRUE,
  verbose = TRUE
)
```

## Arguments

- physeq:

  (required) A phyloseq object.

- faprotax_file:

  (Character) Path to the FAPROTAX database text file. Defaults to the
  version bundled with the package
  (`system.file("extdata", "FAPROTAX.txt", package = "taxinfo")`).

- tax_levels:

  (Character vector) Names of the `tax_table` columns, from the highest
  to the lowest rank, that make up the lineage matched against FAPROTAX.
  Defaults to the 7 standard ranks. Missing columns are silently
  skipped.

- col_prefix:

  (Character, default `"faprotax_"`) Prefix applied to all columns added
  to the `tax_table`.

- overwrite:

  (logical, default `FALSE`) What to do when a new column already exists
  in the `tax_table`, for instance when the function is run a second
  time on its own result. If `FALSE`, the function stops; if `TRUE`, the
  existing columns are replaced. A `col_prefix` adds the new columns
  under other names instead.

- binary:

  (Logical, default `FALSE`) If `TRUE`, add one logical
  `TRUE`/`FALSE`/`NA` column per functional group (prefixed with
  `col_prefix`) in addition to the summary columns. `NA` marks taxa that
  were not found in the FAPROTAX database (`faprotax_groups` is `NA`);
  `FALSE` marks taxa that were found but do not belong to that group.

- valid_word_symbols:

  (Character, default `"-"`) Non-alphanumeric characters that count as
  part of a word when matching pattern tokens against the lineage,
  matching the official FAPROTAX `--valid_word_symbols` option. Every
  other character (including `_`) is a word boundary, so e.g.
  `*Methanobacterium*` matches the GTDB name `Methanobacterium_B`.

- add_to_phyloseq:

  (Logical, default `TRUE`) If `TRUE`, return an updated phyloseq
  object. If `FALSE`, return a tibble of the augmented `tax_table`.

- verbose:

  (Logical, default `TRUE`) If `TRUE`, print progress messages.

## Value

Either an updated phyloseq object (when `add_to_phyloseq = TRUE`) or a
tibble of the augmented `tax_table`.

## Details

FAPROTAX is a manually curated database built from cultured
representatives, with names following the NCBI/Bergey taxonomy. Coverage
is therefore highest for classically named taxa and can be very low for
environmental lineages known only from GTDB placeholder names (e.g.
`JAJZYD01`). This is expected behaviour, not a bug: unmatched taxa
simply receive `NA`.

The bundled `FAPROTAX.txt` is redistributed verbatim, including its
original copyright notice and BSD-style license (Copyright (c) 2019,
Stilianos Louca).

## References

Louca, S., Parfrey, L. W., & Doebeli, M. (2016). Decoupling function and
taxonomy in the global ocean microbiome. *Science*, 353(6305),
1272-1277.
[doi:10.1126/science.aaf4507](https://doi.org/10.1126/science.aaf4507)

## See also

[`tax_metatraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_metatraits_pq.md),
[`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md),
[`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)

## Author

Adrien Taudiere

## Examples

``` r
data(GlobalPatterns, package = "phyloseq")
# The first 1000 taxa keep the example fast
gp <- phyloseq::prune_taxa(
  phyloseq::taxa_names(GlobalPatterns)[1:1000],
  GlobalPatterns
)
#> Found more than one class "phylo" in cache; using the first, from namespace 'phyloseq'
#> Also defined by ‘tidytree’

res <- tax_faprotax_pq(gp, verbose = FALSE)

head(sort(table(res@tax_table[, "faprotax_groups"], useNA = "ifany"), decreasing = TRUE))
#> 
#>                                                                                                           <NA> 
#>                                                                                                            692 
#>                                                                    aerobic_chemoheterotrophy;chemoheterotrophy 
#>                                                                                                            199 
#>                                      aerobic_chemoheterotrophy;aromatic_compound_degradation;chemoheterotrophy 
#>                                                                                                             22 
#>                                                                        aerobic_ammonia_oxidation;nitrification 
#>                                                                                                             20 
#> methanogenesis_by_CO2_reduction_with_H2;hydrogenotrophic_methanogenesis;methanogenesis;dark_hydrogen_oxidation 
#>                                                                                                             17 
#>                         methanogenesis_by_CO2_reduction_with_H2;hydrogenotrophic_methanogenesis;methanogenesis 
#>                                                                                                             12 

# \donttest{
# One 0/1 column per functional group, then count the nitrifying bacteria
res_bin <- tax_faprotax_pq(gp, binary = TRUE, verbose = FALSE)
sum(as.logical(res_bin@tax_table[, "faprotax_nitrification"]), na.rm = TRUE)
#> [1] 20

# Restrict matching to the genus / species level only (fewer hits)
res_gs <- tax_faprotax_pq(
  gp,
  tax_levels = c("Genus", "Species"),
  verbose = FALSE
)

# Return a tibble instead of a phyloseq object
tib <- tax_faprotax_pq(gp, add_to_phyloseq = FALSE, verbose = FALSE)
# }
```
