# Add FungalTraits and FUNGuild information to a phyloseq object

[![lifecycle-maturing](https://img.shields.io/badge/lifecycle-maturing-blue)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

A convenience wrapper that adds guild and trait information from both
the FungalTraits database and the FUNGuild database to the `tax_table`
slot of a phyloseq object. Optionally creates consensus columns that
summarise agreement between the two databases.

If `currentCanonicalSimple` is not already present in the `tax_table`,
[`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
is called internally to clean and verify the taxonomic names before
querying the databases.

## Usage

``` r
fungal_traits_guilds(
  physeq,
  fungal_traits_file = system.file("extdata", "fungal_traits.csv", package = "taxinfo"),
  ft_taxonomic_rank = "genusEpithet",
  ft_csv_rank = "GENUS",
  ft_sep = "\t",
  ft_col_prefix = "ft_",
  fg_tax_levels = c("Kingdom", "Phylum", "Class", "Order", "Family", "Genus", "Species"),
  fg_col_prefix = "fg_",
  ft_csv_cols_select = c("GENUS", "COMMENT.on.genus", "primary_lifestyle",
    "Secondary_lifestyle", "Comment_on_lifestyle_template",
    "Endophytic_interaction_capability_template", "Plant_pathogenic_capacity_template",
    "Decay_substrate_template", "Decay_type_template", "Aquatic_habitat_template",
    "Animal_biotrophic_capacity_template", "Specific_hosts", "Growth_form_template",
    "Fruitbody_type_template", "Hymenium_type_template",
    "Ectomycorrhiza_exploration_type_template", "Ectomycorrhiza_lineage_template",
    "primary_photobiont", 
     "secondary_photobiont"),
  db_url = "http://www.stbates.org/funguild_db_2.php",
  add_consensus = TRUE,
  consensus_col_prefix = "cons_",
  add_to_phyloseq = TRUE,
  overwrite = FALSE,
  gna_data_sources = 1,
  verbose = TRUE
)
```

## Arguments

- physeq:

  A phyloseq object.

- fungal_traits_file:

  (Character) Path to the FungalTraits CSV file. Defaults to the
  simplified version bundled with the package.

- ft_taxonomic_rank:

  (Character, default `"genusEpithet"`) Column in `tax_table` used to
  match against the FungalTraits genus column.

- ft_csv_rank:

  (Character, default `"GENUS"`) Column in the FungalTraits CSV file
  that contains genus names.

- ft_sep:

  (Character, default `"\\t"`, a tabulation) Field separator of the
  FungalTraits CSV file. See
  [`utils::read.csv()`](https://rdrr.io/r/utils/read.table.html).

- ft_col_prefix:

  (Character, default `"ft_"`) Prefix applied to all columns imported
  from FungalTraits.

- fg_tax_levels:

  (Character vector) Names of the tax_table columns that represent the 7
  standard taxonomic ranks fed to FUNGuild.

- fg_col_prefix:

  (Character, default `"fg_"`) Prefix applied to all columns imported
  from FUNGuild.

- ft_csv_cols_select:

  A character vector of the column names to select from the FungalTraits
  CSV file.

- db_url:

  (Character) URL of the FUNGuild database. See
  [`MiscMetabar::get_funguild_db()`](https://adrientaudiere.github.io/MiscMetabar/reference/get_funguild_db.html).

- add_consensus:

  (Logical, default `TRUE`) If `TRUE`, add consensus columns comparing
  trophic modes assigned by the two databases.

- consensus_col_prefix:

  (Character, default `"cons_"`) Prefix applied to consensus columns.

- add_to_phyloseq:

  (Logical, default `TRUE`) If `TRUE`, return an updated phyloseq
  object. If `FALSE`, return a tibble of the tax_table.

- overwrite:

  (logical, default `FALSE`) What to do when a new column already exists
  in the `tax_table`, for instance when the function is run a second
  time on its own result. If `FALSE`, the function stops; if `TRUE`, the
  existing columns are replaced. A `col_prefix` adds the new columns
  under other names instead.

- gna_data_sources:

  (integer, default `1`, Catalogue of Life) GNA data source passed to
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
  when taxonomic names need to be verified. Use a single data source
  (see
  [`vignette("data-sources")`](https://adrientaudiere.github.io/taxinfo/articles/data-sources.md)).

- verbose:

  (Logical, default `TRUE`) If `TRUE`, print progress messages.

## Value

Either an updated phyloseq object (when `add_to_phyloseq = TRUE`) or a
tibble of the augmented tax_table.

## See also

[`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md),
[`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md),
[`MiscMetabar::add_funguild_info()`](https://adrientaudiere.github.io/MiscMetabar/reference/add_funguild_info.html),
[`MiscMetabar::funguild_assign()`](https://adrientaudiere.github.io/MiscMetabar/reference/funguild_assign.html)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
# physeq object with already-verified names
res_guild <- data_fungi |>
 gna_verifier_pq(data_sources = 210) |>
   fungal_traits_guilds()

table(res_guild@tax_table[, "cons_trophicMode"], useNA = "always")
table(res_guild@tax_table[, "cons_trophicMode_agreement"], useNA = "always")

# physeq object WITHOUT verified names: gna_verifier_pq is called internally
res_guild_2 <- fungal_traits_guilds(data_fungi, gna_data_sources = 210)
table(res_guild_2@tax_table[, "ft_primary_lifestyle"])
table(res_guild_2@tax_table[, "fg_trophicMode"])
table(res_guild_2@tax_table[, "cons_trophicMode"])

# Return a tibble instead of a phyloseq
data_fungi_cleanNames <- gna_verifier_pq(data_fungi, data_sources = 210)
tib <- fungal_traits_guilds(data_fungi_cleanNames, add_to_phyloseq = FALSE)
} # }
# \donttest{
res_guild_2 <- fungal_traits_guilds(data_fungi_mini, gna_data_sources = 210)
#> ℹ Column "currentCanonicalSimple" not found in tax_table.
#> ℹ Some GNA `data_sources` are older than 365 days; name resolution may miss
#>   recent taxa:
#>   TAXREF (id 210): last updated 2025-04-02
#> ℹ Compare update dates at <https://verifier.globalnames.org/data_sources>.
#> ✔ GNA verification summary:
#> • Total taxa in phyloseq: 45
#> • Taxa submitted for verification: 37
#> • Genus-level only taxa: 2
#> • Total matches found: 25
#> • Synonyms: 4 (including 0 uninomial)
#> • Accepted names: 21 (including 6 uninomial)
#> ℹ 6 uninomial accepted name(s) have `currentCanonicalSimple` set to "NA"
#>   (`species_only` = TRUE)
#> ✔ Information from /tmp/RtmpB9POAv/temp_libpath1ff42e39c65d47/taxinfo/extdata/fungal_traits.csv (19 columns) found for 21 of the 21 taxonomic names.
#> Warning: Some `fg_tax_levels` not found in tax_table: "Kingdom".
#> ✔ Added 11 FUNGuild columns to tax_table.
#> ✔ Added 2 consensus columns:
#> "cons_trophicMode" and "cons_trophicMode_agreement".
res_guild_2 |> psmelt() |>
 filter(Abundance > 0) |>
 ggplot(aes(x = Height, y = Abundance, fill = cons_trophicMode)) +
 geom_col() +
 theme_bw() +
 labs(x = "Height", y = "Molecular abundance", fill = "Consensus trophic mode") +
 theme(axis.text.x = element_text(angle = 45, hjust = 1))


tax_bar_pq(res_guild_2, "Height", "cons_trophicMode", add_ribbon=TRUE)

# }
```
