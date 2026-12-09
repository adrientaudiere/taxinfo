# Get and plot the range of taxa within a bioregion using gbif.range package

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

A wrapper of
[`gbif.range::get_gbif()`](https://8ginette8.github.io/gbif.range/reference/get_gbif.html)
and
[`gbif.range::get_range()`](https://8ginette8.github.io/gbif.range/reference/get_range.html)
functions to get and plot the range of taxa using ggplot2. The function
takes either a phyloseq object, from which it extracts the taxonomic
names at the specified taxonomic rank, or a vector of taxonomic names
(`taxnames`). The occurrences are plotted as points on a map, along with
the range of the taxon within a specified bioregion. The bioregion used
is "eco_terra", which corresponds to terrestrial ecoregions defined by
the World Wildlife Fund (WWF).

## Usage

``` r
range_bioreg_pq(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  occ_samp = 5000,
  verbose = TRUE,
  verbose_gbif_range = FALSE,
  make_plot = FALSE,
  crop_plot = TRUE,
  remove_legend = TRUE,
  discard_genus_alone = identical(taxonomic_rank, "currentCanonicalSimple"),
  discard_NA = TRUE,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL,
  ...
)

plot_range_bioreg_pq(...)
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

- occ_samp:

  (Numeric, default 5000) Number of occurrences to sample from GBIF. See
  [`gbif.range::get_gbif()`](https://8ginette8.github.io/gbif.range/reference/get_gbif.html)
  for more details. It does not bound the run time: above 10,000 GBIF
  records,
  [`gbif.range::get_gbif()`](https://8ginette8.github.io/gbif.range/reference/get_gbif.html)
  splits the extent into tiles, counts the records of each tile and
  applies `occ_samp` to each of them, which takes several minutes per
  taxon. With `verbose = TRUE`, the number of GBIF records of each taxon
  is given before the fetch.

- verbose:

  (logical, default TRUE) If TRUE, prompt some messages. The ecoregion
  layer is downloaded once and kept in the folder given by
  `getOption("gbif.range.save_dir")`, by default the per-user cache of
  taxinfo (`tools::R_user_dir("taxinfo", "cache")`).

- verbose_gbif_range:

  (logical, default FALSE) If TRUE, prompt some messages from gbif.range
  functions.

- make_plot:

  (logical, default FALSE; TRUE in `plot_range_bioreg_pq()`) If TRUE,
  return a list of ggplot objects. Else return a list of range outputs
  from
  [`gbif.range::get_range()`](https://8ginette8.github.io/gbif.range/reference/get_range.html).

- crop_plot:

  (logical, default TRUE) If TRUE, crop the plot to the extent of the
  bioregion.

- remove_legend:

  (logical, default TRUE) If TRUE, remove the legend from the plot.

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

  Additional arguments to pass to
  [`gbif.range::get_gbif()`](https://8ginette8.github.io/gbif.range/reference/get_gbif.html).

## Value

If make_plot = TRUE, a list of ggplot objects, one for each taxon. If
make_plot = FALSE (default), a list of range outputs from
[`gbif.range::get_range()`](https://8ginette8.github.io/gbif.range/reference/get_range.html).

## Details

`plot_range_bioreg_pq()` is a wrapper of just a shortcut for
`range_bioreg_pq(..., make_plot = TRUE)`.

## See also

[`gbif.range::get_gbif()`](https://8ginette8.github.io/gbif.range/reference/get_gbif.html),
[`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md),
[`gbif.range::get_range()`](https://8ginette8.github.io/gbif.range/reference/get_range.html)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{

data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini, data_sources = 210)

res_range <- range_bioreg_pq(subset_taxa(
  data_fungi_mini_cleanNames,
  currentCanonicalSimple %in% c("Xylodon flaviporus", "Basidiodendron eyrei")
), occ_samp = 100)

p <- plot_range_bioreg_pq(subset_taxa(
  data_fungi_mini_cleanNames,
  currentCanonicalSimple %in% c("Xylodon flaviporus", "Basidiodendron eyrei")
), occ_samp = 100)

requireNamespace("patchwork")
p[[1]] / p[[2]]

p <- plot_range_bioreg_pq(subset_taxa_pq(
  data_fungi_mini_cleanNames,
  taxa_sums(data_fungi_mini) > 20000
), occ_samp = 500)

p[[1]] / p[[2]]
} # }
```
