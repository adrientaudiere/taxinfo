# Plot the taxa occurrence using gbif.range package

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

Plot the GBIF occurrences of taxa (at most `n_occur` per taxon by
default, all of them through
[`gbif.range::get_gbif()`](https://8ginette8.github.io/gbif.range/reference/get_gbif.html)
with `n_occur = Inf`) using ggplot2. The function can take either a
phyloseq object or a vector of taxonomic names. If a phyloseq object is
provided, the taxonomic names are extracted from the specified taxonomic
rank. The occurrences are plotted either as points or using hexagonal
binning. The function can also filter the occurrences by country.

## Usage

``` r
plot_tax_gbif_pq(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  interactive_plot = FALSE,
  zcol = c("year", "taxonomicStatus"),
  hexagons = FALSE,
  bins = 100,
  verbose = TRUE,
  countries = NULL,
  n_occur = 1000,
  info_names = c("country", "country code", "acceptedScientificName", "ScientificName"),
  discard_genus_alone = identical(taxonomic_rank, "currentCanonicalSimple"),
  discard_NA = TRUE,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL,
  ...
)
```

## Arguments

- physeq:

  (optional) A phyloseq object

- taxnames:

  (optional) A character vector of taxonomic names.

- taxonomic_rank:

  (Character, default "currentCanonicalSimple") The column(s) present in
  the @tax_table slot of the phyloseq object. Can be a vector of two
  columns (e.g. c("Genus", "Species")).

- interactive_plot:

  (logical, default FALSE) If TRUE, an interactive map is created using
  the package mapview.

- zcol:

  (character vector, default c("year", "taxonomicStatus")) Only used if
  interactive_plot is TRUE. The column(s) of the occurrences to use for
  coloring the points in the interactive map. See ?mapview::mapview()
  for more details.

- hexagons:

  (logical, default FALSE) Only used if interactive_plot is FALSE. If
  TRUE, use hexagonal binning to plot the occurrences. If FALSE, plot
  the occurrences as points.

- bins:

  (Number of bins for hexagonal binning, default 100) Only used if
  hexagons is TRUE and interactive_plot is FALSE.

- verbose:

  (logical, default TRUE) If TRUE, prompt some messages.

- countries:

  A character vector of country names to filter the occurrences. If NULL
  (default), all countries are used (no filter).

- n_occur:

  (numeric, default `1000`) Maximum number of occurrences fetched per
  taxon, with a direct
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  request (about one second per 100 occurrences, whatever the number of
  GBIF records of the taxon). These are the first records returned by
  GBIF, not a random sample: for a widespread taxon they can come from a
  few countries, and with `hexagons = TRUE` the counts describe this
  sample. Set `n_occur = Inf` to fetch every occurrence with
  [`gbif.range::get_gbif()`](https://8ginette8.github.io/gbif.range/reference/get_gbif.html),
  which takes several minutes per taxon above 10,000 GBIF records.

- info_names:

  (Character vector) The information to retrieve from GBIF for each
  occurrence. See
  [`gbif.range::get_gbif()`](https://8ginette8.github.io/gbif.range/reference/get_gbif.html)
  for more details.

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
  Only used with `n_occur = Inf`.

## Value

A list of ggplot2 objects, one for each taxon, or of mapview objects
with `interactive_plot = TRUE` (which requires `physeq`). A taxon
without GBIF match or occurrence gets no plot.

## See also

[`gbif.range::get_gbif()`](https://8ginette8.github.io/gbif.range/reference/get_gbif.html),
[`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md),
[`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
[`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini, data_sources = 210)

p <- plot_tax_gbif_pq(
  subset_taxa_pq(
    data_fungi_mini_cleanNames,
    taxa_sums(data_fungi_mini) > 20000
  ),
  hexagons = TRUE,
  verbose = TRUE, bins = 50, n_occur = 100
)

p <- plot_tax_gbif_pq(taxnames = c("Xylobolus subpileatus", "Stereum subpileatus"))

p <- plot_tax_gbif_pq(taxnames = c("Stereum ostrea", "Mycena renati"))
requireNamespace("patchwork")
p[[1]] / p[[2]] & no_legend()


p <- plot_tax_gbif_pq(
  taxnames = c("Xylobolus subpileatus", "Stereum  subpileatus"),
  hexagons = TRUE, verbose = FALSE
)

p <- plot_tax_gbif_pq(
  taxnames = c("Xylobolus subpileatus", "Stereum subpileatus"),
  hexagons = TRUE, verbose = FALSE, countries = c("france", "spain")
)

p[[1]] + coord_fixed(ylim = c(30, 50), xlim = c(-5, 25)) + no_legend()

p <- plot_tax_gbif_pq(
  taxnames = c(
    "Ossicaulis lachnopus",
    "Antrodiella brasiliensis",
    "Stereum ostrea",
    "Xylobolus subpileatus"
  ),
  hexagons = TRUE,
  verbose = F, bins = 50, n_occur = 100
)

requireNamespace("patchwork")
(p[[1]] + p[[2]]) /
  (p[[3]] + p[[4]]) & no_legend()
} # }
```
