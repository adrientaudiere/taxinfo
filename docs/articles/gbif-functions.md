# GBIF-based Functions for Occurrence Data

``` r
library(taxinfo)
library(MiscMetabar)
library(ggplot2)
library(dplyr)
```

## Overview

The Global Biodiversity Information Facility (GBIF) is the world’s
largest repository of biodiversity occurrence data. The taxinfo package
provides seamless integration with GBIF through specialized functions
that retrieve occurrence data, create distribution maps, and analyze
biogeographic patterns for taxa in your phyloseq objects.

## Core GBIF Functions

- [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md):
  Retrieve occurrence counts from GBIF
- [`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md):
  Create distribution maps
- [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md):
  Analyze biogeographic ranges
- [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md):
  Validate occurrences against ecoregions
- [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md):
  Check occurrences within a geographic radius

**Note:** Functions like
[`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md)
and
[`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md)
can work with either phyloseq objects or vectors of taxonomic names
(`taxnames` parameter). When using a phyloseq object, results are
automatically added to the tax_table. When using `taxnames`, a tibble is
returned.

## Basic Occurrence Data Retrieval

### Get verified taxonomic names

🛈

×

**Messages**

``` popup-pre
#> ℹ Some GNA `data_sources` are older than 365 days; name resolution may miss
#>   recent taxa:
#>   TAXREF (id 210): last updated 2025-04-02
#> ℹ Compare update dates at <https://verifier.globalnames.org/data_sources>.
#> ✔ GNA verification summary:
#> 
#> • Total taxa in phyloseq: 20
#> 
#> • Taxa submitted for verification: 19
#> 
#> • Genus-level only taxa: 2
#> 
#> • Total matches found: 15
#> 
#> • Synonyms: 4 (including 0 uninomial)
#> 
#> • Accepted names: 11 (including 5 uninomial)
#> 
#> ℹ 5 uninomial accepted name(s) have `currentCanonicalSimple` set to "NA"
#>   (`species_only` = TRUE)
```

``` r
# Load and prepare example data
data("data_fungi_mini", package = "MiscMetabar")

# Keep only first 20 taxa for speed
data_clean <- prune_taxa(taxa = taxa_names(data_fungi_mini)[1:20], data_fungi_mini) |>
  gna_verifier_pq(data_sources = 210)
```

### Find GBIF occurrence counts and add to phyloseq object

🛈

×

**Messages**

``` popup-pre
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data sources 13 and 1):
#> • TAXREF (id 210): 18 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 13)`.
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> • Mycena renatii → Mycena renati
#> ℹ Processing GBIF occurrences for Stereum ostrea
#> 
#> ℹ Processing GBIF occurrences for Ossicaulis lachnopus
#> 
#> ■■■■■■■■■■                        30% | ETA:  2s
#> 
#> ℹ Processing GBIF occurrences for Stereum hirsutum
#> 
#> ■■■■■■■■■■                        30% | ETA:  2s
#> ℹ Processing GBIF occurrences for Basidiodendron eyrei
#> 
#> ■■■■■■■■■■                        30% | ETA:  2s
#> ℹ Processing GBIF occurrences for Sistotrema oblongisporum
#> 
#> ■■■■■■■■■■                        30% | ETA:  2s
#> ℹ Processing GBIF occurrences for Fomes fomentarius
#> 
#> ■■■■■■■■■■                        30% | ETA:  2s
#> ℹ Processing GBIF occurrences for Mycena renati
#> 
#> ■■■■■■■■■■                        30% | ETA:  2s
#> ℹ Processing GBIF occurrences for Cerocorticium molare
#> 
#> ■■■■■■■■■■                        30% | ETA:  2s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■      90% | ETA:  0s
#> 
#> ℹ Processing GBIF occurrences for Aporpium canescens
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■      90% | ETA:  0s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> 
#> ℹ Processing GBIF occurrences for Hypochnicium analogum
```

``` r
data_clean_gbif <- tax_gbif_occur_pq(data_clean)
```

### Example Visualization

Here’s an example of what GBIF occurrence data visualization can look
like:

![Horizontal bar chart showing GBIF occurrence counts for different taxa
on a log scale. Bars are colored by taxonomic Order and arranged by
occurrence count from lowest to highest. Taxon names are displayed on
the y-axis.](figures/gbif-functions-unnamed-chunk-4-1.png)

plot of chunk unnamed-chunk-4

### Occurrence Counts by Country

Analyze geographic distribution patterns:

🛈

×

**Messages**

``` popup-pre
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data sources 13 and 1):
#> • TAXREF (id 210): 18 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 13)`.
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> • Mycena renatii → Mycena renati
#> ℹ Processing GBIF occurrences for Stereum ostrea
#> 
#> ■■■■■■■                           20% | ETA: 12s
#> 
#> ℹ Processing GBIF occurrences for Ossicaulis lachnopus
#> 
#> ■■■■■■■                           20% | ETA: 12s
#> ℹ Processing GBIF occurrences for Stereum hirsutum
#> 
#> ■■■■■■■                           20% | ETA: 12s
#> ■■■■■■■■■■■■■                     40% | ETA:  8s
#> 
#> ℹ Processing GBIF occurrences for Basidiodendron eyrei
#> 
#> ■■■■■■■■■■■■■                     40% | ETA:  8s
#> ℹ Processing GBIF occurrences for Sistotrema oblongisporum
#> 
#> ■■■■■■■■■■■■■                     40% | ETA:  8s
#> ℹ Processing GBIF occurrences for Fomes fomentarius
#> 
#> ■■■■■■■■■■■■■                     40% | ETA:  8s
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA:  3s
#> 
#> ℹ Processing GBIF occurrences for Mycena renati
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA:  3s
#> ℹ Processing GBIF occurrences for Cerocorticium molare
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA:  3s
#> ℹ Processing GBIF occurrences for Aporpium canescens
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA:  3s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> 
#> ℹ Processing GBIF occurrences for Hypochnicium analogum
```

``` r
data_clean_gbif_country <- tax_gbif_occur_pq(data_clean, by_country = TRUE)
```

``` r

data_clean_gbif_country@tax_table |>
  as.data.frame() |>
  select(currentCanonicalSimple, US, FR, DE, GB, ES, MX) |>
  tidyr::pivot_longer(
    cols = c(US, FR, DE, GB, ES, MX),
    names_to = "country",
    values_to = "occurrences"
  ) |>
  mutate(occurrences = as.numeric(occurrences)) |>
  filter(!is.na(occurrences), occurrences > 0) |>
  ggplot(aes(x = country, y = occurrences, fill = country)) +
  geom_violin() +
  geom_jitter(width = 0.2, alpha = 0.5, height = 0) +
  scale_y_log10() +
  stat_summary(
    fun.data = function(x) {
      return(data.frame(y = max(x) + 0.1, label = paste("n =", length(x))))
    },
    geom = "text",
    vjust = 0
  ) +
  labs(
    title = "GBIF Occurrences by Country",
    x = "Country",
    y = "Number of occurrences (log scale)"
  ) +
  theme_idest() +
  theme(legend.position = "none")
```

![Violin plot with overlaid jittered points showing the distribution of
GBIF occurrence counts (log scale) by country. Each violin represents a
different country (US, FR, DE, GB, ES, MX) with sample sizes shown above
each violin. Violins are colored by
country.](figures/gbif-functions-unnamed-chunk-5-1.png)

plot of chunk unnamed-chunk-5

### Temporal Patterns

Examine occurrence trends over time. Here we don’t use `add_to_phyloseq`
since the data frame output is sufficient.

🛈⚠

×

**Messages**

``` popup-pre
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data sources 13 and 1):
#> • TAXREF (id 210): 18 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 13)`.
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> • Mycena renatii → Mycena renati
#> ℹ Processing GBIF occurrences for Stereum ostrea
#> 
#> ■■■■■■■                           20% | ETA:  4s
#> 
#> ℹ Processing GBIF occurrences for Ossicaulis lachnopus
#> 
#> ■■■■■■■                           20% | ETA:  4s
#> ℹ Processing GBIF occurrences for Stereum hirsutum
#> 
#> ■■■■■■■                           20% | ETA:  4s
#> ℹ Processing GBIF occurrences for Basidiodendron eyrei
#> 
#> ■■■■■■■                           20% | ETA:  4s
#> ℹ Processing GBIF occurrences for Sistotrema oblongisporum
#> 
#> ■■■■■■■                           20% | ETA:  4s
#> ■■■■■■■■■■■■■■■■■■■               60% | ETA:  2s
#> 
#> ℹ Processing GBIF occurrences for Fomes fomentarius
#> 
#> ■■■■■■■■■■■■■■■■■■■               60% | ETA:  2s
#> ℹ Processing GBIF occurrences for Mycena renati
#> 
#> ■■■■■■■■■■■■■■■■■■■               60% | ETA:  2s
#> ℹ Processing GBIF occurrences for Cerocorticium molare
#> 
#> ■■■■■■■■■■■■■■■■■■■               60% | ETA:  2s
#> ℹ Processing GBIF occurrences for Aporpium canescens
#> 
#> ■■■■■■■■■■■■■■■■■■■               60% | ETA:  2s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> 
#> ℹ Processing GBIF occurrences for Hypochnicium analogum
```

×

**Warnings**

``` popup-pre
#> Warning: Removed 267 rows containing missing values or values outside the scale range
#> (`geom_line()`).
#> Warning: Removed 25 rows containing missing values or values outside the scale range
#> (`geom_line()`).
#> Warning: Removed 305 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

``` r
gbif_years <- tax_gbif_occur_pq(data_clean,
  by_years = TRUE,
  add_to_phyloseq = FALSE
) |>
  tidyr::pivot_longer(cols = -query_name, names_to = "year", values_to = "count") |>
  mutate(year = as.numeric(year))
```

``` r

# Visualize temporal trends for the occurences of taxa
gbif_years |>
  ggplot(aes(x = year, y = log10(count + 1), color = query_name)) +
  geom_line() +
  geom_line(data = filter(gbif_years, !is.na(count)), linetype = "dotted") +
  geom_point() +
  labs(
    title = "GBIF Occurrences Over Time",
    x = "Year",
    y = "Number of GBIF occurrences"
  ) +
  theme_idest() +
  ggrepel::geom_text_repel(
    data = summarise(group_by(arrange(filter(gbif_years, !is.na(count)), desc(year)), query_name), count = first(count), year = first(year)),
    aes(label = query_name, x = as.numeric(year)), hjust = 0,
    direction = "y", size = 3
  ) +
  xlim(2010, 2026) +
  theme(legend.position = "none")
```

![Line plot showing GBIF occurrence counts over time for multiple taxa.
Each taxon is represented by a colored line with points. Dotted lines
link points with NA in the temporal timeline. Taxon names are shown as
text labels on the right side of the plot. The y-axis shows occurrence
counts on a log scale.](figures/gbif-functions-unnamed-chunk-6-1.png)

plot of chunk unnamed-chunk-6

⚠

×

**Warnings**

``` popup-pre
#> Warning: Removed 190 rows containing missing values or values outside the scale range
#> (`geom_line()`).
#> Warning: Removed 190 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

``` r
gbif_years_cumsum <- gbif_years |>
  mutate(year = as.numeric(year)) |>
  arrange(year) |>
  group_by(query_name) |>
  mutate(year = as.numeric(year)) |>
  mutate(cum_count = cumsum(tidyr::replace_na(count, 0)))
ggplot(gbif_years_cumsum, aes(
  x = year, y = log10(cum_count + 1),
  color = query_name
)) +
  geom_line() +
  geom_point() +
  labs(
    title = "GBIF Cumulative Occurrences Over Time",
    x = "Year",
    y = "Number of GBIF occurrences"
  ) +
  theme_idest() +
  ggrepel::geom_text_repel(
    data = summarise(
      group_by(
        arrange(gbif_years_cumsum, desc(year)),
        query_name
      ),
      cum_count = first(cum_count),
      year = first(year)
    ),
    aes(
      label = query_name,
      x = as.numeric(year)
    ),
    hjust = 0, direction = "y", size = 3
  ) +
  xlim(2008, 2026) +
  theme(legend.position = "none")
```

![Line plot showing cumulative GBIF occurrence counts over time
(2008-2026) for multiple taxa. Each taxon is represented by a colored
line with points showing cumulative growth. Taxon names are labeled on
the right side of the plot in italic
font.](figures/gbif-functions-unnamed-chunk-7-1.png)

plot of chunk unnamed-chunk-7

## Visualization and Mapping

### Basic Distribution Plots

Create occurrence distribution visualizations:

``` r
# Plot global vs regional occurrences
psmelt(data_clean_gbif) |>
  as.data.frame() |>
  group_by(currentCanonicalSimple) |>
  summarise(
    Global_occurences = as.numeric(unique(Global_occurences)),
    nb_seq = sum(Abundance),
    nb_samp = sum(Abundance > 0)
  ) |>
  filter(!is.na(Global_occurences)) |>
  ggplot(aes(
    x = log10(1 + nb_seq),
    y = log10(1 + Global_occurences)
  )) +
  geom_point(alpha = 0.7) +
  ggrepel::geom_text_repel(aes(label = currentCanonicalSimple),
    vjust = -0.5,
    size = 3,
    fontface = "italic",
    min.segment.length = 0.2,
    force = 4
  ) +
  coord_flip() +
  labs(
    title = "GBIF Occurrence Counts vs molecular abundance",
    x = "Number of sequences (log scale)",
    y = "Number of GBIF occurrences (log scale)"
  ) +
  theme_idest()
```

![Scatter plot comparing the number of sequences (x-axis, log scale) to
GBIF occurrence counts (y-axis, log scale) for each taxon. Taxon names
are shown in italic font near each
point.](figures/gbif-functions-unnamed-chunk-8-1.png)

plot of chunk unnamed-chunk-8

### Interactive Distribution Maps

Create interactive maps showing species distributions:

🛈⚠

×

**Messages**

``` popup-pre
#> Number of non-matching ASV 0
#> Number of matching ASV 20
#> Number of filtered-out ASV 18
#> Number of kept ASV 2
#> Number of kept samples 137
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> •  →
#> ℹ Start the computation of Ossicaulis lachnopus
```

×

**Warnings**

``` popup-pre
#> Warning in verify_pq(physeq, verbose = verbose): At least one of your sample
#> contains less than 500 sequences.
#> Warning in verify_pq(physeq, verbose = verbose): At least one of your taxa is
#> represent by less than 1 sequences.
#> Warning in verify_pq(physeq, verbose = verbose): At least one of your samples
#> metadata columns contains NA.
```

``` r
plot_tax_gbif_pq(select_taxa_pq(data_clean, taxnames = "Ossicaulis lachnopus"),
  interactive_plot = TRUE
)
```

    #> [[1]]

### Static Distribution Maps

🛈

×

**Messages**

``` popup-pre
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> •  →
#> ℹ Start the computation of Ossicaulis lachnopus
#> 
#> ℹ Start the computation of Basidiodendron eyrei
```

``` r
distribution_maps <- plot_tax_gbif_pq(
  taxnames = c("Ossicaulis lachnopus", "Basidiodendron eyrei"),
  n_occur = 1000
)
```

``` r
distribution_maps[[1]]
```

![Static world map showing the geographic distribution of GBIF
occurrence records for Ossicaulis lachnopus and Basidiodendron eyrei.
Points on the map represent up to 1000 occurrence locations for each
species. Color indicates the type of record (e.g. human observation or
material sample).](figures/gbif-functions-unnamed-chunk-10-1.png)

plot of chunk unnamed-chunk-10

``` r
distribution_maps[[2]]
```

![Static world map showing the geographic distribution of GBIF
occurrence records for Ossicaulis lachnopus and Basidiodendron eyrei.
Points on the map represent up to 1000 occurrence locations for each
species. Color indicates the type of record (e.g. human observation or
material sample).](figures/gbif-functions-unnamed-chunk-10-2.png)

plot of chunk unnamed-chunk-10

## Biogeographic Analysis

### Range Analysis

🛈⚠

×

**Messages**

``` popup-pre
#> Number of non-matching ASV 0
#> Number of matching ASV 20
#> Number of filtered-out ASV 17
#> Number of kept ASV 3
#> Number of kept samples 137
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> •  →
#> ℹ Finding GBIF occurrence for Ossicaulis lachnopus
#> 
#> ℹ Ossicaulis lachnopus has 216 georeferenced GBIF records.
#> 
#> |--------------------------------------------|
#> | Total number (all records)    :        237 |
#> | Kept records                  :        216 |
#> |--------------------------------------------|
#> 
#> | Kept records according to parameters:
#> 
#> | spatial_issue = FALSE, has_xy = TRUE
#> 
#> ...GBIF records of Ossicaulis lachnopus: download of sample starting...
#> 
#> ...Records (XY) filtering summary:
#> ----------------------------------------------
#> 
#> Initial records         : 216
#> Total removed           : 125
#> Final records (XY)      : 91
#> ----------------------------------------------
#> Final records (no XY)   : 0
#> ℹ Starting range computation for Ossicaulis lachnopus
#> ℹ Finding GBIF occurrence for Basidiodendron eyrei
#> ℹ Basidiodendron eyrei has 891 georeferenced GBIF records.
#> |--------------------------------------------|
#> | Total number (all records)    :       1197 |
#> | Kept records                  :        890 |
#> |--------------------------------------------|
#> | Kept records according to parameters:
#> | spatial_issue = FALSE, has_xy = TRUE
#> ...GBIF records of Basidiodendron eyrei: download of sample starting...
#> 
#> ...Records (XY) filtering summary:
#> ----------------------------------------------
#> 
#> Initial records         : 890
#> Total removed           : 611
#> Final records (XY)      : 279
#> ----------------------------------------------
#> Final records (no XY)   : 0
#> ℹ Starting range computation for Basidiodendron eyrei
```

×

**Warnings**

``` popup-pre
#> Warning in verify_pq(physeq, verbose = verbose): At least one of your sample
#> contains less than 500 sequences.
#> Warning in verify_pq(physeq, verbose = verbose): At least one of your taxa is
#> represent by less than 1 sequences.
#> Warning in verify_pq(physeq, verbose = verbose): At least one of your samples
#> metadata columns contains NA.
```

``` r
data_clean_range <- range_bioreg_pq(
  select_taxa_pq(data_clean,
    taxnames = c("Ossicaulis lachnopus", "Basidiodendron eyrei")
  ),
  make_plot = TRUE
)
```

    #> 
    ------------- #1 (100%..)

    #>                     step removed remaining
    #>          Grain filtering       3       213
    #>       Duplicated records      73       140
    #>          Absence records       0       140
    #>          Basis selection      49        91
    #>  Establishment selection       0        91
    #>               Time frame       0        91
    #>        Identical records       0        91
    #>         Raster centroids       0        91

    #> 
    ------------- #1 (100%..)

    #>                     step removed remaining
    #>          Grain filtering      27       863
    #>       Duplicated records     291       572
    #>          Absence records       0       572
    #>          Basis selection     293       279
    #>  Establishment selection       0       279
    #>               Time frame       0       279
    #>        Identical records       0       279
    #>         Raster centroids       0       279

``` r
data_clean_range[[2]]
```

![Biogeographic range analysis plot showing the distribution of
occurrence records across different biogeographic regions for
Basidiodendron eyrei.](figures/gbif-functions-unnamed-chunk-12-1.png)

plot of chunk unnamed-chunk-12

### Ecoregion Validation

Check if occurrences match expected ecoregions:

🛈

×

**Messages**

``` popup-pre
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> •  →
```

``` r
tax_check_ecoregion(
  taxnames = "Xylobolus subpileatus",
  longitudes = c(2.3522, 4.2),
  latitudes = c(48.8566, 33)
)
```

    #> $taxon_ecoregions
    #> # A tibble: 6 × 6
    #>   taxon_name            ECO_NAME                  biome realm n_occur prop_occur
    #>   <chr>                 <chr>                     <chr> <chr>   <int>      <dbl>
    #> 1 Xylobolus subpileatus Canary Islands Dry Woodl… Medi… Pale…       2      0.222
    #> 2 Xylobolus subpileatus English Lowlands Beech F… Temp… Pale…       2      0.222
    #> 3 Xylobolus subpileatus Po Basin Mixed Forests    Temp… Pale…       2      0.222
    #> 4 Xylobolus subpileatus Alps Conifer And Mixed F… Temp… Pale…       1      0.111
    #> 5 Xylobolus subpileatus Italian Sclerophyllous A… Medi… Pale…       1      0.111
    #> 6 Xylobolus subpileatus Western European Broadle… Temp… Pale…       1      0.111
    #> 
    #> $points_ecoregion
    #> # A tibble: 2 × 6
    #>   point_id longitude latitude ECO_NAME                           biome     realm
    #>      <int>     <dbl>    <dbl> <chr>                              <chr>     <chr>
    #> 1        1      2.35     48.9 Atlantic Mixed Forests             Temperat… Pale…
    #> 2        2      4.2      33   North Saharan Steppe And Woodlands Deserts … Pale…
    #> 
    #> $is_in_ecoregion
    #>                       point_1 point_2
    #> Xylobolus subpileatus   FALSE   FALSE
    #> 
    #> $ecoregion
    #> $ecoregion$`Xylobolus subpileatus`
    #>          Canary Islands Dry Woodlands And Forests 
    #>                                                 2 
    #>                    English Lowlands Beech Forests 
    #>                                                 2 
    #>                            Po Basin Mixed Forests 
    #>                                                 2 
    #>                    Alps Conifer And Mixed Forests 
    #>                                                 1 
    #> Italian Sclerophyllous And Semi-Deciduous Forests 
    #>                                                 1 
    #>                Western European Broadleaf Forests 
    #>                                                 1

## Session information

``` r
sessionInfo()
```

    #> R version 4.6.1 (2026-06-24)
    #> Platform: x86_64-pc-linux-gnu
    #> Running under: Pop!_OS 24.04 LTS
    #> 
    #> Matrix products: default
    #> BLAS:   /usr/lib/x86_64-linux-gnu/openblas-pthread/libblas.so.3 
    #> LAPACK: /usr/lib/x86_64-linux-gnu/openblas-pthread/libopenblasp-r0.3.26.so;  LAPACK version 3.12.0
    #> 
    #> locale:
    #>  [1] LC_CTYPE=fr_FR.UTF-8       LC_NUMERIC=C              
    #>  [3] LC_TIME=fr_FR.UTF-8        LC_COLLATE=fr_FR.UTF-8    
    #>  [5] LC_MONETARY=fr_FR.UTF-8    LC_MESSAGES=fr_FR.UTF-8   
    #>  [7] LC_PAPER=fr_FR.UTF-8       LC_NAME=C                 
    #>  [9] LC_ADDRESS=C               LC_TELEPHONE=C            
    #> [11] LC_MEASUREMENT=fr_FR.UTF-8 LC_IDENTIFICATION=C       
    #> 
    #> time zone: Europe/Paris
    #> tzcode source: system (glibc)
    #> 
    #> attached base packages:
    #> [1] stats     graphics  grDevices utils     datasets  methods   base     
    #> 
    #> other attached packages:
    #> [1] purrr_1.2.2             taxinfo_0.5.0.9000      MiscMetabar_0.19.0.9000
    #> [4] dplyr_1.2.1             ggplot2_4.0.4           phyloseq_1.56.0        
    #> 
    #> loaded via a namespace (and not attached):
    #>   [1] RColorBrewer_1.1-3      wk_0.9.5                jsonlite_2.0.0         
    #>   [4] magrittr_2.0.5          CoordinateCleaner_3.0.1 farver_2.1.2           
    #>   [7] vctrs_0.7.3             multtest_2.68.0         RCurl_1.98-1.20        
    #>  [10] base64enc_0.1-6         terra_1.9-60            htmltools_0.5.9        
    #>  [13] forcats_1.0.1           curl_8.2.0              s2_1.1.13              
    #>  [16] raster_3.6-32           divent_0.6-0            KernSmooth_2.23-27     
    #>  [19] htmlwidgets_1.6.4       plyr_1.8.9              zoo_1.9-1              
    #>  [22] uuid_1.2-2              whisker_0.4.1           igraph_2.3.4           
    #>  [25] lifecycle_1.0.5         iterators_1.0.14        pkgconfig_2.0.3        
    #>  [28] Matrix_1.7-6            R6_2.6.1                fastmap_1.2.0          
    #>  [31] magic_1.6-1-1           rbibutils_2.4.1         digest_0.6.39          
    #>  [34] mapview_2.11.4          S4Vectors_0.50.3        leafem_0.2.5           
    #>  [37] textshaping_1.1.0       crosstalk_1.2.2         vegan_2.7-8            
    #>  [40] labeling_0.4.3          urltools_1.7.3.1        abind_1.4-8            
    #>  [43] NMOF_2.12-0             httr_1.4.9              mgcv_1.9-5             
    #>  [46] compiler_4.6.1          proxy_0.4-29            bit64_4.8.6            
    #>  [49] withr_3.0.3             brew_1.0-10             S7_1.0.0               
    #>  [52] DBI_1.4.0               maps_3.4.4              MASS_7.3-66            
    #>  [55] gbif.range_1.9.2        leaflet_2.2.3           classInt_0.4-11        
    #>  [58] biomformat_1.40.0       permute_0.10-1          oai_0.4.0              
    #>  [61] tools_4.6.1             units_1.0-1             otel_0.3.0             
    #>  [64] ape_5.8-1               rgbif_3.9.0             glue_1.8.1             
    #>  [67] satellite_1.0.6         nlme_3.1-172            grid_4.6.1             
    #>  [70] sf_1.1-3                cluster_2.1.8.3         reshape2_1.4.5         
    #>  [73] ade4_1.7-24             generics_0.1.4          leaflet.providers_3.0.0
    #>  [76] gtable_0.3.6            tzdb_0.5.0              class_7.3-24           
    #>  [79] tidyr_1.3.2             data.table_1.18.6.1     hms_1.1.4              
    #>  [82] sp_2.2-4                xml2_1.6.0              utf8_1.2.6             
    #>  [85] XVector_0.52.0          BiocGenerics_0.58.1     ggrepel_0.9.8          
    #>  [88] foreach_1.5.2           pillar_1.11.1           stringr_1.6.0          
    #>  [91] vroom_1.7.1             rglobi_0.3.6            splines_4.6.1          
    #>  [94] lattice_0.23-1          FNN_1.1.4.1             gmp_0.7-5.1            
    #>  [97] survival_3.8-13         bit_4.6.0               tidyselect_1.2.1       
    #> [100] Biostrings_2.80.2       knitr_1.52              IRanges_2.46.0         
    #> [103] Seqinfo_1.2.0           svglite_2.2.2           crul_1.6.0             
    #> [106] stats4_4.6.1            xfun_0.63               wikitaxa_0.5.0         
    #> [109] Biobase_2.72.0          taxize_0.10.1           leafpop_0.1.0          
    #> [112] stringi_1.8.9           lazyeval_0.2.3          evaluate_1.0.5         
    #> [115] codetools_0.2-20        httpcode_0.3.0          tibble_3.3.1           
    #> [118] cli_3.6.6               RcppParallel_6.2.1      geometry_0.5.2         
    #> [121] systemfonts_1.3.4       Rdpack_2.6.6            jquerylib_0.1.4        
    #> [124] Rcpp_1.1.2              rnaturalearth_1.2.0     triebeard_0.4.1        
    #> [127] png_0.1-9               parallel_4.6.1          readr_2.2.0            
    #> [130] openalexR_3.1.2         mclust_6.1.4            ClusterR_1.3.7         
    #> [133] WikipediR_1.7.1         bitops_1.1-0            scales_1.4.0           
    #> [136] e1071_1.7-17            crayon_1.5.3            geosphere_1.6-8        
    #> [139] rlang_1.3.0
