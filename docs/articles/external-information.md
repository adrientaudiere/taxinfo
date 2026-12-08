# Adding External Information: Wikipedia, GLOBI, and Custom Databases

🛈

×

**Messages**

``` popup-pre
#> Le chargement a nécessité le package : MiscMetabar
#> Le chargement a nécessité le package : phyloseq
#> Le chargement a nécessité le package : ggplot2
#> Le chargement a nécessité le package : dplyr
#> 
#> Attachement du package : 'dplyr'
#> Les objets suivants sont masqués depuis 'package:stats':
#> 
#>     filter, lag
#> Les objets suivants sont masqués depuis 'package:base':
#> 
#>     intersect, setdiff, setequal, union
#> ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
#> ✔ forcats   1.0.1     ✔ stringr   1.6.0
#> ✔ lubridate 1.9.5     ✔ tibble    3.3.1
#> ✔ purrr     1.2.2     ✔ tidyr     1.3.2
#> ✔ readr     2.2.0
#> ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
#> ✖ dplyr::filter() masks stats::filter()
#> ✖ dplyr::lag()    masks stats::lag()
#> ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors
```

``` r
library(taxinfo)
```

``` r
library(MiscMetabar)
library(ggplot2)
library(tidyverse)
```

## Overview

Beyond occurrence data, `taxinfo` integrates multiple knowledge sources
to enrich your taxonomic data with Species salience in public knowledge
(**Wikipedia**), species interactions (**GLOBI**), scientific literature
(**OpenAlex**), and custom database content. This vignette demonstrates
how to leverage these functions to create comprehensive taxonomic
`@tax_table`.

## Core External Information Functions

- [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md):
  Wikipedia data and page statistics
- [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md):
  Species interaction data from GLOBI
- [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md):
  Scientific literature from OpenAlex  
- [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md):
  Custom database integration (TAXREF, traits, etc.)
- [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md):
  Taxonomic images and media

**Note:** All these functions can work with either phyloseq objects or
vectors of taxonomic names (`taxnames` parameter). When using a phyloseq
object, results are automatically added to the tax_table. When using
`taxnames`, a tibble is returned.

## Wikipedia Integration

Wikipedia is a rich source of public interest and knowledge about
species. By integrating Wikipedia data, you can have a proxy of the
societal attention given to different taxa. The number of page views,
the mean page length and the number of languages in which a species is
covered can provide insights into its cultural significance measuring a
sort of species salience in public knowledge.

## Verify and Clean Taxonomic Names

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
# Clean names first
# Keep only first 20 taxa for speed
data_clean <- prune_taxa(taxa = taxa_names(data_fungi_mini)[1:20], data_fungi_mini) |>
  gna_verifier_pq(data_sources = 210)
```

## Wikipedia Integration

The idea behind the wikipedia integration is a very brut/raw approach of
the notion of cultural keystone species (see Mattalia et al. 2025,
<https://doi.org/10.1002/pan3.10653> for a review of the concept). The
general idea is that species with more page view, page length and
language are more important in the human culture. Note that the original
notion of the cultural keystone species (CKS) is based on an
“indissoluble combination of a non-human species and one or more
sociocultural group”. Wikipedia is a very approximative and biaised way
to measure this combination, in particular due to the lack of
information on sociocultural groups.

### Basic Wikipedia Data

🛈⚠

×

**Messages**

``` popup-pre
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data source 207):
#> • TAXREF (id 210): 18 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 207)`.
#> ℹ Getting taxonomic IDs from Wikidata...
#> 
#> ℹ Getting page views from Wikipedia for Stereum ostrea
#> 
#> ■■■■■■■                           20% | ETA: 22s
#> 
#> ℹ Getting page views from Wikipedia for Ossicaulis lachnopus
#> 
#> ■■■■■■■                           20% | ETA: 22s
#> ■■■■■■■■■■                        30% | ETA: 18s
#> 
#> ℹ Getting page views from Wikipedia for Stereum hirsutum
#> 
#> ■■■■■■■■■■                        30% | ETA: 18s
#> ■■■■■■■■■■■■■                     40% | ETA: 32s
#> 
#> ℹ Getting page views from Wikipedia for Basidiodendron eyrei
#> 
#> ■■■■■■■■■■■■■                     40% | ETA: 32s
#> ■■■■■■■■■■■■■■■■                  50% | ETA: 23s
#> 
#> ℹ Getting page views from Wikipedia for Sistotrema oblongisporum
#> 
#> ■■■■■■■■■■■■■■■■                  50% | ETA: 23s
#> ■■■■■■■■■■■■■■■■■■■               60% | ETA: 17s
#> 
#> ℹ Getting page views from Wikipedia for Fomes fomentarius
#> 
#> ■■■■■■■■■■■■■■■■■■■               60% | ETA: 17s
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA: 22s
#> 
#> ℹ Getting page views from Wikipedia for Mycena renatii
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA: 22s
#> ℹ Getting page views from Wikipedia for Cerocorticium molare
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA: 22s
#> ℹ Getting page views from Wikipedia for Aporpium canescens
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA: 22s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> 
#> ℹ Getting page views from Wikipedia for Hypochnicium analogum
```

×

**Warnings**

``` popup-pre
#> Warning: `theme_idest()` was deprecated in taxinfo 0.2.0.
#> ℹ Please use `ggplotpq::theme_idest()` instead.
#> This warning is displayed once per session.
#> Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
#> generated.
#> Warning: Using `size` aesthetic for lines was deprecated in ggplot2 3.4.0.
#> ℹ Please use `linewidth` instead.
#> This warning is displayed once per session.
#> Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
#> generated.
#> Warning in scale_x_log10(): log-10 transformation introduced infinite values.
```

``` r
# Add Wikipedia information (add_to_phyloseq defaults to TRUE for phyloseq objects)
data_clean_wk <- tax_get_wk_info_pq(data_clean, n_days = 30)
```

``` r
# View Wikipedia columns
data_clean_wk@tax_table |>
  as.data.frame() |>
  distinct(currentCanonicalSimple, lang, page_views, Order, page_length) |>
  filter(!is.na(currentCanonicalSimple), !is.na(page_views)) |>
  mutate(across(c(page_views, page_length, lang), as.numeric)) |>
  filter(page_views > 0) |>
  mutate(currentCanonicalSimple = factor(currentCanonicalSimple)) |>
  ggplot(aes(
    y = forcats::fct_reorder(currentCanonicalSimple, page_views),
    x = page_views, size = page_length, col = Order
  )) +
  geom_segment(aes(xend = 0, yend = currentCanonicalSimple), linewidth = 1) +
  geom_point() +
  geom_text(aes(label = lang), size = 3, color = "black") +
  scale_x_log10() +
  labs(
    title = "Species salience in public knowledge",
    x = "Number of page views during a month (log10 scale)",
    y = "Taxa (color=Order)",
    size = "Mean page length"
  ) +
  theme_idest()
```

![Lollipop chart showing Wikipedia page views for different taxa on a
log scale. Taxa are ordered by page views on the y-axis. Points are
sized by page length and colored by Order. Text labels show the number
of languages in which each species has a Wikipedia
page.](figures/external-information-unnamed-chunk-3-1.png)

### Multilingual Wikipedia Analysis

Analyze Wikipedia coverage across languages:

🛈

×

**Messages**

``` popup-pre
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data source 207):
#> • TAXREF (id 210): 18 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 207)`.
#> ℹ Getting taxonomic IDs from Wikidata...
#> 
#> ℹ Getting page views from Wikipedia for Stereum ostrea
#> 
#> ■■■■■■■                           20% | ETA:  6s
#> 
#> ℹ Getting page views from Wikipedia for Ossicaulis lachnopus
#> 
#> ■■■■■■■                           20% | ETA:  6s
#> ℹ Getting page views from Wikipedia for Stereum hirsutum
#> 
#> ■■■■■■■                           20% | ETA:  6s
#> ℹ Getting page views from Wikipedia for Basidiodendron eyrei
#> 
#> ■■■■■■■                           20% | ETA:  6s
#> ℹ Getting page views from Wikipedia for Sistotrema oblongisporum
#> 
#> ■■■■■■■                           20% | ETA:  6s
#> ℹ Getting page views from Wikipedia for Fomes fomentarius
#> 
#> ■■■■■■■                           20% | ETA:  6s
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA:  2s
#> 
#> ℹ Getting page views from Wikipedia for Mycena renatii
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA:  2s
#> ℹ Getting page views from Wikipedia for Cerocorticium molare
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA:  2s
#> ℹ Getting page views from Wikipedia for Aporpium canescens
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA:  2s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> 
#> ℹ Getting page views from Wikipedia for Hypochnicium analogum
```

``` r
data_clean_wk2 <- tax_get_wk_info_pq(data_clean,
  languages_pages = c("en", "fr", "de", "es")
)
```

``` r

# Visualize language coverage
wiki_analysis <- data_clean_wk2@tax_table |>
  as.data.frame() |>
  select(currentCanonicalSimple, lang, page_length, page_views) |>
  mutate(across(c(lang, page_length, page_views), as.numeric)) |>
  filter(!is.na(lang)) |>
  distinct()

ggplot(wiki_analysis, aes(
  x = lang, y = log10(page_views + 1),
  size = page_length
)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.2))) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  labs(
    title = "Species salience in public knowledge",
    subtitle = "Page views in 4 Wikipedia languages: en, fr, de and es",
    x = "Number of Wikipedia languages",
    y = "Page views (log10 scale)",
    size = "Mean page length",
    caption = paste(
      sum(wiki_analysis$lang == 0),
      "taxa without a page in these languages share the point at the origin"
    )
  ) +
  theme_idest() +
  ggrepel::geom_text_repel(aes(label = currentCanonicalSimple),
    data = \(d) filter(d, lang > 0),
    size = 3,
    max.overlaps = 10,
    fontface = "italic",
    box.padding = 0.6,
    point.padding = 0.8,
    seed = 1
  )
```

![Scatter plot showing Wikipedia page views (log scale) versus number of
Wikipedia language versions for taxa across four languages (en, fr, de,
es). Points are sized by mean page length and labeled with taxonomic
names.](figures/external-information-unnamed-chunk-4-1.png)

## Species Interactions with GLOBI

### Basic Interaction Data

GLOBI (Global Biotic Interactions) provides data on species interactions
including predation, parasitism, pollination, and more (see
[`rglobi::get_interaction_types()`](https://docs.ropensci.org/rglobi/reference/get_interaction_types.html)
for all available interaction types). Here we will add interaction data
focusing on parasitic and pathogenic relationships.

``` r
# Get interaction data from GLOBI
data_clean_globi <- tax_globi_pq(data_clean,
  interaction_types = c("parasiteOf", "pathogenOf"),
  max_interactions = 100
)

# View interaction columns
head(data_clean_globi@tax_table[, c(
  "nb",
  "target_taxon_name",
  "pathogenOf",
  "parasiteOf"
)])
```

    #> Taxonomy Table:     [6 taxa by 4 taxonomic ranks]:
    #>       nb        target_taxon_name                          pathogenOf      
    #> ASV7  NA        NA                                         NA              
    #> ASV8  NA        NA                                         NA              
    #> ASV12 NA        NA                                         NA              
    #> ASV18 NA        NA                                         NA              
    #> ASV25 NA        NA                                         NA              
    #> ASV26 "1; 1; 1" "Fagus sylvatica; Quercus; Prunus persica" "Prunus persica"
    #>       parasiteOf                
    #> ASV7  NA                        
    #> ASV8  NA                        
    #> ASV12 NA                        
    #> ASV18 NA                        
    #> ASV25 NA                        
    #> ASV26 "Fagus sylvatica; Quercus"

``` r
psmelt(data_clean_globi) |>
  group_by(taxa_name) |>
  summarise(
    Abundance = sum(Abundance),
    nb_inter = mean(map_dbl(nb, ~ sum(as.numeric(unlist(strsplit(.x, "; "))), na.rm = TRUE)), na.rm = TRUE),
    n_host_pathog = mean(map_dbl(pathogenOf, ~ stringr::str_count(.x, ";")), na.rm = TRUE),
    n_host_parasit = mean(map_dbl(parasiteOf, ~ stringr::str_count(.x, ";")), na.rm = TRUE),
    Guild = Guild[1]
  ) |>
  mutate(n_host_parasit = ifelse(is.na(n_host_parasit), 0, n_host_parasit)) |>
  mutate(n_host_pathog = ifelse(is.na(n_host_pathog), 0, n_host_pathog)) |>
  filter(nb_inter > 0) |>
  ggplot(aes(
    y = forcats::fct_reorder(taxa_name, nb_inter),
    x = nb_inter,
    color = Guild,
    size = log10(1 + Abundance)
  )) +
  geom_point() +
  geom_text(aes(label = paste(n_host_pathog, "-", n_host_parasit)),
    size = 2.5, color = "black", nudge_y = 0.2
  ) +
  theme_idest() +
  labs(
    title = "Interactions in GLOBI",
    subtitle = "First and second number indicate the number of verified taxonomic\nentity whose the taxa are respectively pathogen or parasite.",
    x = "Number of interactions",
    y = "Taxa",
    color = "Guild following FunGuild",
    size = "Number of sequences (log10)"
  )
```

![Scatter plot showing the number of interactions in GLOBI for different
fungal taxa. Points are colored by ecological guild and sized by
molecular abundance (log scale). Text labels show the count of pathogen
and parasite host
relationships.](figures/external-information-unnamed-chunk-6-1.png)

### Detailed Interaction Analysis

Get detailed interaction data for further analysis:

``` r
# Get detailed interaction tibble (not added to phyloseq)
detailed_interactions <- tax_globi_pq(data_clean,
  interaction_types = c("parasiteOf", "hasHost", "pathogenOf"),
  max_interactions = 100,
  add_to_phyloseq = FALSE
)

# Ensure all requested interaction types have a column (API may not return all)
for (.icol in c("hasHost", "parasiteOf")) {
  if (!.icol %in% names(detailed_interactions)) {
    detailed_interactions[[.icol]] <- NA_character_
  }
}

# Analyze interaction patterns
interaction_summary <- detailed_interactions |>
  separate_rows(target_taxon_name, nb, sep = ";\\s*", convert = TRUE) |>
  mutate(across(
    all_of(c("hasHost", "parasiteOf")),
    ~ stringr::str_detect(.x, stringr::fixed(target_taxon_name))
  )) |>
  mutate(interaction_type = case_when(
    parasiteOf ~ "parasiteOf",
    hasHost ~ "hasHost",
    .default = "other"
  ))

# Visualize interaction networks
ggplot(interaction_summary, aes(
  x = interaction_type, y = nb,
  fill = interaction_type
)) +
  geom_violin() +
  geom_jitter(col = "grey40", alpha = 0.2, height = 0) +
  labs(
    title = "Species Interaction Diversity",
    x = "Interaction Type",
    y = "Number of Target Taxa"
  ) +
  theme_idest() +
  theme(legend.position = "none")
```

![Violin plot with jittered points showing the distribution of number of
target taxa by interaction type (hasHost, parasiteOf, other). Each
violin is filled by interaction
type.](figures/external-information-unnamed-chunk-7-1.png)

``` r
ggplot(
  interaction_summary,
  aes(x = taxa_name, y = target_taxon_name)
) +
  geom_segment(
    aes(
      x = taxa_name, xend = target_taxon_name,
      y = 0, yend = 1,
      color = interaction_type,
      linewidth = nb
    ),
    alpha = 0.6
  ) +
  geom_point(aes(x = taxa_name, y = 0), size = 3, color = "darkred") +
  geom_point(aes(x = target_taxon_name, y = 1), size = 3, color = "darkgreen") +
  scale_linewidth_continuous(range = c(0.5, 3), name = "Number of interactions") +
  scale_color_viridis_d(name = "Interaction type") +
  theme_minimal() +
  theme(
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    legend.position = "bottom",
    legend.box = "vertical"
  ) +
  coord_flip() +
  labs(title = "Fungal-Plant Interaction Network")
```

![Network diagram showing fungal-plant interactions as segments
connecting fungal taxa (darkred points at bottom) to plant target taxa
(darkgreen points at top). Segments are colored by interaction type and
sized by number of
interactions.](figures/external-information-unnamed-chunk-8-1.png)

``` r
library(ggraph)

edges <- interaction_summary |>
  select(
    from = taxa_name, to = target_taxon_name,
    weight = nb, type = interaction_type
  )

nodes <- data.frame(
  name = unique(c(edges$from, edges$to))
) |>
  mutate(
    node_type = ifelse(name %in% unique(edges$from), "Fungal", "Plant")
  )

graph <- igraph::graph_from_data_frame(edges, directed = FALSE, vertices = nodes)

ggraph(graph, layout = "fr") +
  geom_edge_link(aes(width = weight, color = type), alpha = 0.6) +
  geom_node_point(aes(fill = node_type), size = 5, shape = 21, color = "black") +
  geom_node_label(
    aes(filter = node_type == "Fungal", label = name),
    repel = TRUE, size = 3, fontface = "italic", fill = alpha("white", 0.8), label.size = 0
  ) +
  scale_edge_width_continuous(range = c(0.5, 3), name = "Number of interactions") +
  scale_edge_color_manual(name = "Interaction type", values = c("grey60", "purple", "cyan", "green")) +
  scale_fill_manual(name = "Node", values = c("Plant" = "lightgreen", "Fungal" = "orange")) +
  theme_idest(grid = FALSE, axis_text_size = 0) +
  labs(
    title = "Fungal-Plant Interaction Network",
    y = "",
    x = ""
  )
```

![Network graph using Fruchterman-Reingold layout showing fungal-plant
interaction network. Fungal nodes are shown in orange and plant nodes in
light green. Edges are colored by interaction type and sized by number
of interactions. Only fungal taxa names are
labeled.](figures/external-information-unnamed-chunk-9-1.png)

## Scientific Literature with OpenAlex

### Literature Metrics

Get publication data for your taxa and add it to the previous
wikipedia-enhanced dataset:

🛈⚠

×

**Messages**

``` popup-pre
#> ℹ Fetching OpenAlex works for taxon: Stereum ostrea
#> Fetching OpenAlex ■■■■                              10% |  ETA: 27s
#> ℹ Fetching OpenAlex works for taxon: Ossicaulis lachnopus
#> Fetching OpenAlex ■■■■                              10% |  ETA: 27s
ℹ Fetching OpenAlex works for taxon: Stereum hirsutum
#> Fetching OpenAlex ■■■■                              10% |  ETA: 27s
Fetching OpenAlex ■■■■■■■■■■                        30% |  ETA: 37s
#> ℹ Fetching OpenAlex works for taxon: Basidiodendron eyrei
#> Fetching OpenAlex ■■■■■■■■■■                        30% |  ETA: 37s
Fetching OpenAlex ■■■■■■■■■■■■■                     40% |  ETA: 27s
#> ℹ Fetching OpenAlex works for taxon: Sistotrema oblongisporum
#> Fetching OpenAlex ■■■■■■■■■■■■■                     40% |  ETA: 27s
Fetching OpenAlex ■■■■■■■■■■■■■■■■                  50% |  ETA: 19s
#> ℹ Fetching OpenAlex works for taxon: Fomes fomentarius
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■                  50% |  ETA: 19s
Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■               60% |  ETA: 25s
#> ℹ Fetching OpenAlex works for taxon: Mycena renatii
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■               60% |  ETA: 25s
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■■■■            70% |  ETA: 16s
#> ℹ Fetching OpenAlex works for taxon: Cerocorticium molare
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■■■■            70% |  ETA: 16s
#> ℹ Fetching OpenAlex works for taxon: Aporpium canescens
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■■■■            70% |  ETA: 16s
ℹ Fetching OpenAlex works for taxon: Hypochnicium analogum
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■■■■            70% |  ETA: 16s
```

×

**Warnings**

``` popup-pre
#> Warning: No records found!
#> Warning: No records found!
```

``` r
data_clean_oa <- tax_oa_pq(data_clean_wk)
```

``` r

# The column `list_doi` (all the DOIs of a taxon) is too long to print
head(data_clean_oa@tax_table[, c(
  "n_doi",
  "taxa_name"
)])
```

    #> Taxonomy Table:     [6 taxa by 2 taxonomic ranks]:
    #>       n_doi taxa_name             
    #> ASV7  NA    ""                    
    #> ASV8  " 34" "Stereum ostrea"      
    #> ASV12 NA    ""                    
    #> ASV18 " 34" "Stereum ostrea"      
    #> ASV25 "  4" "Ossicaulis lachnopus"
    #> ASV26 "251" "Stereum hirsutum"

### Research Interest Analysis

Analyze research patterns:

🛈⚠

×

**Messages**

``` popup-pre
#> `geom_smooth()` using formula = 'y ~ x'
```

×

**Warnings**

``` popup-pre
#> Warning: The dot-dot notation (`..eq.label..`) was deprecated in ggplot2 3.4.0.
#> ℹ Please use `after_stat(eq.label)` instead.
#> This warning is displayed once per session.
#> Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
#> generated.
#> Warning: Removed 1 row containing non-finite outside the scale range
#> (`stat_smooth()`).
#> Warning: Removed 1 row containing non-finite outside the scale range
#> (`stat_poly_eq()`).
#> Warning: Removed 3 rows containing missing values or values outside the scale range
#> (`geom_point()`).
#> Warning: Removed 1 row containing missing values or values outside the scale range
#> (`geom_text_repel()`).
```

``` r
data_clean_oa@tax_table |>
  as.data.frame() |>
  select(
    currentCanonicalSimple,
    n_doi,
    n_citation,
    page_views,
    lang,
    Family
  ) |>
  mutate(across(any_of(c("n_doi", "n_citation", "page_views", "lang")), as.numeric)) |>
  distinct(currentCanonicalSimple, .keep_all = TRUE) |>
  ggplot(aes(
    x = log10(n_doi + 1),
    y = log10(page_views + 1)
  )) +
  geom_smooth(method = "lm", se = TRUE) +
  geom_point(aes(size = n_citation / n_doi, color = lang), alpha = 0.6) +
  labs(
    title = "Scientific Interest vs Public Interest",
    x = "Number of Publications (log10)",
    y = "Wikipedia Page Views (log10)",
    size = "Mean nb of citation",
    color = "Wikipedia languages"
  ) +
  ggrepel::geom_text_repel(aes(label = currentCanonicalSimple), size = 3, color = "black", fontface = "italic") +
  theme_idest() +
  ggpmisc::stat_poly_eq(
    aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~")),
    formula = y ~ x,
    parse = TRUE
  )
```

![Scatter plot comparing scientific interest (number of publications,
log scale) to public interest (Wikipedia page views, log scale). Points
are sized by mean citations per publication and colored by number of
Wikipedia languages. A linear regression line with equation and
R-squared value is shown. Taxonomic names are
labeled.](figures/external-information-unnamed-chunk-11-1.png)

## Custom Database Integration

### Fungal Traits Database

Integrate trait databases using
[`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md).
Here we will use a bigger phyloseq object to found more informations in
the mini-trait database. When using true database, you should find more
information, even with less taxa.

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
#> • Total taxa in phyloseq: 1420
#> 
#> • Taxa submitted for verification: 1010
#> 
#> • Genus-level only taxa: 359
#> 
#> • Total matches found: 300
#> 
#> • Synonyms: 16 (including 1 uninomial)
#> 
#> • Accepted names: 284 (including 148 uninomial)
#> 
#> ℹ 148 uninomial accepted name(s) have `currentCanonicalSimple` set to "NA"
#>   (`species_only` = TRUE)
#> ✔ Information from '/tmp/claude-1000/s/311788265095/scratchpad/lib/taxinfo/extdata/fun_trait_mini.csv' (20 columns) found for 22 of the 198 taxonomic names.
```

``` r
data_clean_full <- gna_verifier_pq(data_fungi, data_sources = 210)
```

``` r

# Load fungal traits database
fungal_traits <- system.file("extdata", "fun_trait_mini.csv",
  package = "taxinfo"
)

# Add trait information
data_clean_ft <- tax_info_pq(data_clean_full,
  taxonomic_rank = "genusEpithet",
  file_name = fungal_traits,
  csv_taxonomic_rank = "GENUS",
  col_prefix = "ft_",
  sep = ";"
)
```

``` r

# View trait columns
data_clean_ft@tax_table |>
  as.data.frame() |>
  pull(ft_primary_lifestyle) |>
  table()
```

    #> 
    #>                     animal_parasite        lichenized litter_saprotroph 
    #>                 4                 1                10                24 
    #>      mycoparasite    plant_pathogen   soil_saprotroph        sooty_mold 
    #>                 1                 6                 1                 1 
    #>   wood_saprotroph 
    #>                33

### Example Trait Visualization

Here’s an example of fungal livestyle distribution

![Horizontal bar chart showing fungal lifestyle distribution. Bars are
colored by Guild (e.g., saprotroph, plant pathogen) and ordered by
occurrence (number of samples). Text labels show molecular abundance for
each taxon.](figures/external-information-unnamed-chunk-13-1.png)

### TAXREF Integration

For French taxonomic data, integrate TAXREF:

🛈

×

**Messages**

``` popup-pre
#> ✔ Information from '/tmp/claude-1000/s/311788265095/scratchpad/lib/taxinfo/extdata/TAXREFv18_fungi.csv' (45 columns) found for 10 of the 10 taxonomic names.
```

``` r
# Load TAXREF data (example file)
taxref_file <- system.file("extdata", "TAXREFv18_fungi.csv",
  package = "taxinfo"
)

# Add TAXREF information
data_clean_taxref <- tax_info_pq(data_clean,
  file_name = taxref_file,
  csv_taxonomic_rank = "LB_NOM",
  csv_cols_select = NULL,
  col_prefix = "taxref_"
)
```

⚠

×

**Warnings**

``` popup-pre
#> Warning: Removed 8 rows containing missing values or values outside the scale range
#> (`geom_text()`).
```

``` r
psm <- psmelt(data_clean_taxref) |>
  group_by(currentCanonicalSimple) |>
  mutate(across(everything(), ~ replace(., . == "" | . == "NA", NA))) |>
  filter(!is.na(currentCanonicalSimple)) |>
  summarise(
    taxref_FR = unique(taxref_FR),
    taxref_HABITAT = unique(taxref_HABITAT),
    occurence = sum(Abundance > 0, na.rm = TRUE),
    Abundance = sum(Abundance, na.rm = T),
    Order = unique(taxref_ORDRE),
    taxref_NOM_VERN = unique(taxref_NOM_VERN)
  ) |>
  filter(!is.na(Order))

ggplot(psm, aes(
  x = forcats::fct_reorder(currentCanonicalSimple, occurence),
  y = 1 + occurence,
  fill = Order
)) +
  geom_col() +
  geom_text(
    aes(
      label = currentCanonicalSimple,
      fontface = ifelse(is.na(taxref_FR), "italic", "bold.italic")
    ),
    y = -1, hjust = 1, size = 2.5
  ) +
  geom_text(aes(label = taxref_NOM_VERN, y = 2 + occurence), size = 3, color = "black", hjust = 0) +
  coord_flip() +
  scale_fill_viridis_d() +
  labs(
    title = "Frequences of Taxa with French common names",
    subtitle = "Bold taxa are already known in France (TAXREF).",
    x = "Taxa",
    y = "Number of occurences (samples)"
  ) +
  theme_idest() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.35, 0.05)))
```

![Horizontal bar chart showing number of sample of taxa. Bars are
colored by Order. Taxa known in France (i.e. present in TAXREF) are
shown in bold. French vernacular names are shown as text
labels.](figures/external-information-unnamed-chunk-15-1.png)

## Comprehensive Data Integration

### Multi-Source Enrichment

Combine multiple data sources for comprehensive profiles:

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
#> • Total taxa in phyloseq: 45
#> 
#> • Taxa submitted for verification: 37
#> 
#> • Genus-level only taxa: 2
#> 
#> • Total matches found: 25
#> 
#> • Synonyms: 4 (including 0 uninomial)
#> 
#> • Accepted names: 21 (including 6 uninomial)
#> 
#> ℹ 6 uninomial accepted name(s) have `currentCanonicalSimple` set to "NA"
#>   (`species_only` = TRUE)
#> 
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data sources 13 and 1):
#> • TAXREF (id 210): 36 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 13)`.
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> • Mycena renatii → Mycena renati
#> ℹ Processing GBIF occurrences for Stereum ostrea
#> 
#> ℹ Processing GBIF occurrences for Ossicaulis lachnopus
#> 
#> ■■■■■■                            16% | ETA:  7s
#> 
#> ℹ Processing GBIF occurrences for Stereum hirsutum
#> 
#> ■■■■■■                            16% | ETA:  7s
#> ■■■■■■■                           21% | ETA:  6s
#> 
#> ℹ Processing GBIF occurrences for Basidiodendron eyrei
#> 
#> ■■■■■■■                           21% | ETA:  6s
#> ℹ Processing GBIF occurrences for Sistotrema oblongisporum
#> 
#> ■■■■■■■                           21% | ETA:  6s
#> ℹ Processing GBIF occurrences for Fomes fomentarius
#> 
#> ■■■■■■■                           21% | ETA:  6s
#> ℹ Processing GBIF occurrences for Mycena renati
#> 
#> ■■■■■■■                           21% | ETA:  6s
#> ℹ Processing GBIF occurrences for Cerocorticium molare
#> 
#> ■■■■■■■                           21% | ETA:  6s
#> ■■■■■■■■■■■■■■■                   47% | ETA:  5s
#> 
#> ℹ Processing GBIF occurrences for Aporpium canescens
#> 
#> ■■■■■■■■■■■■■■■                   47% | ETA:  5s
#> ℹ Processing GBIF occurrences for Hypochnicium analogum
#> 
#> ■■■■■■■■■■■■■■■                   47% | ETA:  5s
#> ℹ Processing GBIF occurrences for Hyphoderma roseocremeum
#> 
#> ■■■■■■■■■■■■■■■                   47% | ETA:  5s
#> ℹ Processing GBIF occurrences for Hyphoderma setigerum
#> 
#> ■■■■■■■■■■■■■■■                   47% | ETA:  5s
#> ℹ Processing GBIF occurrences for Trametes versicolor
#> 
#> ■■■■■■■■■■■■■■■                   47% | ETA:  5s
#> ℹ Processing GBIF occurrences for Peniophora versiformis
#> 
#> ■■■■■■■■■■■■■■■                   47% | ETA:  5s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■         79% | ETA:  2s
#> 
#> ℹ Processing GBIF occurrences for Exidia glandulosa
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■         79% | ETA:  2s
#> ℹ Processing GBIF occurrences for Peniophorella pubera
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■         79% | ETA:  2s
#> ℹ Processing GBIF occurrences for Auricularia mesenterica
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■         79% | ETA:  2s
#> ℹ Processing GBIF occurrences for Hericium coralloides
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■         79% | ETA:  2s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> 
#> ℹ Processing GBIF occurrences for Xylodon flaviporus
#> 
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data source 207):
#> • TAXREF (id 210): 36 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 207)`.
#> ℹ Getting taxonomic IDs from Wikidata...
#> 
#> ℹ Getting page views from Wikipedia for Stereum ostrea
#> 
#> ■■■■                              11% | ETA:  1m
#> 
#> ℹ Getting page views from Wikipedia for Ossicaulis lachnopus
#> 
#> ■■■■                              11% | ETA:  1m
#> ■■■■■■                            16% | ETA: 48s
#> 
#> ℹ Getting page views from Wikipedia for Stereum hirsutum
#> 
#> ■■■■■■                            16% | ETA: 48s
#> ■■■■■■■                           21% | ETA:  1m
#> 
#> ℹ Getting page views from Wikipedia for Basidiodendron eyrei
#> 
#> ■■■■■■■                           21% | ETA:  1m
#> ℹ Getting page views from Wikipedia for Sistotrema oblongisporum
#> 
#> ■■■■■■■                           21% | ETA:  1m
#> ■■■■■■■■■■                        32% | ETA:  1m
#> 
#> ℹ Getting page views from Wikipedia for Fomes fomentarius
#> 
#> ■■■■■■■■■■                        32% | ETA:  1m
#> ■■■■■■■■■■■■                      37% | ETA:  2m
#> 
#> ℹ Getting page views from Wikipedia for Mycena renatii
#> 
#> ■■■■■■■■■■■■                      37% | ETA:  2m
#> ℹ Getting page views from Wikipedia for Cerocorticium molare
#> 
#> ■■■■■■■■■■■■                      37% | ETA:  2m
#> ℹ Getting page views from Wikipedia for Aporpium canescens
#> 
#> ■■■■■■■■■■■■                      37% | ETA:  2m
#> ℹ Getting page views from Wikipedia for Hypochnicium analogum
#> 
#> ■■■■■■■■■■■■                      37% | ETA:  2m
#> ℹ Getting page views from Wikipedia for Hyphoderma roseocremeum
#> 
#> ■■■■■■■■■■■■                      37% | ETA:  2m
#> ■■■■■■■■■■■■■■■■■■■■              63% | ETA: 34s
#> 
#> ℹ Getting page views from Wikipedia for Hyphoderma setigerum
#> 
#> ■■■■■■■■■■■■■■■■■■■■              63% | ETA: 34s
#> ■■■■■■■■■■■■■■■■■■■■■■            68% | ETA: 28s
#> 
#> ℹ Getting page views from Wikipedia for Trametes versicolor
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■            68% | ETA: 28s
#> ■■■■■■■■■■■■■■■■■■■■■■■           74% | ETA: 30s
#> 
#> ℹ Getting page views from Wikipedia for Peniophora versiformis
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■           74% | ETA: 30s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■         79% | ETA: 23s
#> 
#> ℹ Getting page views from Wikipedia for Exidia glandulosa
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■         79% | ETA: 23s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■        84% | ETA: 18s
#> 
#> ℹ Getting page views from Wikipedia for Peniophorella pubera
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■        84% | ETA: 18s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■      89% | ETA: 12s
#> 
#> ℹ Getting page views from Wikipedia for Auricularia mesenterica
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■      89% | ETA: 12s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■     95% | ETA:  6s
#> 
#> ℹ Getting page views from Wikipedia for Hericium coralloides
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■     95% | ETA:  6s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> 
#> ℹ Getting page views from Wikipedia for Xylodon flaviporus
#> 
#> ✔ Information from '/tmp/claude-1000/s/311788265095/scratchpad/lib/taxinfo/extdata/TAXREFv18_fungi.csv' (45 columns) found for 19 of the 19 taxonomic names.
```

``` r
# Complete multi-source enrichment
data_fungi_full <- data_fungi_mini |>
  gna_verifier_pq(data_sources = 210) |>
  tax_gbif_occur_pq() |>
  tax_get_wk_info_pq() |>
  tax_oa_pq(count_only = TRUE) |>
  tax_globi_pq(
    interaction_types = c("parasiteOf", "pathogenOf"),
    max_interactions = 20
  ) |>
  tax_info_pq(
    file_name = taxref_file,
    csv_taxonomic_rank = "LB_NOM",
    csv_cols_select = NULL,
    col_prefix = "taxref_"
  )
```

``` r

# View enriched tax_table
data_fungi_full@tax_table[1:3, ]
```

    #> Taxonomy Table:     [3 taxa by 79 taxonomic ranks]:
    #>       Domain  Phylum          Class            Order            
    #> ASV7  "Fungi" "Basidiomycota" "Agaricomycetes" "Russulales"     
    #> ASV8  "Fungi" "Basidiomycota" "Agaricomycetes" "Russulales"     
    #> ASV12 "Fungi" "Basidiomycota" "Agaricomycetes" "Hymenochaetales"
    #>       Family           Genus     Species      Trophic.Mode
    #> ASV7  "Stereaceae"     NA        NA           "Saprotroph"
    #> ASV8  "Stereaceae"     "Stereum" "ostrea"     "Saprotroph"
    #> ASV12 "Schizoporaceae" "Xylodon" "raduloides" "Saprotroph"
    #>       Guild                                  Trait       Confidence.Ranking
    #> ASV7  "Wood Saprotroph-Undefined Saprotroph" "NULL"      "Probable"        
    #> ASV8  "Undefined Saprotroph"                 "White Rot" "Probable"        
    #> ASV12 "Undefined Saprotroph"                 "White Rot" "Probable"        
    #>       Genus_species        currentName                                
    #> ASV7  "NA_NA"              NA                                         
    #> ASV8  "Stereum_ostrea"     "Stereum ostrea (Blume & T.Nees) Fr., 1838"
    #> ASV12 "Xylodon_raduloides" "Xylodon (Pers.) Gray, 1821"               
    #>       currentCanonicalSimple currentCanonicalSimple_dataSourceId
    #> ASV7  NA                     NA                                 
    #> ASV8  "Stereum ostrea"       "210"                              
    #> ASV12 NA                     "210"                              
    #>       currentCanonicalSimple_dataSourceTitleShort genusEpithet specificEpithet
    #> ASV7  NA                                          NA           NA             
    #> ASV8  "TAXREF"                                    "Stereum"    "ostrea"       
    #> ASV12 "TAXREF"                                    "Xylodon"    NA             
    #>       genusSpeciesEpithet namePublishedInYear authorship bracketauthorship
    #> ASV7  NA                  NA                  NA         NA               
    #> ASV8  "Stereum ostrea"    "1838"              "Fr."      "Blume & T.Nees" 
    #> ASV12 NA                  "1821"              "Gray"     "Pers."          
    #>       scientificNameAuthorship Global_occurences lang page_length page_views
    #> ASV7  NA                       NA                NA   NA          NA        
    #> ASV8  "(Blume & T.Nees) Fr."   " 12133"          "10" "4845.200"  " 1620"   
    #> ASV12 "(Pers.) Gray"           NA                NA   NA          NA        
    #>       taxon_id   n_doi  target_taxon_name nb parasiteOf pathogenOf
    #> ASV7  NA         NA     NA                NA NA         NA        
    #> ASV8  "Q2710042" " 138" NA                NA NA         NA        
    #> ASV12 NA         NA     NA                NA NA         NA        
    #>       taxa_name        taxref_LB_NOM    taxref_REGNE taxref_PHYLUM  
    #> ASV7  ""               NA               NA           NA             
    #> ASV8  "Stereum ostrea" "Stereum ostrea" "Fungi"      "Basidiomycota"
    #> ASV12 ""               NA               NA           NA             
    #>       taxref_CLASSE taxref_ORDRE  taxref_FAMILLE taxref_SOUS_FAMILLE
    #> ASV7  NA            NA            NA             NA                 
    #> ASV8  ""            "Polyporales" "Stereaceae"   ""                 
    #> ASV12 NA            NA            NA             NA                 
    #>       taxref_TRIBU taxref_GROUP1_INPN taxref_GROUP2_INPN taxref_GROUP3_INPN
    #> ASV7  NA           NA                 NA                 NA                
    #> ASV8  ""           "Basidiomycètes"   "Autres"           "Autres"          
    #> ASV12 NA           NA                 NA                 NA                
    #>       taxref_CD_NOM taxref_CD_TAXSUP taxref_CD_SUP taxref_CD_REF taxref_CD_BA
    #> ASV7  NA            NA               NA            NA            NA          
    #> ASV8  "900725"      "197988"         "197988"      "900725"      "900727"    
    #> ASV12 NA            NA               NA            NA            NA          
    #>       taxref_RANG taxref_LB_AUTEUR             taxref_NOMENCLATURAL_COMMENT
    #> ASV7  NA          NA                           NA                          
    #> ASV8  "ES"        "(Blume & T.Nees) Fr., 1838" ""                          
    #> ASV12 NA          NA                           NA                          
    #>       taxref_NOM_COMPLET                         
    #> ASV7  NA                                         
    #> ASV8  "Stereum ostrea (Blume & T.Nees) Fr., 1838"
    #> ASV12 NA                                         
    #>       taxref_NOM_COMPLET_HTML                           
    #> ASV7  NA                                                
    #> ASV8  "<i>Stereum ostrea</i> (Blume & T.Nees) Fr., 1838"
    #> ASV12 NA                                                
    #>       taxref_NOM_VALIDE                           taxref_NOM_VERN
    #> ASV7  NA                                          NA             
    #> ASV8  "Stereum ostrea (Blume & T.Nees) Fr., 1838" ""             
    #> ASV12 NA                                          NA             
    #>       taxref_NOM_VERN_ENG taxref_HABITAT taxref_FR taxref_GF taxref_MAR
    #> ASV7  NA                  NA             NA        NA        NA        
    #> ASV8  ""                  "3"            ""        ""        "D"       
    #> ASV12 NA                  NA             NA        NA        NA        
    #>       taxref_GUA taxref_SM taxref_SB taxref_SPM taxref_MAY taxref_EPA
    #> ASV7  NA         NA        NA        NA         NA         NA        
    #> ASV8  "D"        ""        ""        ""         ""         ""        
    #> ASV12 NA         NA        NA        NA         NA         NA        
    #>       taxref_REU taxref_SA taxref_TA taxref_TAAF taxref_PF taxref_NC taxref_WF
    #> ASV7  NA         NA        NA        NA          NA        NA        NA       
    #> ASV8  ""         ""        ""        ""          ""        "P"       ""       
    #> ASV12 NA         NA        NA        NA          NA        NA        NA       
    #>       taxref_CLI taxref_URL                                     
    #> ASV7  NA         NA                                             
    #> ASV8  ""         "https://taxref.mnhn.fr/taxref-web/taxa/900725"
    #> ASV12 NA         NA                                             
    #>       taxref_URL_INPN                             taxref_NOM_VALIDE_SIMPLE
    #> ASV7  NA                                          NA                      
    #> ASV8  "https://inpn.mnhn.fr/espece/cd_nom/900725" "Stereum ostrea"        
    #> ASV12 NA                                          NA

### Data Quality Assessment

Assess information completeness across sources:

``` r
# A count of 0 (no occurrence, no Wikipedia page, no publication) is not data
has_data <- \(x) !is.na(x) & as.numeric(x) > 0

# Calculate information completeness
completeness_analysis <- data_fungi_full@tax_table |>
  as.data.frame() |>
  summarise(
    gbif = 100 * mean(has_data(Global_occurences)),
    wikipedia = 100 * mean(has_data(lang)),
    globi = 100 * mean(!is.na(nb)),
    taxref = 100 * mean(!is.na(taxref_CD_NOM)),
    openalex = 100 * mean(has_data(n_doi))
  ) |>
  tidyr::pivot_longer(everything(), names_to = "data_source", values_to = "completeness")
```

``` r
# Visualize data completeness
ggplot(completeness_analysis, aes(
  x = reorder(data_source, completeness),
  y = completeness, fill = data_source
)) +
  geom_col() +
  geom_hline(yintercept = 100) +
  coord_flip() +
  geom_label(aes(label = paste0(round(completeness, 1), "%"), y = completeness / 2), hjust = 0.5, col = "black", fill = rgb(1, 1, 1, 0.5)) +
  scale_fill_viridis_d() +
  labs(
    title = "Data Source Completeness",
    x = "Data Source",
    y = "Percentage of Taxa with Data"
  ) +
  theme_idest() +
  ylim(c(0, 100)) +
  theme(legend.position = "none")
```

![Horizontal bar chart showing data completeness percentages for
different external data sources (GBIF, Wikipedia, GLOBI, TAXREF,
OpenAlex). Each bar shows the percentage of taxa with available data
from that source, with percentage labels in the middle of each
bar.](figures/external-information-unnamed-chunk-18-1.png)

### Integration Visualization

Create comprehensive visualization of integrated data:

⚠

×

**Warnings**

``` popup-pre
#> Warning: There was 1 warning in `mutate()`.
#> ℹ In argument: `globi_nb_interactions = as.numeric(nb)`.
#> Caused by warning:
#> ! NAs introduits lors de la conversion automatique
#> Warning: Removed 1 row containing missing values or values outside the scale range
#> (`geom_point()`).
#> Warning: Removed 1 row containing missing values or values outside the scale range
#> (`geom_text_repel()`).
```

``` r
# Prepare data for visualization
viz_data <- data_fungi_full@tax_table |>
  as.data.frame() |>
  mutate(taxref_FR = tidyr::replace_na(taxref_FR, "")) |>
  mutate(
    Global_occurences = as.numeric(Global_occurences),
    wk_sum_page_views = as.numeric(page_views),
    globi_nb_interactions = as.numeric(nb),
    oa_n_doi = as.numeric(n_doi),
    taxref = taxref_FR != ""
  ) |>
  filter(!is.na(Global_occurences) | is.na(wk_sum_page_views)) |>
  distinct(currentCanonicalSimple, .keep_all = TRUE)
```

``` r

# Multi-dimensional visualization
ggplot(viz_data, aes(
  x = log10(Global_occurences + 1),
  y = log10(wk_sum_page_views + 1)
)) +
  geom_point(
    aes(
      size = log10(1 + as.numeric(oa_n_doi)),
      shape = taxref,
      color = Order
    ),
    alpha = 0.8
  ) +
  scale_shape_manual(values = c(17, 16), name = "Presence in France") +
  scale_color_viridis_d(name = "Order") +
  labs(
    title = "Integrated Taxonomic Information",
    subtitle = "GBIF occurrences, Wikipedia popularity, interactions, and traits",
    x = "GBIF Occurrences (log10)",
    y = "Wikipedia Page Views (log10)",
    size = "Publications (log10)"
  ) +
  ggrepel::geom_text_repel(aes(label = currentCanonicalSimple), size = 3, fontface = "italic", box.padding = 0.4, min.segment.length = 0, force = 3, seed = 1, max.overlaps = Inf) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.12))) +
  guides(color = guide_legend(override.aes = list(size = 3))) +
  theme_idest() +
  theme(
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.9, "line"),
    legend.spacing.y = unit(0.2, "line")
  )
```

![Scatter plot showing GBIF occurrences (x-axis, log scale) versus
Wikipedia page views (y-axis, log scale). Points are colored by Order,
shaped by presence in France (TAXREF), and sized by number of
publications (log
scale).](figures/external-information-unnamed-chunk-19-1.png)

### Knowledge Gap Identification

Identify taxa with limited information:

``` r
# Identify knowledge gaps
knowledge_gaps <- data_fungi_full@tax_table |>
  as.data.frame() |>
  select(Global_occurences, lang, nb, taxref_CD_NOM, n_doi, currentCanonicalSimple) |>
  mutate(
    gbif_info = has_data(Global_occurences),
    wk_info = has_data(lang),
    oa_info = has_data(n_doi),
    taxref_info = (!is.na(taxref_CD_NOM) | taxref_CD_NOM == "NA"),
    globi_info = (!is.na(nb))
  ) |>
  mutate(taxref_info = ifelse(is.na(taxref_info), FALSE, taxref_info)) |>
  mutate(
    info_score = gbif_info + wk_info + oa_info + taxref_info + globi_info
  ) |>
  arrange(info_score)

# Number of available sources of information per taxa (ASV here)
knowledge_gaps |>
  pull(info_score) |>
  table()
```

    #> 
    #>  0  2  3  4  5 
    #> 17  2  2 14 10

``` r


# Number of available sources of information per taxonomic names (current canonical simple)
knowledge_gaps |>
  distinct(currentCanonicalSimple, .keep_all = TRUE) |>
  pull(info_score) |>
  table()
```

    #> 
    #> 0 2 3 4 5 
    #> 1 2 2 9 6

``` r

# Poorly knowns taxonomic names (current canonical simple)
knowledge_gaps |>
  distinct(currentCanonicalSimple, .keep_all = TRUE) |>
  filter(info_score <= 2) |>
  pull(currentCanonicalSimple)
```

    #> [1] NA                     "Mycena renatii"       "Cerocorticium molare"

``` r
knowledge_gaps |>
  distinct(currentCanonicalSimple, .keep_all = TRUE) |>
  filter(!is.na(currentCanonicalSimple)) |>
  ComplexUpset::upset(
    intersect = c("gbif_info", "wk_info", "oa_info", "taxref_info", "globi_info"),
    keep_empty_groups = TRUE,
    wrap = TRUE, set_sizes = F
  ) +
  labs(
    title = "Knowledge Gaps Across Data Sources",
    subtitle = "Number of taxa names with available data from each source and their intersections"
  ) + theme_idest()
```

![UpSet plot showing intersections of data availability across five
information sources (GBIF, Wikipedia, OpenAlex, TAXREF, GLOBI).
Horizontal bars show the size of each data source, and vertical bars
show the size of unique combinations of sources for different
taxa.](figures/external-information-unnamed-chunk-21-1.png)

## Best Practices

When integrating external data, consider the following best practices:

1.  **Taxonomic matching**: Ensure consistent naming across sources

2.  **Data validation**: Check for outliers or errors

3.  **Missing data**: Handle NAs appropriately in analyses

4.  **Documentation**: Keep track of data sources and versions

This comprehensive approach to external data integration transforms
basic taxonomic lists into rich, multi-dimensional datasets suitable for
advanced ecological analyses.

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
    #>  [1] ggraph_2.2.2            lubridate_1.9.5         forcats_1.0.1          
    #>  [4] stringr_1.6.0           purrr_1.2.2             readr_2.2.0            
    #>  [7] tidyr_1.3.2             tibble_3.3.1            tidyverse_2.0.0        
    #> [10] taxinfo_0.5.0.9000      MiscMetabar_0.19.0.9000 dplyr_1.2.1            
    #> [13] ggplot2_4.0.4           phyloseq_1.56.0        
    #> 
    #> loaded via a namespace (and not attached):
    #>   [1] Rdpack_2.6.6        bitops_1.1-0        polynom_1.4-1      
    #>   [4] gridExtra_2.3.1     permute_0.10-1      rlang_1.3.0        
    #>   [7] magrittr_2.0.5      ade4_1.7-24         otel_0.3.0         
    #>  [10] compiler_4.6.1      mgcv_1.9-5          openalexR_3.1.2    
    #>  [13] systemfonts_1.3.4   vctrs_0.7.3         reshape2_1.4.5     
    #>  [16] quantreg_6.1        rgbif_3.9.0         httpcode_0.3.0     
    #>  [19] fastmap_1.2.0       pkgconfig_2.0.3     crayon_1.5.3       
    #>  [22] taxize_0.10.1       XVector_0.52.0      labeling_0.4.3     
    #>  [25] tzdb_0.5.0          MatrixModels_0.5-4  bit_4.6.0          
    #>  [28] xfun_0.63           cachem_1.1.0        jsonlite_2.0.0     
    #>  [31] biomformat_1.40.0   tweenr_2.0.3        parallel_4.6.1     
    #>  [34] cluster_2.1.8.3     R6_2.6.1            stringi_1.8.9      
    #>  [37] RColorBrewer_1.1-3  ComplexUpset_1.3.3  Rcpp_1.1.2         
    #>  [40] Seqinfo_1.2.0       iterators_1.0.14    knitr_1.52         
    #>  [43] zoo_1.9-1           triebeard_0.4.1     IRanges_2.46.0     
    #>  [46] Matrix_1.7-6        splines_4.6.1       igraph_2.3.4       
    #>  [49] timechange_0.4.0    tidyselect_1.2.1    viridis_0.6.5      
    #>  [52] vegan_2.7-8         codetools_0.2-20    curl_8.2.0         
    #>  [55] lattice_0.23-1      plyr_1.8.9          Biobase_2.72.0     
    #>  [58] withr_3.0.3         S7_1.0.0            evaluate_1.0.5     
    #>  [61] ggpp_0.6.1          survival_3.8-13     polyclip_1.10-7    
    #>  [64] RcppParallel_6.2.1  xml2_1.6.0          Biostrings_2.80.2  
    #>  [67] confintr_1.0.2      pillar_1.11.1       WikipediR_1.7.1    
    #>  [70] whisker_0.4.1       foreach_1.5.2       stats4_4.6.1       
    #>  [73] generics_0.1.4      vroom_1.7.1         RCurl_1.98-1.20    
    #>  [76] S4Vectors_0.50.3    hms_1.1.4           scales_1.4.0       
    #>  [79] glue_1.8.1          lazyeval_0.2.3      tools_4.6.1        
    #>  [82] ggpmisc_1.0.0       data.table_1.18.6.1 SparseM_1.84-2     
    #>  [85] divent_0.6-0        graphlayouts_1.3.0  tidygraph_1.3.1    
    #>  [88] grid_4.6.1          ape_5.8-1           rbibutils_2.4.1    
    #>  [91] urltools_1.7.3.1    colorspace_2.1-4    patchwork_1.3.2    
    #>  [94] nlme_3.1-172        ggforce_0.6.0       cli_3.6.6          
    #>  [97] wikitaxa_0.5.0      viridisLite_0.4.3   gtable_0.3.6       
    #> [100] oai_0.4.0           digest_0.6.39       BiocGenerics_0.58.1
    #> [103] rglobi_0.3.6        ggrepel_0.9.8       crul_1.6.0         
    #> [106] farver_2.1.2        memoise_2.0.1       multtest_2.68.0    
    #> [109] lifecycle_1.0.5     httr_1.4.9          bit64_4.8.6        
    #> [112] MASS_7.3-66
