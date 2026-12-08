# Getting Started with taxinfo: Augment phyloseq Objects with Taxonomic Information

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
```

``` r
library(taxinfo)
```

``` r
library(purrr)
```

## Overview

The **taxinfo** package provides comprehensive tools for augmenting
phyloseq objects with taxonomic-based information from various external
data sources. This vignette provides a big picture overview of the
package’s capabilities and workflow. A large part of ASV or OTUs,
hereafter referred to as `taxa`, obtained from metabarcoding studies are
often not identified at the species level. But those taxa with a genus
or species level identification can still be enriched with valuable
information from various databases. The **taxinfo** package allows you
to easily integrate such information into your phyloseq objects.
**Taxinfo** also create a body of evidence for the presence of a species
in your samples by testing the likelihood of each taxon being present.

## Key Features

**taxinfo** integrates with multiple authoritative data sources to
enrich your taxonomic data:

- **🔍 Scientific Names Verification**: Verify and standardize taxonomic
  names using Global Names Architecture
- **🌍 Biodiversity Data**: Access GBIF occurrence data and species
  interactions from GLOBI  
- **📚 Knowledge Integration**: Retrieve Wikipedia data and scientific
  literature from OpenAlex
- **🗺️ Geographic Analysis**: Analyze biogeographic ranges and create
  distribution maps

## Main Data Sources

| Source         | Description                                                                | Key Functions                                                                                                                                                                                    |
|----------------|----------------------------------------------------------------------------|--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| **GBIF**       | Global biodiversity occurrence data                                        | [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md), [`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md) |
| **Wikipedia**  | Encyclopedia data and page statistics                                      | [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md)                                                                                               |
| **GLOBI**      | Species interaction networks                                               | [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md)                                                                                                           |
| **OpenAlex**   | Scientific literature database                                             | [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md)                                                                                                                 |
| **GNA**        | Global Names Architecture for name verification                            | [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)                                                                                                     |
| **Custom CSV** | Any database in CSV format with a column documenting Taxonomic information | [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)                                                                                                             |

## Basic Workflow

### Step 1: Load Example Data

``` r
# Load example fungal data from MiscMetabar
data("data_fungi_mini", package = "MiscMetabar")

# Check the structure
data_fungi_mini
```

    #> phyloseq-class experiment-level object
    #> otu_table()   OTU Table:         [ 45 taxa and 137 samples ]
    #> sample_data() Sample Data:       [ 137 samples by 7 sample variables ]
    #> tax_table()   Taxonomy Table:    [ 45 taxa by 12 taxonomic ranks ]
    #> refseq()      DNAStringSet:      [ 45 reference sequences ]

### Step 2: Verify and Clean Taxonomic Names

The first step is typically to verify and standardize taxonomic names
using the Global Names Architecture:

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
# Keep only first 20 taxa for speed
data_clean <- prune_taxa(taxa = taxa_names(data_fungi_mini)[1:20], data_fungi_mini) |>
  gna_verifier_pq(data_sources = 210)
```

``` r

# View the enhanced taxonomic table
head(data_clean@tax_table)
```

    #> Taxonomy Table:     [6 taxa by 24 taxonomic ranks]:
    #>       Domain  Phylum          Class            Order            
    #> ASV7  "Fungi" "Basidiomycota" "Agaricomycetes" "Russulales"     
    #> ASV8  "Fungi" "Basidiomycota" "Agaricomycetes" "Russulales"     
    #> ASV12 "Fungi" "Basidiomycota" "Agaricomycetes" "Hymenochaetales"
    #> ASV18 "Fungi" "Basidiomycota" "Agaricomycetes" "Russulales"     
    #> ASV25 "Fungi" "Basidiomycota" "Agaricomycetes" "Agaricales"     
    #> ASV26 "Fungi" "Basidiomycota" "Agaricomycetes" "Russulales"     
    #>       Family           Genus        Species      Trophic.Mode
    #> ASV7  "Stereaceae"     NA           NA           "Saprotroph"
    #> ASV8  "Stereaceae"     "Stereum"    "ostrea"     "Saprotroph"
    #> ASV12 "Schizoporaceae" "Xylodon"    "raduloides" "Saprotroph"
    #> ASV18 "Stereaceae"     "Stereum"    "ostrea"     "Saprotroph"
    #> ASV25 "Lyophyllaceae"  "Ossicaulis" "lachnopus"  "Saprotroph"
    #> ASV26 "Stereaceae"     "Stereum"    "hirsutum"   "Saprotroph"
    #>       Guild                                  Trait       Confidence.Ranking
    #> ASV7  "Wood Saprotroph-Undefined Saprotroph" "NULL"      "Probable"        
    #> ASV8  "Undefined Saprotroph"                 "White Rot" "Probable"        
    #> ASV12 "Undefined Saprotroph"                 "White Rot" "Probable"        
    #> ASV18 "Undefined Saprotroph"                 "White Rot" "Probable"        
    #> ASV25 "Wood Saprotroph"                      "Brown Rot" "Probable"        
    #> ASV26 "Undefined Saprotroph"                 "White Rot" "Probable"        
    #>       Genus_species          currentName                                
    #> ASV7  "NA_NA"                NA                                         
    #> ASV8  "Stereum_ostrea"       "Stereum ostrea (Blume & T.Nees) Fr., 1838"
    #> ASV12 "Xylodon_raduloides"   "Xylodon (Pers.) Gray, 1821"               
    #> ASV18 "Stereum_ostrea"       "Stereum ostrea (Blume & T.Nees) Fr., 1838"
    #> ASV25 "Ossicaulis_lachnopus" "Ossicaulis lachnopus (Fr.) Contu, 2000"   
    #> ASV26 "Stereum_hirsutum"     "Stereum hirsutum (Willd.) Pers., 1800"    
    #>       currentCanonicalSimple currentCanonicalSimple_dataSourceId
    #> ASV7  NA                     NA                                 
    #> ASV8  "Stereum ostrea"       "210"                              
    #> ASV12 NA                     "210"                              
    #> ASV18 "Stereum ostrea"       "210"                              
    #> ASV25 "Ossicaulis lachnopus" "210"                              
    #> ASV26 "Stereum hirsutum"     "210"                              
    #>       currentCanonicalSimple_dataSourceTitleShort genusEpithet specificEpithet
    #> ASV7  NA                                          NA           NA             
    #> ASV8  "TAXREF"                                    "Stereum"    "ostrea"       
    #> ASV12 "TAXREF"                                    "Xylodon"    NA             
    #> ASV18 "TAXREF"                                    "Stereum"    "ostrea"       
    #> ASV25 "TAXREF"                                    "Ossicaulis" "lachnopus"    
    #> ASV26 "TAXREF"                                    "Stereum"    "hirsutum"     
    #>       genusSpeciesEpithet    namePublishedInYear authorship bracketauthorship
    #> ASV7  NA                     NA                  NA         NA               
    #> ASV8  "Stereum ostrea"       "1838"              "Fr."      "Blume & T.Nees" 
    #> ASV12 NA                     "1821"              "Gray"     "Pers."          
    #> ASV18 "Stereum ostrea"       "1838"              "Fr."      "Blume & T.Nees" 
    #> ASV25 "Ossicaulis lachnopus" "2000"              "Contu"    "Fr."            
    #> ASV26 "Stereum hirsutum"     "1800"              "Pers."    "Willd."         
    #>       scientificNameAuthorship taxa_name             
    #> ASV7  NA                       ""                    
    #> ASV8  "(Blume & T.Nees) Fr."   "Stereum ostrea"      
    #> ASV12 "(Pers.) Gray"           "Xylodon raduloides"  
    #> ASV18 "(Blume & T.Nees) Fr."   "Stereum ostrea"      
    #> ASV25 "(Fr.) Contu"            "Ossicaulis lachnopus"
    #> ASV26 "(Willd.) Pers."         "Stereum hirsutum"

This adds standardized columns: - `taxa_name`: Original name submitted -
`currentName`: Current accepted name with authorities  
- `currentCanonicalSimple`: Clean accepted name without authorities -
`specificEpithet` : Accepted name at species level or NA - `genus` :
Accepted name at Genus level or NA

You can also output only the verified names with more information on the
matching algorithm results as a tibble by setting
`add_to_phyloseq = FALSE`.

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
#> • Taxa submitted for verification: 26
#> 
#> • Total matches found: 25
#> 
#> • Synonyms: 4 (including 0 uninomial)
#> 
#> • Accepted names: 21 (including 6 uninomial)
#> 
#> ℹ 6 uninomial accepted name(s) have `currentCanonicalSimple` set to "NA"
#>   (`species_only` = TRUE)
```

``` r
df <- gna_verifier_pq(data_fungi_mini,
  data_sources = 210,
  add_to_phyloseq = FALSE
)
```

``` r
glimpse(df)
```

    #> Rows: 26
    #> Columns: 13
    #> $ submittedName                               <chr> "Stereum ostrea", "Xylodon…
    #> $ currentName                                 <chr> "Stereum ostrea (Blume & T…
    #> $ currentCanonicalSimple                      <chr> "Stereum ostrea", NA, "Oss…
    #> $ currentCanonicalSimple_dataSourceId         <chr> "210", "210", "210", "210"…
    #> $ currentCanonicalSimple_dataSourceTitleShort <chr> "TAXREF", "TAXREF", "TAXRE…
    #> $ genusEpithet                                <chr> "Stereum", "Xylodon", "Oss…
    #> $ specificEpithet                             <chr> "ostrea", NA, "lachnopus",…
    #> $ genusSpeciesEpithet                         <chr> "Stereum ostrea", NA, "Oss…
    #> $ namePublishedInYear                         <chr> "1838", "1821", "2000", "1…
    #> $ authorship                                  <chr> "Fr.", "Gray", "Contu", "P…
    #> $ bracketauthorship                           <chr> "Blume & T.Nees", "Pers.",…
    #> $ scientificNameAuthorship                    <chr> "(Blume & T.Nees) Fr.", "(…
    #> $ taxa_names_in_phyloseq                      <chr> "Stereum ostrea", "Xylodon…

### Step 3: Add Biodiversity Information

Once names are verified, you can enrich your data with various sources:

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
#> ■■■■■■■                           20% | ETA:  7s
#> 
#> ℹ Processing GBIF occurrences for Ossicaulis lachnopus
#> 
#> ■■■■■■■                           20% | ETA:  7s
#> ■■■■■■■■■■                        30% | ETA:  5s
#> 
#> ℹ Processing GBIF occurrences for Stereum hirsutum
#> 
#> ■■■■■■■■■■                        30% | ETA:  5s
#> ℹ Processing GBIF occurrences for Basidiodendron eyrei
#> 
#> ■■■■■■■■■■                        30% | ETA:  5s
#> ℹ Processing GBIF occurrences for Sistotrema oblongisporum
#> 
#> ■■■■■■■■■■                        30% | ETA:  5s
#> ℹ Processing GBIF occurrences for Fomes fomentarius
#> 
#> ■■■■■■■■■■                        30% | ETA:  5s
#> ℹ Processing GBIF occurrences for Mycena renati
#> 
#> ■■■■■■■■■■                        30% | ETA:  5s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■         80% | ETA:  1s
#> 
#> ℹ Processing GBIF occurrences for Cerocorticium molare
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■         80% | ETA:  1s
#> ℹ Processing GBIF occurrences for Aporpium canescens
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■         80% | ETA:  1s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> 
#> ℹ Processing GBIF occurrences for Hypochnicium analogum
#> 
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data source 207):
#> • TAXREF (id 210): 18 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 207)`.
#> ℹ Getting taxonomic IDs from Wikidata...
#> 
#> ! Wikidata API busy for "Fomes fomentarius", retrying in 2s (attempt 1/3)...
#> 
#> ! Wikidata API busy for "Mycena renatii", retrying in 2s (attempt 1/3)...
#> 
#> ! Wikidata API busy for "Aporpium canescens", retrying in 2s (attempt 1/3)...
#> 
#> ℹ Getting page views from Wikipedia for Stereum ostrea
#> 
#> ■■■■■■■                           20% | ETA: 23s
#> 
#> ℹ Getting page views from Wikipedia for Ossicaulis lachnopus
#> 
#> ■■■■■■■                           20% | ETA: 23s
#> ■■■■■■■■■■                        30% | ETA: 19s
#> 
#> ℹ Getting page views from Wikipedia for Stereum hirsutum
#> 
#> ■■■■■■■■■■                        30% | ETA: 19s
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
#> 
#> ℹ Fetching OpenAlex works for taxon: Stereum ostrea
#> 
#> Fetching OpenAlex ■■■■                              10% |  ETA: 33s
#> 
#> ℹ Fetching OpenAlex works for taxon: Ossicaulis lachnopus
#> 
#> Fetching OpenAlex ■■■■                              10% |  ETA: 33s
#> ℹ Fetching OpenAlex works for taxon: Stereum hirsutum
#> 
#> Fetching OpenAlex ■■■■                              10% |  ETA: 33s
#> Fetching OpenAlex ■■■■■■■■■■                        30% |  ETA: 39s
#> 
#> ℹ Fetching OpenAlex works for taxon: Basidiodendron eyrei
#> 
#> Fetching OpenAlex ■■■■■■■■■■                        30% |  ETA: 39s
#> ℹ Fetching OpenAlex works for taxon: Sistotrema oblongisporum
#> 
#> Fetching OpenAlex ■■■■■■■■■■                        30% |  ETA: 39s
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■                  50% |  ETA: 20s
#> 
#> ℹ Fetching OpenAlex works for taxon: Fomes fomentarius
#> 
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■                  50% |  ETA: 20s
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■               60% |  ETA: 27s
#> 
#> ℹ Fetching OpenAlex works for taxon: Mycena renatii
#> 
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■               60% |  ETA: 27s
#> ℹ Fetching OpenAlex works for taxon: Cerocorticium molare
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■               60% |  ETA: 27s
#> ℹ Fetching OpenAlex works for taxon: Aporpium canescens
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■               60% |  ETA: 27s
Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■■■■■■■■■■      90% |  ETA:  5s
#> ℹ Fetching OpenAlex works for taxon: Hypochnicium analogum
#> Fetching OpenAlex ■■■■■■■■■■■■■■■■■■■■■■■■■■■■      90% |  ETA:  5s
```

×

**Warnings**

``` popup-pre
#> Warning: No records found!
#> Warning: No records found!
```

``` r
data_enriched <- data_clean |>
  # Add GBIF occurrence data (add_to_phyloseq defaults to TRUE for phyloseq objects)
  tax_gbif_occur_pq() |>
  # Add species interaction data from GLOBI
  tax_globi_pq(interaction_types = "hasHost") |>
  # Add Wikipedia information
  tax_get_wk_info_pq() |>
  # Add OpenAlex publication data
  tax_oa_pq()
```

``` r

print(paste("The enriched taxonomic table now has the following new columns: ", paste(colnames(data_enriched@tax_table)[!colnames(data_enriched@tax_table) %in% colnames(data_clean@tax_table)], collapse = ", ")))
```

    #> [1] "The enriched taxonomic table now has the following new columns:  Global_occurences, target_taxon_name, nb, hasHost, lang, page_length, page_views, taxon_id, n_doi, list_doi, n_citation, list_keywords"

🛈⚠

×

**Messages**

``` popup-pre
#> Scale for size is already present.
#> Adding another scale for size, which will replace the existing scale.
```

×

**Warnings**

``` popup-pre
#> Warning: `theme_idest()` was deprecated in taxinfo 0.2.0.
#> ℹ Please use `ggplotpq::theme_idest()` instead.
#> This warning is displayed once per session.
#> Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
#> generated.
#> Warning: Removed 4 rows containing missing values or values outside the scale range
#> (`geom_text()`).
```

``` r
# todo add a title and add openalex information on the plot
psm <- psmelt(data_enriched) |>
  mutate(nb_num = map_dbl(nb, ~ sum(as.numeric(unlist(strsplit(.x, "; "))), na.rm = TRUE))) |>
  mutate(Quercus_interaction = map_dbl(target_taxon_name, ~ grepl("Quercus", .x))) |>
  filter(!is.na(taxa_name) & !taxa_name %in% c("", "NA")) |>
  group_by(taxa_name) |>
  summarise(
    Abundance = sum(Abundance),
    page_views = mean(as.numeric(page_views), na.rm = TRUE),
    Guild = unique(Guild),
    nb_num = mean(nb_num, na.rm = TRUE),
    n_doi = as.numeric(unique(n_doi)),
    Quercus_interaction = unique(Quercus_interaction)
  ) |>
  mutate(page_views = ifelse(is.na(page_views) | page_views == 0, NA, page_views)) |>
  mutate(n_doi = ifelse(is.na(n_doi), 0, n_doi)) |>
  mutate(taxa_name_italic = map_chr(taxa_name, ~ ifelse(length(strsplit(.x, " ")[[1]]) == 2,
    paste0("italic('", .x, "')"),
    .x
  )))
psm
```

    #> # A tibble: 10 × 8
    #>    taxa_name         Abundance page_views Guild nb_num n_doi Quercus_interaction
    #>    <chr>                 <dbl>      <dbl> <chr>  <dbl> <dbl>               <dbl>
    #>  1 Aporpium canesce…     10784         NA Unde…      0     1                   0
    #>  2 Basidiodendron e…     19661        146 Unde…     52     6                   1
    #>  3 Cerocorticium mo…     10878         NA Unde…      0     0                   0
    #>  4 Fomes fomentarius     25336      23978 Wood…    175   514                   1
    #>  5 Hypochnicium ana…     10178         NA Unde…      0     1                   0
    #>  6 Mycena renatii        12922         NA Leaf…      0     0                   0
    #>  7 Ossicaulis lachn…     33792         62 Wood…      0     4                   0
    #>  8 Sistotrema oblon…     16933        131 Ecto…      6     2                   1
    #>  9 Stereum hirsutum      20660       3069 Unde…    367   251                   1
    #> 10 Stereum ostrea        74225       1620 Unde…    105    34                   1
    #> # ℹ 1 more variable: taxa_name_italic <chr>

``` r

ggplot(psm, aes(
  y = forcats::fct_reorder(taxa_name, Abundance),
  x = log10(1 + Abundance),
  size = n_doi,
  color = Guild,
  shape = Quercus_interaction == 0
)) +
  geom_point() +
  geom_text(aes(label = page_views), size = 2.5, color = "black", nudge_x = 0.07) +
  scale_size_continuous(name = "Number of publications") +
  xlab("Molecular abundance (log10 scale)") +
  ylab("Taxa") +
  scale_y_discrete(labels = parse(text = psm$taxa_name_italic)) +
  theme_idest(plot_title_size = 12, subtitle_size = 9, axis_text_family = "mono", axis_text_size = 8) +
  theme(
    legend.text = element_text(size = 8),
    legend.key.size = unit(1, "line")
  ) +
  scale_size(range = c(2, 6)) +
  labs(
    title = "Number of sequences for each taxa.",
    subtitle = stringr::str_wrap("Color of points indicates the ecological guild. Shape indicates if the taxon is hosted by Quercus species in GLOBI. The number on the right of each point indicates the number of wikipedia page views on the last 30 days.", width = 112)
  )
```

![Scatter plot showing molecular abundance (log10 scale) on the x-axis
and taxa names on the y-axis. Points are colored by ecological guild,
sized by number of publications, and shaped indicate the interaction
with Quercus species. Wikipedia page view counts are displayed as text
labels next to each
point.](figures/getting-started-unnamed-chunk-6-1.png)

plot of chunk unnamed-chunk-6

## Using Taxnames Instead of Phyloseq Objects

Most functions in **taxinfo** can work with either a phyloseq object or
a vector of taxonomic names. This is useful when you want to query
information for specific taxa without having a phyloseq object:

🛈

×

**Messages**

``` popup-pre
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> •  →
#> ℹ Processing GBIF occurrences for Amanita muscaria
#> 
#> ℹ Processing GBIF occurrences for Boletus edulis
#> 
#> ℹ Processing GBIF occurrences for Cantharellus cibarius
#> ℹ Getting taxonomic IDs from Wikidata...
#> ℹ Getting page views from Wikipedia for Amanita muscaria
#> ■■■■■■■■■■■■■■■■■■■■■             67% | ETA: 23s
#> ℹ Getting page views from Wikipedia for Boletus edulis
#> ■■■■■■■■■■■■■■■■■■■■■             67% | ETA: 23s
■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> ℹ Getting page views from Wikipedia for Cantharellus cibarius
```

``` r
# Using taxnames parameter - returns a tibble
taxa_to_query <- c("Amanita muscaria", "Boletus edulis", "Cantharellus cibarius")

# Get GBIF occurrence data for specific taxa
gbif_data <- tax_gbif_occur_pq(taxnames = taxa_to_query)
```

``` r
head(gbif_data)
```

    #> # A tibble: 3 × 2
    #>   Global_occurences query_name           
    #>               <int> <chr>                
    #> 1            350153 Amanita muscaria     
    #> 2             84800 Boletus edulis       
    #> 3             76675 Cantharellus cibarius

``` r

# Get Wikipedia information
wiki_data <- tax_get_wk_info_pq(taxnames = taxa_to_query)
```

``` r
head(wiki_data)
```

    #> # A tibble: 3 × 5
    #>    lang page_length page_views taxon_id taxa_name            
    #>   <int>       <dbl>      <int> <chr>    <chr>                
    #> 1    83      15189.     166907 Q131227  Amanita muscaria     
    #> 2    82      14117.      78144 Q19740   Boletus edulis       
    #> 3    67       6918.      52717 Q188749  Cantharellus cibarius

``` r

# When using taxnames, add_to_phyloseq is automatically set to FALSE
# and the function returns a tibble instead of a phyloseq object
```

**Key Points:** - When using `taxnames`, the `add_to_phyloseq` parameter
is automatically set to `FALSE` and functions return tibbles - When
using a phyloseq object, `add_to_phyloseq` defaults to `TRUE` and
returns an enriched phyloseq object - You cannot use both `physeq` and
`taxnames` at the same time - The `add_to_phyloseq` parameter cannot be
`TRUE` when using `taxnames`

### Step 4: Add Custom Database Information

You can also integrate custom databases or trait information. Here we
will add fungal traits from a CSV file.

🛈

×

**Messages**

``` popup-pre
#> ✔ Information from '/tmp/claude-1000/s/311788265095/scratchpad/lib/taxinfo/extdata/fun_trait_mini.csv' (20 columns) found for 0 of the 14 taxonomic names.
```

``` r
fungal_traits <- system.file("extdata",
  "fun_trait_mini.csv",
  package = "taxinfo"
)

data_final <- tax_info_pq(data_enriched,
  taxonomic_rank = "genusEpithet",
  file_name = fungal_traits,
  csv_taxonomic_rank = "GENUS",
  col_prefix = "ft_",
  sep = ";"
)
```

``` r

dim(data_final)
```

    #> NULL

## Function Categories

### Taxonomic Name Standardization

- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md):
  Verify and standardize taxonomic names using Global Names Architecture
  through the `taxize` package.

### Biodiversity Data Integration

- [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md):
  Retrieve GBIF occurrence data
- [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md):
  Access species interaction data from GLOBI
- [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md):
  Add information from CSV files

### Knowledge Base Integration

- [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md):
  Get comprehensive Wikipedia data
- [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md):
  Retrieve scientific literature from OpenAlex

### Geographic Analysis

- [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md):
  Analyze biogeographic ranges
- [`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md):
  Create distribution maps

### Check for credibility and validity of the presence of taxonomic names (`species`)

- [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md):
  Validate occurrences against ecoregions
- [`tax_retroblast_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_retroblast_pq.md):
  Sequence-based taxonomic verification
- [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md):
  Access taxonomic images and media
- [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md):
  Multi-source occurrence validation

## Best Practices

1.  **Use conservative way to identify taxa at the species level**, most
    taxinfo function rely directly on species-level identification

2.  **Always start with name verification** using
    [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)

3.  **Use appropriate data sources** for your taxonomic group of
    interest

## Next Steps

- **Checking Taxa Presence**: Learn how to validate if taxa are likely
  present in your samples
- **GBIF-based Functions**: Explore occurrence data and distribution
  mapping  
- **Adding External Information**: Integrate Wikipedia, GLOBI, and
  custom databases

This provides the foundation for using taxinfo effectively. Each
subsequent vignette will dive deeper into specific functionality areas.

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
    #>  [1] ade4_1.7-24         tidyselect_1.2.1    farver_2.1.2       
    #>  [4] urltools_1.7.3.1    Biostrings_2.80.2   S7_1.0.0           
    #>  [7] bitops_1.1-0        divent_0.6-0        RCurl_1.98-1.20    
    #> [10] lazyeval_0.2.3      WikipediR_1.7.1     digest_0.6.39      
    #> [13] wikitaxa_0.5.0      lifecycle_1.0.5     cluster_2.1.8.3    
    #> [16] survival_3.8-13     magrittr_2.0.5      compiler_4.6.1     
    #> [19] rlang_1.3.0         tools_4.6.1         utf8_1.2.6         
    #> [22] igraph_2.3.4        data.table_1.18.6.1 knitr_1.52         
    #> [25] labeling_0.4.3      bit_4.6.0           curl_8.2.0         
    #> [28] plyr_1.8.9          xml2_1.6.0          RColorBrewer_1.1-3 
    #> [31] httpcode_0.3.0      withr_3.0.3         BiocGenerics_0.58.1
    #> [34] triebeard_0.4.1     grid_4.6.1          stats4_4.6.1       
    #> [37] multtest_2.68.0     biomformat_1.40.0   scales_1.4.0       
    #> [40] iterators_1.0.14    MASS_7.3-66         crul_1.6.0         
    #> [43] taxize_0.10.1       cli_3.6.6           vegan_2.7-8        
    #> [46] crayon_1.5.3        generics_0.1.4      otel_0.3.0         
    #> [49] RcppParallel_6.2.1  tzdb_0.5.0          httr_1.4.9         
    #> [52] rgbif_3.9.0         reshape2_1.4.5      ape_5.8-1          
    #> [55] stringr_1.6.0       splines_4.6.1       parallel_4.6.1     
    #> [58] XVector_0.52.0      vctrs_0.7.3         Matrix_1.7-6       
    #> [61] jsonlite_2.0.0      hms_1.1.4           IRanges_2.46.0     
    #> [64] S4Vectors_0.50.3    bit64_4.8.6         systemfonts_1.3.4  
    #> [67] foreach_1.5.2       rglobi_0.3.6        tidyr_1.3.2        
    #> [70] glue_1.8.1          codetools_0.2-20    stringi_1.8.9      
    #> [73] gtable_0.3.6        tibble_3.3.1        pillar_1.11.1      
    #> [76] Seqinfo_1.2.0       R6_2.6.1            Rdpack_2.6.6       
    #> [79] vroom_1.7.1         evaluate_1.0.5      oai_0.4.0          
    #> [82] lattice_0.23-1      Biobase_2.72.0      readr_2.2.0        
    #> [85] rbibutils_2.4.1     openalexR_3.1.2     Rcpp_1.1.2         
    #> [88] nlme_3.1-172        permute_0.10-1      whisker_0.4.1      
    #> [91] mgcv_1.9-5          xfun_0.63           forcats_1.0.1      
    #> [94] zoo_1.9-1           pkgconfig_2.0.3
