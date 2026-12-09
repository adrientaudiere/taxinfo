# taxinfo

[![License:
MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)

The **taxinfo** package provides comprehensive tools for augmenting
phyloseq objects with taxonomic-based information from various external
data sources. It seamlessly integrates data from GBIF, Wikipedia, GLOBI,
OpenAlex, TAXREF, and other databases to enrich your taxonomic analyses.

## Overview

**taxinfo** is designed to work with phyloseq objects and provides
functions to:

- **Verify and clean taxonomic names** using the Global Names
  Architecture (GNA)
- **Retrieve occurrence data** from GBIF and other biodiversity
  databases
- **Access taxonomic traits** from various databases including
  FungalTraits
- **Get Wikipedia information** including page views, links, and content
  statistics
- **Fetch scientific literature data** from OpenAlex
- **Access interaction data** from GLOBI (Global Biotic Interactions)
- **Validate geographic occurrences** against ecoregions and
  biogeographic regions
- **Retrieve taxonomic photos** and media information

## Installation

You can install the stable version of taxinfo from CRAN:

``` r
install.packages("taxinfo")
```

Or the development version from GitHub:

``` r
# Install from GitHub
devtools::install_github("adrientaudiere/taxinfo")

# Or using pak
pak::pkg_install("adrientaudiere/taxinfo")
```

## Key Features

### 🔍 **Data Verification & Quality Control**

- [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md):
  Verify and standardize taxonomic names using Global Names Architecture

### 🌍 **Biodiversity Data Integration**

- [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md):
  Retrieve GBIF occurrence data
- [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md):
  Access species interaction data from GLOBI
- [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md):
  Add information from CSV files (TAXREF, traits databases)

### 📚 **Knowledge Base Integration**

- [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md):
  Get comprehensive Wikipedia data
- [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md):
  Retrieve scientific literature from OpenAlex

### 🗺️ **Geographic Analysis**

- [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md):
  Analyze biogeographic ranges
- [`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md):
  Create distribution maps
- [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md):
  Validate occurrences against ecoregions

### 🔬 **Advanced Analysis Tools**

- [`tax_retroblast_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_retroblast_pq.md):
  Sequence-based taxonomic verification
- [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md):
  Access taxonomic images and media
- [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md):
  Multi-source occurrence validation

### 🎯 **Flexible Input Options**

Most functions can work with either: - **Phyloseq objects**:
Automatically enriches the tax_table (default behavior) - **Taxonomic
name vectors**: Returns tibbles for standalone queries

## Quick Start

### Glossary

Following the [Darwin core standards](https://dwc.tdwg.org/terms/), here
are some key terms used in taxinfo (camel case naming convention):

- **scientificName**: The full scientific name with authorship and date
  information if known (e.g., “Stereum ostrea (Blume & T.Nees) Fr.,
  1838”)

- **genusEpithet**: Just the genus part (e.g., “Stereum”). Note that the
  correct Darwin core term is `genus`, but in taxinfo we use
  `genusEpithet` to avoid confusion with the `genus` field from phyloseq
  which is often used for the full scientific name.

- **specificEpithet**: Just the species epithet part (e.g., “ostrea”)

- **namePublishedInYear**: The year the name was published (e.g.,
  “1838”)

Other term come from [verifier
globalnames](https://verifier.globalnames.org/) (camel case naming
convention):

- **currentCanonicalSimple**: The simplified scientific name without
  authorship (e.g., “Stereum ostrea”). It correspond to concatenation of
  the `genusEpithet` and `specificEpithet` fields.

- We add the terms **genusSpeciesEpithet**: Same as
  `currentCanonicalSimple` but `NA` for genus-only names (i.e. when
  `specificEpithet` is absent). Useful when you need to filter out
  unidentified-to-species taxa.

### Example Workflow

``` r
library(taxinfo)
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
library(MiscMetabar)

# Load example data (fungal phyloseq object from MiscMetabar)
data("data_fungi_mini", package = "MiscMetabar")

# Step 1: Verify and clean taxonomic names
data_fungi_clean <- gna_verifier_pq(data_fungi_mini,
  data_sources = 210
)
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

# Step 2: Add GBIF occurrence data (add_to_phyloseq defaults to TRUE)
data_with_gbif <- tax_gbif_occur_pq(data_fungi_clean)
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
#> ■■■■■■                            16% | ETA:  9s
#> 
#> ℹ Processing GBIF occurrences for Stereum hirsutum
#> 
#> ■■■■■■                            16% | ETA:  9s
#> ℹ Processing GBIF occurrences for Basidiodendron eyrei
#> 
#> ■■■■■■                            16% | ETA:  9s
#> ℹ Processing GBIF occurrences for Sistotrema oblongisporum
#> 
#> ■■■■■■                            16% | ETA:  9s
#> ■■■■■■■■■■                        32% | ETA:  8s
#> 
#> ℹ Processing GBIF occurrences for Fomes fomentarius
#> 
#> ■■■■■■■■■■                        32% | ETA:  8s
#> ℹ Processing GBIF occurrences for Mycena renati
#> 
#> ■■■■■■■■■■                        32% | ETA:  8s
#> ℹ Processing GBIF occurrences for Cerocorticium molare
#> 
#> ■■■■■■■■■■                        32% | ETA:  8s
#> ℹ Processing GBIF occurrences for Aporpium canescens
#> 
#> ■■■■■■■■■■                        32% | ETA:  8s
#> ℹ Processing GBIF occurrences for Hypochnicium analogum
#> 
#> ■■■■■■■■■■                        32% | ETA:  8s
#> ■■■■■■■■■■■■■■■■■■                58% | ETA:  5s
#> 
#> ℹ Processing GBIF occurrences for Hyphoderma roseocremeum
#> 
#> ■■■■■■■■■■■■■■■■■■                58% | ETA:  5s
#> ℹ Processing GBIF occurrences for Hyphoderma setigerum
#> 
#> ■■■■■■■■■■■■■■■■■■                58% | ETA:  5s
#> ℹ Processing GBIF occurrences for Trametes versicolor
#> 
#> ■■■■■■■■■■■■■■■■■■                58% | ETA:  5s
#> ℹ Processing GBIF occurrences for Peniophora versiformis
#> 
#> ■■■■■■■■■■■■■■■■■■                58% | ETA:  5s
#> ℹ Processing GBIF occurrences for Exidia glandulosa
#> 
#> ■■■■■■■■■■■■■■■■■■                58% | ETA:  5s
#> ℹ Processing GBIF occurrences for Peniophorella pubera
#> 
#> ■■■■■■■■■■■■■■■■■■                58% | ETA:  5s
#> ℹ Processing GBIF occurrences for Auricularia mesenterica
#> 
#> ■■■■■■■■■■■■■■■■■■                58% | ETA:  5s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■     95% | ETA:  1s
#> 
#> ℹ Processing GBIF occurrences for Hericium coralloides
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■     95% | ETA:  1s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> 
#> ℹ Processing GBIF occurrences for Xylodon flaviporus

# Step 3: Add trait information
fungal_traits <- system.file("extdata", "fungal_traits.csv", package = "taxinfo")
data_with_traits <- tax_info_pq(data_with_gbif,
  taxonomic_rank = "genusEpithet",
  file_name = fungal_traits,
  csv_taxonomic_rank = "GENUS",
  col_prefix = "ft_",
  sep = "\t"
)
#> ✔ Information from '/tmp/RtmpB9POAv/temp_libpath1ff42e5f4c8e34/taxinfo/extdata/fungal_traits.csv' (25 columns) found for 21 of the 21 taxonomic names.

# Step 4: Add Wikipedia information (add_to_phyloseq defaults to TRUE)
data_final <- tax_get_wk_info_pq(data_with_traits)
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
#> ℹ Getting page views from Wikipedia for Stereum hirsutum
#> 
#> ■■■■                              11% | ETA:  1m
#> ■■■■■■■                           21% | ETA:  1m
#> 
#> ℹ Getting page views from Wikipedia for Basidiodendron eyrei
#> 
#> ■■■■■■■                           21% | ETA:  1m
#> ■■■■■■■■■                         26% | ETA:  1m
#> 
#> ℹ Getting page views from Wikipedia for Sistotrema oblongisporum
#> 
#> ■■■■■■■■■                         26% | ETA:  1m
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
#> ■■■■■■■■■■■■■■■■■■■■              63% | ETA: 33s
#> 
#> ℹ Getting page views from Wikipedia for Hyphoderma setigerum
#> 
#> ■■■■■■■■■■■■■■■■■■■■              63% | ETA: 33s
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

# View the enriched taxonomic table
head(data_final@tax_table)
#> Taxonomy Table:     [6 taxa by 54 taxonomic ranks]:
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
#>       scientificNameAuthorship Global_occurences ft_GENUS     ft_jrk_template
#> ASV7  NA                       NA                NA           NA             
#> ASV8  "(Blume & T.Nees) Fr."   " 12133"          "Stereum"    "jrk08394"     
#> ASV12 "(Pers.) Gray"           NA                "Xylodon"    "jrk09485"     
#> ASV18 "(Blume & T.Nees) Fr."   " 12133"          "Stereum"    "jrk08394"     
#> ASV25 "(Fr.) Contu"            "   237"          "Ossicaulis" "jrk05975"     
#> ASV26 "(Willd.) Pers."         "125881"          "Stereum"    "jrk08394"     
#>       ft_Phylum       ft_Class         ft_Order          ft_Family       
#> ASV7  NA              NA               NA                NA              
#> ASV8  "Basidiomycota" "Agaricomycetes" "Russulales"      "Stereaceae"    
#> ASV12 "Basidiomycota" "Agaricomycetes" "Hymenochaetales" "Schizoporaceae"
#> ASV18 "Basidiomycota" "Agaricomycetes" "Russulales"      "Stereaceae"    
#> ASV25 "Basidiomycota" "Agaricomycetes" "Agaricales"      "Lyophyllaceae" 
#> ASV26 "Basidiomycota" "Agaricomycetes" "Russulales"      "Stereaceae"    
#>       ft_COMMENT.on.genus ft_primary_lifestyle ft_Secondary_lifestyle
#> ASV7  NA                  NA                   NA                    
#> ASV8  ""                  "wood_saprotroph"    ""                    
#> ASV12 ""                  "wood_saprotroph"    ""                    
#> ASV18 ""                  "wood_saprotroph"    ""                    
#> ASV25 ""                  "wood_saprotroph"    ""                    
#> ASV26 ""                  "wood_saprotroph"    ""                    
#>       ft_Comment_on_lifestyle_template
#> ASV7  NA                              
#> ASV8  ""                              
#> ASV12 ""                              
#> ASV18 ""                              
#> ASV25 ""                              
#> ASV26 ""                              
#>       ft_Endophytic_interaction_capability_template
#> ASV7  NA                                           
#> ASV8  ""                                           
#> ASV12 ""                                           
#> ASV18 ""                                           
#> ASV25 ""                                           
#> ASV26 ""                                           
#>       ft_Plant_pathogenic_capacity_template ft_Decay_substrate_template
#> ASV7  NA                                    NA                         
#> ASV8  ""                                    "wood"                     
#> ASV12 ""                                    "wood"                     
#> ASV18 ""                                    "wood"                     
#> ASV25 ""                                    "wood"                     
#> ASV26 ""                                    "wood"                     
#>       ft_Decay_type_template ft_Aquatic_habitat_template
#> ASV7  NA                     NA                         
#> ASV8  "white_rot"            "non-aquatic"              
#> ASV12 "white_rot"            "partly_aquatic"           
#> ASV18 "white_rot"            "non-aquatic"              
#> ASV25 "brown_rot"            "non-aquatic"              
#> ASV26 "white_rot"            "non-aquatic"              
#>       ft_Animal_biotrophic_capacity_template ft_Specific_hosts
#> ASV7  NA                                     NA               
#> ASV8  ""                                     ""               
#> ASV12 ""                                     ""               
#> ASV18 ""                                     ""               
#> ASV25 ""                                     ""               
#> ASV26 ""                                     ""               
#>       ft_Growth_form_template ft_Fruitbody_type_template
#> ASV7  NA                      NA                        
#> ASV8  "filamentous_mycelium"  "polyporoid"              
#> ASV12 "filamentous_mycelium"  "corticioid"              
#> ASV18 "filamentous_mycelium"  "polyporoid"              
#> ASV25 "filamentous_mycelium"  "agaricoid"               
#> ASV26 "filamentous_mycelium"  "polyporoid"              
#>       ft_Hymenium_type_template ft_Ectomycorrhiza_exploration_type_template
#> ASV7  NA                        NA                                         
#> ASV8  "smooth"                  ""                                         
#> ASV12 "hydnoid"                 ""                                         
#> ASV18 "smooth"                  ""                                         
#> ASV25 "gills"                   ""                                         
#> ASV26 "smooth"                  ""                                         
#>       ft_Ectomycorrhiza_lineage_template ft_primary_photobiont
#> ASV7  NA                                 NA                   
#> ASV8  ""                                 ""                   
#> ASV12 ""                                 ""                   
#> ASV18 ""                                 ""                   
#> ASV25 ""                                 ""                   
#> ASV26 ""                                 ""                   
#>       ft_secondary_photobiont ft_X lang page_length page_views taxon_id   
#> ASV7  NA                      NA   NA   NA          NA         NA         
#> ASV8  ""                      ""   "10" "4845.200"  " 1619"    "Q2710042" 
#> ASV12 ""                      ""   NA   NA          NA         NA         
#> ASV18 ""                      ""   "10" "4845.200"  " 1619"    "Q2710042" 
#> ASV25 ""                      ""   " 4" "2221.500"  "   60"    "Q10613125"
#> ASV26 ""                      ""   "25" "5483.320"  " 3092"    "Q557377"  
#>       taxa_name             
#> ASV7  ""                    
#> ASV8  "Stereum ostrea"      
#> ASV12 ""                    
#> ASV18 "Stereum ostrea"      
#> ASV25 "Ossicaulis lachnopus"
#> ASV26 "Stereum hirsutum"

# Alternative: Query specific taxa without a phyloseq object
taxa_info <- tax_gbif_occur_pq(
  taxnames = c("Amanita muscaria", "Boletus edulis"),
  by_country = TRUE
)
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> •  →
#> ℹ Processing GBIF occurrences for Amanita muscaria
#> 
#> ℹ Processing GBIF occurrences for Boletus edulis

# Returns a tibble instead of phyloseq object
head(taxa_info)
#> # A tibble: 2 × 13
#> # Groups:   query_name [2]
#>   query_name      NL    US    DE    GB    CA    DK    SE    RU    AT    AU    NO
#>   <chr>        <int> <int> <int> <int> <int> <int> <int> <int> <int> <int> <int>
#> 1 Amanita mu… 136284 35222 32234 28826 12185 10309 10240 10013  8423  8389    NA
#> 2 Boletus ed…   6880  5847  5820 11100    NA  6364 13616  4643  4021    NA  4758
#> # ℹ 1 more variable: CH <int>
```

## Data Sources

**taxinfo** integrates with multiple authoritative data sources:

| Source                  | Description                                        | Functions                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               |
|-------------------------|----------------------------------------------------|-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| **GNA**                 | Global Names Architecture for name verification    | [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md), [`tax_crosscheck_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_crosscheck_gbif_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                |
| **GBIF**                | Global biodiversity occurrence data                | [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md), [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md), [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md), [`tax_alt_ses_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_alt_ses_pq.md), [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md), [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md), [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md), [`tax_harmonize_backbone_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_harmonize_backbone_pq.md), [`tax_crosscheck_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_crosscheck_gbif_pq.md), [`range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md), [`plot_range_bioreg_pq()`](https://adrientaudiere.github.io/taxinfo/reference/range_bioreg_pq.md), [`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md), [`plot_tax_alt_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_alt_pq.md), [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md) |
| **WWF/TNC ecoregions**  | Map of the terrestrial ecoregions                  | [`tax_ecoregion_occur()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur.md), [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md), [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md), [`points_to_ecoregions()`](https://adrientaudiere.github.io/taxinfo/reference/points_to_ecoregions.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          |
| **NCBI Nucleotide**     | Public nucleotide sequences                        | [`tax_retroblast_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_retroblast_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        |
| **FungalTraits**        | Genus-level traits of fungi                        | [`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md), [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            |
| **FUNGuild**            | Trophic mode and guild of fungi                    | [`fungal_traits_guilds()`](https://adrientaudiere.github.io/taxinfo/reference/fungal_traits_guilds.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  |
| **FunEndo**             | Fungal endophytes and their hosts                  | [`tax_funendo_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_funendo_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              |
| **Fungal spore traits** | Spore size and shape of fungi                      | [`tax_spores_volume_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_spores_volume_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  |
| **MycoDB**              | Spore sizes from a mycological website             | [`tax_spores_size_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_spores_size_pq.md), [`extract_spores_mycodb()`](https://adrientaudiere.github.io/taxinfo/reference/extract_spores_mycodb.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            |
| **BactoTraits**         | Morphological and physiological traits of bacteria | [`tax_bactotraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bactotraits_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      |
| **FAPROTAX**            | Metabolic and ecological functions of prokaryotes  | [`tax_faprotax_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_faprotax_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            |
| **metaTraits**          | Phenotypic traits of bacteria and archaea          | [`tax_metatraits_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_metatraits_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        |
| **GLOBI**               | Species interaction networks                       | [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  |
| **BioShifts**           | Range shifts under climate change                  | [`tax_bioshifts_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_bioshifts_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          |
| **OpenAlex**            | Scientific literature database                     | [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        |
| **Wikipedia**           | Encyclopedia data and page statistics              | [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md), [`tax_get_wk_lang()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_lang.md), [`tax_get_wk_pages_info()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_pages_info.md), [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| **IUCN Red List**       | Conservation status of species                     | [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          |
| **TAXREF**              | French national taxonomic reference                | [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| **BDC-Statuts**         | Legal and conservation statuses in France          | [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| **EPPO**                | Plant pests regulated in France                    | [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| **Custom CSV**          | Any taxonomic database in CSV format               | [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |

The tables below list every database queried by taxinfo, grouped by what
it is used for, with its size on 2026-11-12. They are generated by
`data-raw/data_sources.R`.

- **Traits**: number of information columns of the database (taxon
  names, higher ranks and identifiers left out).
- **Values**: number of non-empty cells in those columns. For an online
  service, the number of records it announces that day.
- A description states the unit when a database is not a plain table.

### Flag doubtful assignments

| Database                                                                                                         | Description                                                                                                                                                                                                   | Traits |        Values |
|:-----------------------------------------------------------------------------------------------------------------|:--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|-------:|--------------:|
| [Global Names Verifier](https://verifier.globalnames.org)                                                        | Resolves scientific names against many taxonomic data sources (Catalogue of Life, GBIF, NCBI, Index Fungorum, TAXREF…); used to verify and correct the names. Values: name records over all its data sources. |        |    87,534,396 |
| [GBIF](https://www.gbif.org)                                                                                     | Occurrence records and taxonomic backbone; used for occurrences around the samples, ecoregion and altitude profiles and name matching, and as a source of photos. Values: occurrence records.                 |        | 3,755,895,178 |
| [WWF/TNC terrestrial ecoregions](https://www.worldwildlife.org/publications/terrestrial-ecoregions-of-the-world) | Map of the terrestrial ecoregions, biomes and realms; used to compare the ecoregion of a sample with those where a taxon is recorded in GBIF.                                                                 |     16 |        10,184 |
| [NCBI Nucleotide](https://www.ncbi.nlm.nih.gov/nucleotide/)                                                      | Public nucleotide sequences; used to fetch the sequences of the assigned species name and BLAST them back against the ASVs. Values: sequence records.                                                         |        |   745,289,657 |

### Add ecological traits

| Database                                                                | Description                                                                                                                                                                                                                                     | Traits |    Values |
|:------------------------------------------------------------------------|:------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|-------:|----------:|
| [FungalTraits](https://doi.org/10.1007/s13225-020-00466-2)              | Genus-level traits of fungi: lifestyles, decay type, growth form, fruitbody and hymenium type, ectomycorrhizal exploration type…                                                                                                                |     18 |    59,848 |
| [FUNGuild](https://github.com/UMNFuN/FUNGuild)                          | Trophic mode and ecological guild of fungal taxa, with a confidence ranking.                                                                                                                                                                    |      7 |   111,278 |
| [FunEndo](https://doi.org/10.65390/fdiv.2026.136016)                    | Records of fungal endophytes with their host plant, plant organ, location, climate and reference.                                                                                                                                               |     21 | 1,424,188 |
| [Fungal spore traits](https://github.com/bokulich-lab/q2-fungal-traits) | Spore type, length, width, area, volume and shape of fungal species.                                                                                                                                                                            |      6 |   171,045 |
| [MycoDB](https://www.mycodb.fr)                                         | French mycological website with one page per species; used to read spore sizes. Queried page by page, so it cannot be counted.                                                                                                                  |        |           |
| [BactoTraits](https://doi.org/10.24396/ORDAR-182)                       | Morphological and physiological traits of bacterial strains (oxygen, pH, temperature and salinity preferences, shape, motility…) built from BacDive. Traits: number of traits; values: filled trait-modality cells of the strain-level dataset. |     31 | 1,529,887 |
| [FAPROTAX](http://www.loucalab.com/archive/FAPROTAX/)                   | Metabolic and ecological functions of prokaryotes (nitrification, methanogenesis, fermentation…) taken from the literature on cultured strains. Traits: functional groups; values: taxon-function entries.                                      |     90 |     7,827 |
| [metaTraits](https://metatraits.embl.de)                                | Harmonised phenotypic traits of bacteria and archaea, from culture collections and genome-based predictions, on the GTDB taxonomy. Traits: distinct traits; values: species-trait summaries (GTDB species file).                                |  2,229 | 7,549,523 |
| [GloBI](https://www.globalbioticinteractions.org)                       | Species interactions (parasite of, eats, pollinates, has host…) gathered from the literature and from datasets. Traits: interaction types; the API gives no total number of interactions.                                                       |     49 |           |
| [BioShifts](https://bioshifts.github.io/BioShiftR/)                     | Documented range shifts of species under climate change: latitudinal and elevational shift rates and their direction.                                                                                                                           |      6 |   190,566 |

### Add non-ecological metadata

| Database                                                     | Description                                                                                                                                                                                                                             | Traits |      Values |
|:-------------------------------------------------------------|:----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|-------:|------------:|
| [OpenAlex](https://openalex.org)                             | Open index of scholarly works; used to count (and list) the publications that name each taxon in their title or abstract. Values: indexed works.                                                                                        |        | 315,259,772 |
| [Wikidata and Wikipedia](https://www.wikidata.org)           | Taxon items linked to the Wikipedia pages in every language and to Wikimedia Commons; used for the number of pages, page views and photos. Values: Wikidata items with a taxon name.                                                    |        |   4,002,302 |
| [IUCN Red List (through GBIF)](https://www.iucnredlist.org)  | Conservation status of species (Least Concern to Extinct), read from the copy of the Red List held by GBIF. Values: accepted species in that copy.                                                                                      |        |     175,909 |
| [TAXREF v18](https://inpn.mnhn.fr/referentiels-donnees)      | French national taxonomic reference, all kingdoms: rank, vernacular names, habitat and biogeographic status in each French territory. taxinfo bundles its fungi.                                                                        |     26 |   7,464,596 |
| [BDC-Statuts v18](https://inpn.mnhn.fr/referentiels-donnees) | Legal and conservation statuses of species in France: red lists, protection, regulations, international conventions. Traits: status types; values: statuses given to a taxon in a territory. taxinfo bundles an extract in wide format. |     24 |     447,664 |
| [EPPO: organisms regulated in France](https://gd.eppo.int)   | List of the plant pests regulated in France and their category, taken from the EPPO Global Database; the lists of other countries are available on the same site.                                                                       |      4 |       3,167 |

### References of the databases

- **Global Names Verifier**: Mozzherin, D. Global Names Verifier
  (GNverifier). Global Names Architecture.
- **GBIF**: GBIF.org. GBIF: the Global Biodiversity Information
  Facility. GBIF Secretariat (2023). GBIF Backbone Taxonomy.
  <https://doi.org/10.15468/39omei>
- **WWF/TNC terrestrial ecoregions**: Olson, D. M. et al. (2001).
  Terrestrial ecoregions of the world: a new map of life on Earth.
  BioScience, 51(11), 933-938.
  <https://doi.org/10.1641/0006-3568(2001)051%5B0933:TEOTWA%5D2.0.CO;2>
- **NCBI Nucleotide**: Sayers, E. W. et al. (2024). Database resources
  of the National Center for Biotechnology Information in 2025. Nucleic
  Acids Research, 53(D1). <https://doi.org/10.1093/nar/gkae979>
- **FungalTraits**: Polme, S. et al. (2020). FungalTraits: a
  user-friendly traits database of fungi and fungus-like stramenopiles.
  Fungal Diversity, 105, 1-16.
  <https://doi.org/10.1007/s13225-020-00466-2>
- **FUNGuild**: Nguyen, N. H. et al. (2016). FUNGuild: an open
  annotation tool for parsing fungal community datasets by ecological
  guild. Fungal Ecology, 20, 241-248.
  <https://doi.org/10.1016/j.funeco.2015.06.006>
- **FunEndo**: Moghaddam, M. S. H. et al. (2026). FunEndo: a
  comprehensive global-scale fungal endophyte repository. Fungal
  Diversity, 136(2). <https://doi.org/10.65390/fdiv.2026.136016>
- **Fungal spore traits**: Aguilar-Trigueros, C. A. et al. (2023).
  Symbiotic status alters fungal eco-evolutionary offspring
  trajectories. Ecology Letters, 26(9), 1523-1534.
  <https://doi.org/10.1111/ele.14271>
- **MycoDB**: MycoDB, base de donnees mycologique.
- **BactoTraits**: Laderriere, V. et al. (2026). BactoTraits: a trait
  database for exploring functional diversity of bacterial communities.
  Scientific Data, 13(1). <https://doi.org/10.1038/s41597-026-06652-2>
- **FAPROTAX**: Louca, S., Parfrey, L. W. & Doebeli, M. (2016).
  Decoupling function and taxonomy in the global ocean microbiome.
  Science, 353(6305), 1272-1277.
  <https://doi.org/10.1126/science.aaf4507>
- **metaTraits**: Podlesny, D. et al. (2026). metaTraits: a large-scale
  integration of microbial phenotypic trait information. Nucleic Acids
  Research, 54(D1), D835-D841. <https://doi.org/10.1093/nar/gkaf1241>
- **GloBI**: Poelen, J. H., Simons, J. D. & Mungall, C. J. (2014).
  Global biotic interactions: an open infrastructure to share and
  analyze species-interaction datasets. Ecological Informatics, 24,
  148-159. <https://doi.org/10.1016/j.ecoinf.2014.08.005>
- **BioShifts**: Lenoir, J. et al. (2020). Species better track climate
  warming in the oceans than on land. Nature Ecology & Evolution, 4(8),
  1044-1059. <https://doi.org/10.1038/s41559-020-1198-2>
- **OpenAlex**: Priem, J., Piwowar, H. & Orr, R. (2022). OpenAlex: a
  fully-open index of scholarly works, authors, venues, institutions,
  and concepts. arXiv. <https://doi.org/10.48550/arXiv.2205.01833>
- **Wikidata and Wikipedia**: Vrandecic, D. & Krotzsch, M. (2014).
  Wikidata: a free collaborative knowledgebase. Communications of the
  ACM, 57(10), 78-85. <https://doi.org/10.1145/2629489>
- **IUCN Red List (through GBIF)**: IUCN. The IUCN Red List of
  Threatened Species.
- **TAXREF v18**: TAXREF \[Eds\] (2025). TAXREF v18.0, referentiel
  taxonomique pour la France. PatriNat (OFB-CNRS-MNHN-IRD), Museum
  national d’Histoire naturelle, Paris.
  <https://inpn.mnhn.fr/telechargement/referentielEspece/taxref/18.0/menu>
- **BDC-Statuts v18**: PatriNat (OFB-CNRS-MNHN-IRD). Base de
  connaissance Statuts des especes, version 18.
- **EPPO: organisms regulated in France**: EPPO. EPPO Global Database.

## Computation time

The table and the figure below give the elapsed time of the main
functions for datasets of increasing size, measured on 2026-12-09. They
are generated by `data-raw/timings.R`.

- **Size of a dataset**: its number of distinct species names, because
  each function queries a name only once, however many taxa bear it. The
  datasets are subsets of `data_fungi` (MiscMetabar), each one
  containing the smaller ones.
- **Functions**: called with their default arguments on names verified
  by
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md).
  [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)
  joins the FungalTraits file bundled with taxinfo. All the others query
  an online service.
- **Values**: a single run each, which depends on the network and on the
  load of the service that day. They give an order of magnitude.
- [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md)
  is timed with its default method (`method = "gbif"`), which needs GBIF
  credentials. It files a single download request for all the names,
  then waits for GBIF to prepare the archive. Most of its time is this
  wait, so it depends little on the number of names.
- [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md)
  tests one point (Paris) with `method = "search"`, up to 1,000
  occurrences per name. With GBIF credentials, `method = "download"` is
  lighter for GBIF.
- [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md)
  downloads the list of publications of each taxon: its time depends on
  how studied the taxa are more than on their number. Use
  `count_only = TRUE` for a faster call.

| Function                                                                                             | 5 names (6 taxa) | 20 names (48 taxa) | 80 names (152 taxa) |
|:-----------------------------------------------------------------------------------------------------|-----------------:|-------------------:|--------------------:|
| [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)         |              0.4 |                0.4 |                 0.8 |
| [`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md)     |              2.1 |                9.8 |                  40 |
| [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md)               |              1.2 |                107 |                 114 |
| [`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md) |               33 |                 73 |                 315 |
| [`tax_get_wk_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_get_wk_info_pq.md)   |               11 |                 79 |                 279 |
| [`tax_globi_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_globi_pq.md)               |              2.4 |                 14 |                  52 |
| [`tax_oa_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_oa_pq.md)                     |              4.3 |                 64 |                 204 |
| [`tax_info_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_info_pq.md)                 |              0.1 |                0.1 |                 0.1 |

Elapsed time in seconds.

![Line chart of the elapsed time of the main taxinfo functions as a
function of the number of distinct species names of the dataset, both
axes on a log scale.](reference/figures/README-timings-plot-1.png)

## Contributing

We welcome contributions! Please open an issue or pull request on
[GitHub](https://github.com/adrientaudiere/taxinfo).

## Citation

If you use taxinfo in your research, please cite:

``` r
citation("taxinfo")
```

## Related Packages

**taxinfo** works seamlessly with:

- [MiscMetabar](https://github.com/adrientaudiere/MiscMetabar):
  Miscellaneous functions for metabarcoding analysis
- [phyloseq](https://joey711.github.io/phyloseq/): Analyze microbiome
  census data
- [taxize](https://github.com/ropensci/taxize): Taxonomic information
  from around the web
- [rgbif](https://github.com/ropensci/rgbif): Interface to GBIF API

## Licence

This project is licensed under the MIT License - see the
[LICENSE](https://adrientaudiere.github.io/taxinfo/LICENSE) file for
details.

## Acknowledgments

- All the members of the DEFIS MITI project, especially Mélanie Roy and
  Benoît Perez-Lamarque who lead the project.

- This project has received financial support from the **CNRS** (*Centre
  National de la Recherche Scientifique*) through the MITI
  interdisciplinary programs (Project ***DEFIS*** - Exploration of
  Evolutionary Diversity of Fungi and its Indicators through
  High-Throughput Sequencing : from multi-actors challenges to long-term
  monitoring).

- The developers of the R packages used in this project. A special
  thanks to Joey McMurdie (`phyloseq`), John Waller (`rgbif`), and
  Zachary Foster (`taxize`) for maintaining those useful tools.
