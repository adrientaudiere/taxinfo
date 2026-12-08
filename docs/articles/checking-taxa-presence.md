# Checking Taxa Presence in Samples

``` r
library(taxinfo)
library(MiscMetabar)
library(ggplot2)
library(dplyr)
```

## Overview

One of the key challenges in environmental sequencing studies is
determining whether detected taxa are likely to be actually present at
your sampling sites. This vignette demonstrates how to use `taxinfo`’s
occurrence checking functions to validate the likelihood of taxa
presence based on known geographic distributions.

As most of `taxinfo`’s utilities, these functions can accept either a
phyloseq object with cleaned taxonomic names or a vector of taxonomic
names (`taxnames` parameter). The algorithm used to assign the taxonomic
names must be stringent enough to avoid false positives. Moreover, we
recommend using
[`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md)
to clean taxonomic names by disambiguating synonyms and correcting
misspellings.

## Core Functions

The main functions for checking taxa presence are:

- [`tax_occur_check()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check.md):
  Core occurrence checking function for individual taxa
- [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md):
  Check occurrence likelihood within a radius around samples
- [`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md):
  Check multiple locations simultaneously

## Basic Occurrence Checking for individual taxa

How many *Quercus robur* occurrences have been reported within 100km of
Paris, France?

🛈

×

**Messages**

``` popup-pre
#> ℹ Download key: 0007693-261203113834103
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> status: succeeded
#> download is done, status: succeeded
#> ✔ Download complete. Importing data...
#> Download file size: 5.78 MB
#> On disk at ./0007693-261203113834103.zip
#> Reading 'ne_50m_land.zip' from naturalearth...
#> ℹ After cleaning with CoordinateCleaner::clean_coordinates:
#> - 988 occurrences remain(s)
#> - Total original: 1000
#> - Retention rate: 98.8%
#> 
#> ✔ Found 864 occurrences for species Quercus robur:
#> 
#> • Closest occurrence: 8.67 km
```

``` r
Q_rob_in_Paris <- tax_occur_check("Quercus robur", 2.3522, 48.8566, 100)
```

``` r
Q_rob_in_Paris$count_in_radius
```

    #> [1] 864

🛈

×

**Messages**

``` popup-pre
#> ℹ Download key: 0007711-261203113834103
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> status: succeeded
#> download is done, status: succeeded
#> ✔ Download complete. Importing data...
#> Download file size: 9.08 MB
#> On disk at ./0007711-261203113834103.zip
#> Reading 'ne_50m_land.zip' from naturalearth...
#> ℹ After cleaning with CoordinateCleaner::clean_coordinates:
#> - 978 occurrences remain(s)
#> - Total original: 1000
#> - Retention rate: 97.8%
#> 
#> ✔ Found 804 occurrences for species Fagus sylvatica:
#> 
#> • Closest occurrence: 10.25 km
```

``` r
# Visualize occurrences around Paris for Fagus sylvatica
res_occ <- tax_occur_check("Fagus sylvatica", 2.3522, 48.8566, 200,
  return_all_occ = TRUE
)
```

``` r

occ_data_sf <- sf::st_as_sf(res_occ$occ_data,
  coords = c("decimalLongitude", "decimalLatitude"),
  crs = 4326
)

if (requireNamespace("leaflet")) {
  library(leaflet)
}
if (requireNamespace("leafpop")) {
  library(leafpop)
}
leaflet() |>
  addTiles() |>
  setView(2.3522, 48.8566, zoom = 12) |>
  fitBounds(
    lat1 = as.vector(sf::st_bbox(occ_data_sf))[2],
    lng1 = as.vector(sf::st_bbox(occ_data_sf))[1],
    lat2 = as.vector(sf::st_bbox(occ_data_sf))[4],
    lng2 = as.vector(sf::st_bbox(occ_data_sf))[3]
  ) |>
  leaflet::addCircles(data = occ_data_sf, color = "blue", stroke = 1, opacity = 0.8) |>
  leaflet::addCircleMarkers(2.3522, 48.8566, color = "orange", radius = 2, opacity = 1)
```

![Interactive leaflet map centered on Paris showing GBIF occurrence
points for Fagus sylvatica. Blue circles represent occurrence locations
within a 50km radius, and an orange marker shows the center point at
Paris coordinates (2.3522E,
48.8566N).](figures/checking-taxa-presence-unnamed-chunk-3-1.png)

plot of chunk unnamed-chunk-3

## Basic Occurrence Checking fo phyloseq object

### Setting Up the Data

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
#> Cleaning suppress 0 taxa and 6 samples.
```

``` r
# Load example data
data("data_fungi_mini", package = "MiscMetabar")

# Keep only first 20 taxa for speed
data_clean <- prune_taxa(taxa = taxa_names(data_fungi_mini)[1:20], data_fungi_mini) |>
  gna_verifier_pq(data_sources = 210)
```

``` r

summary_plot_pq(data_clean)
```

![Summary of a phyloseq
object](figures/checking-taxa-presence-unnamed-chunk-4-1.png)

plot of chunk unnamed-chunk-4

``` r
head(data_clean@tax_table[, c("Genus", "Species", "currentCanonicalSimple")])
```

    #> Taxonomy Table:     [6 taxa by 3 taxonomic ranks]:
    #>       Genus        Species      currentCanonicalSimple
    #> ASV7  NA           NA           NA                    
    #> ASV8  "Stereum"    "ostrea"     "Stereum ostrea"      
    #> ASV12 "Xylodon"    "raduloides" NA                    
    #> ASV18 "Stereum"    "ostrea"     "Stereum ostrea"      
    #> ASV25 "Ossicaulis" "lachnopus"  "Ossicaulis lachnopus"
    #> ASV26 "Stereum"    "hirsutum"   "Stereum hirsutum"

### Single Location Occurrence Check

Check if taxa in your phyloseq object have been reported within a
specific radius of your sampling location:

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
#> ℹ Download key: 0007733-261203113834103
#> 
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> 
#> status: succeeded
#> 
#> download is done, status: succeeded
#> 
#> ✔ Download complete. Importing data...
#> 
#> Download file size: 0.08 MB
#> 
#> On disk at ./0007733-261203113834103.zip
#> 
#> Reading 'ne_50m_land.zip' from naturalearth...
```

``` r
# Define sampling coordinates (example: Paris, France)
longitude <- 2.3488
latitude <- 48.8534

# Check occurrence within 100km radius
occurrence_check <- tax_occur_check_pq(
  data_clean,
  longitude = longitude,
  latitude = latitude,
  radius_km = 100,
  n_occur = 1000,
  add_to_phyloseq = FALSE
)
```

``` r

# View results
head(occurrence_check)
```

    #> # A tibble: 6 × 10
    #>   taxa_name                count_in_radius closest_distance_km mean_distance_km
    #>   <chr>                              <dbl>               <dbl>            <dbl>
    #> 1 Stereum ostrea                         1               47.1              47.1
    #> 2 Ossicaulis lachnopus                   0               NA                NA  
    #> 3 Stereum hirsutum                     421                8.3              57.1
    #> 4 Basidiodendron eyrei                   3               55.4              58.9
    #> 5 Sistotrema oblongisporum               1               53                53  
    #> 6 Fomes fomentarius                    621                8.17             53.5
    #> # ℹ 6 more variables: total_count_in_world <dbl>, search_radius <dbl>,
    #> #   closest_point_lat <dbl>, closest_point_lon <dbl>, sample_point_lat <dbl>,
    #> #   sample_point_lon <dbl>

### Example Visualization

Here’s what occurrence checking results might look like:

⚠

×

**Warnings**

``` popup-pre
#> Warning: `scale_fill_idest_d()` was deprecated in taxinfo 0.2.0.
#> ℹ Please use `ggplotpq::scale_fill_idest_d()` instead.
#> This warning is displayed once per session.
#> Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
#> generated.
```

![Horizontal bar chart showing GBIF occurrence counts for taxa within a
100km radius around a sampling location. Bars are colored by genus and
show the ratio of local occurrences (within radius) to total global
occurrences. Taxa names are ordered by count in radius from lowest to
highest.](figures/checking-taxa-presence-unnamed-chunk-7-1.png)

plot of chunk unnamed-chunk-7

We can also explore the minimum and mean distance to sampling location.

``` r
occurrence_check |>
  mutate(Genus = stringr::word(taxa_name, 1)) |>
  filter(!is.na(mean_distance_km)) |>
  mutate(taxa_name = forcats::fct_reorder(taxa_name, mean_distance_km)) |>
  ggplot(aes(x = mean_distance_km, y = taxa_name)) +
  geom_col(aes(fill = Genus)) +
  scale_fill_idest_d(name = "Genus") +
  geom_text(aes(label = paste0("Closest: ", closest_distance_km, " km"), x = 10), size = 3) +
  geom_text(aes(label = paste0("n=", count_in_radius)), nudge_x = -2, size = 3)
```

![Horizontal bar chart showing mean distance to sampling location for
each taxon. Bars are colored by genus and ordered by mean distance. Text
labels show the closest distance in kilometers and the count of
occurrences for each
taxon.](figures/checking-taxa-presence-unnamed-chunk-8-1.png)

plot of chunk unnamed-chunk-8

The results include:

- `taxa_name`: Taxonomic name checked
- `count_in_radius`: Number of occurrences within the specified radius
- `total_count_in_world`: Total global occurrences for this taxon
- `radius_km`: Search radius used
- `longitude`/`latitude`: Center coordinates
- `closest_distance_km`: The distance to the closest occurrence point
- `closest_distance_km`: The mean distance to occurrence point

## Advanced Occurrence Checking

### Multiple Radius Analysis

Compare occurrence patterns at different spatial scales:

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
#> ℹ Download key: 0007735-261203113834103
#> 
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> 
#> status: succeeded
#> 
#> download is done, status: succeeded
#> 
#> ✔ Download complete. Importing data...
#> 
#> Download file size: 0.05 MB
#> 
#> On disk at ./0007735-261203113834103.zip
#> 
#> Reading 'ne_50m_land.zip' from naturalearth...
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data sources 13 and 1):
#> • TAXREF (id 210): 18 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 13)`.
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> • Mycena renatii → Mycena renati
#> ℹ Download key: 0007733-261203113834103
#> 
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> 
#> status: succeeded
#> 
#> download is done, status: succeeded
#> 
#> ✔ Download complete. Importing data...
#> 
#> Download file size: 0.08 MB
#> 
#> On disk at ./0007733-261203113834103.zip
#> 
#> Reading 'ne_50m_land.zip' from naturalearth...
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data sources 13 and 1):
#> • TAXREF (id 210): 18 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 13)`.
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> • Mycena renatii → Mycena renati
#> ℹ Download key: 0007738-261203113834103
#> 
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> 
#> status: succeeded
#> 
#> download is done, status: succeeded
#> 
#> ✔ Download complete. Importing data...
#> 
#> Download file size: 0.21 MB
#> 
#> On disk at ./0007738-261203113834103.zip
#> 
#> Reading 'ne_50m_land.zip' from naturalearth...
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data sources 13 and 1):
#> • TAXREF (id 210): 18 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 13)`.
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> • Mycena renatii → Mycena renati
#> ℹ Download key: 0007739-261203113834103
#> 
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> 
#> status: succeeded
#> 
#> download is done, status: succeeded
#> 
#> ✔ Download complete. Importing data...
#> 
#> Download file size: 12.8 MB
#> 
#> On disk at ./0007739-261203113834103.zip
#> 
#> Reading 'ne_50m_land.zip' from naturalearth...
```

×

**Warnings**

``` popup-pre
#> Warning in cc_outl(otl_test, lon = lon, lat = lat, species = species, method =
#> outliers_method, : Using raster approximation.
```

``` r
# Check multiple radii
radii <- c(50, 100, 200, 500)

occurrence_multi_radius <- purrr::map_dfr(radii, function(r) {
  tax_occur_check_pq(data_clean,
    longitude = longitude,
    latitude = latitude,
    radius_km = r,
    n_occur = 1000,
    add_to_phyloseq = FALSE
  ) |>
    mutate(radius_category = paste(r, "km"))
})
```

``` r

occurrence_multi_radius$radius_category <- factor(occurrence_multi_radius$radius_category,
  levels = paste(radii, "km")
)
```

``` r
# Visualize scaling patterns
occurrence_multi_radius |>
  ggplot(aes(x = radius_category, y = count_in_radius, group = taxa_name)) +
  geom_line(alpha = 0.6) +
  geom_point(alpha = 0.8) +
  facet_wrap(~taxa_name, scales = "free_y") +
  labs(
    title = "Occurrence Scaling by Radius",
    x = "Search Radius",
    y = "Count in Radius"
  ) +
  theme_idest(base_size = 8, strip_text_size = 7, strip_text_face = "italic")
```

![Small multiples faceted plot showing occurrence scaling patterns
across different search radii (50, 100, 200, 500 km) for each taxon.
Each panel represents one taxon with lines and points showing how
occurrence counts increase with larger search
radii.](figures/checking-taxa-presence-unnamed-chunk-10-1.png)

plot of chunk unnamed-chunk-10

### Filtering Unlikely Taxa

Use occurrence data to filter taxa that are unlikely to be present:

🛈⚠

×

**Messages**

``` popup-pre
#> Number of non-matching ASV 0
#> Number of matching ASV 20
#> Number of filtered-out ASV 14
#> Number of kept ASV 6
#> Number of kept samples 137
#> Cleaning suppress 0 taxa and 110 samples.
#> Compute the number of clusters
#> Compute the number of samples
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

# Set threshold for likely presence (e.g., at least 5 occurrences within 100km)
min_occurrences <- 5

likely_present <- occurrence_check |>
  filter(count_in_radius >= min_occurrences) |>
  pull(taxa_name)

# Filter phyloseq object to keep only likely present taxa
# Note that all samples are kept, use clean_pq if you want to remove empty samples
data_filtered <- select_taxa_pq(data_clean, taxnames = likely_present)
```

``` r

compar <- MiscMetabar::track_wkflow(
  list(
    "initial" = data_clean,
    "filtered" = clean_pq(data_filtered)
  ),
  verbose = FALSE
)
```

``` r
knitr::kable(compar)
```

    <!-- KNITR_ASIS_OUTPUT_TOKEN -->

    |         | nb_sequences| nb_clusters| nb_samples|
    |:--------|------------:|-----------:|----------:|
    |initial  |       388567|          20|        137|
    |filtered |        77836|           6|         27|

    <!-- KNITR_ASIS_OUTPUT_TOKEN -->```
    </div>


    ## Multi-Location Checking

    For studies with multiple sampling sites:

    <div class='chunk-with-popups' style='position: relative; margin: 0; padding: 0;'>
    <div class='popup-icons' style='position: absolute; bottom: 5px; right: 5px; z-index: 10; background: rgba(255,255,255,0.9); padding: 2px 6px; border-radius: 4px;'><span class='popup-toggle' data-target='msg-popup-unnamed-chunk-12' title='Messages' aria-haspopup='true' aria-expanded='false'>🛈</span></div>
    <div id='msg-popup-unnamed-chunk-12' class='popup' role='dialog' aria-hidden='true' onclick='event.stopPropagation();'><button class='popup-close' aria-label='Close'>&times;</button><div class='popup-header'><strong>Messages</strong></div><pre class='popup-pre'>#&gt; ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
    #&gt; • Mycena renatii → Mycena renati
    #&gt; ℹ Download key: 0007766-261203113834103
    #&gt; 
    #&gt; ℹ Waiting for download to complete (this may take a few minutes)...
    #&gt; 
    #&gt; status: succeeded
    #&gt; 
    #&gt; download is done, status: succeeded
    #&gt; 
    #&gt; ✔ Download complete. Importing data...
    #&gt; 
    #&gt; Download file size: 0.11 MB
    #&gt; 
    #&gt; On disk at ./0007766-261203113834103.zip
    #&gt; 
    #&gt; Reading 'ne_50m_land.zip' from naturalearth...
    #&gt; ℹ Processing GPS point: "2.15378528181872_48.340300238099"
    #&gt; 
    #&gt; Cleaning suppress 15 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.96264844014979_48.3102590628735"
    #&gt; 
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.95412804891624_47.9355387669182"
    #&gt; 
    #&gt; Cleaning suppress 15 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.32603712693164_48.13242842918"
    #&gt; 
    #&gt; Cleaning suppress 14 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.56706571180668_48.3279465640394"
    #&gt; 
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.78444479250716_47.7363507198616"
    #&gt; 
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.14782298399026_47.7270118410027"
    #&gt; 
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.07732174561324_48.0246715418124"
    #&gt; 
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.25927943445418_47.8815939272393"
    #&gt; 
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.83928832849845_48.4355607611805"
    #&gt; 
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.67947486628271_48.2506249371615"
    #&gt; 
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.18665019411046_47.4646683569725"
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.36121785078173_47.6668036359722"
    #&gt; 
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ■■■■                              10% | ETA:  9s
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.98869927348707_48.1684954720065"
    #&gt; 
    #&gt; ■■■■                              10% | ETA:  9s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.37718226377945_48.0771012651067"
    #&gt; 
    #&gt; ■■■■                              10% | ETA:  9s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.31567668568481_48.4276943417283"
    #&gt; 
    #&gt; ■■■■                              10% | ETA:  9s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.10045692486283_48.0425598272645"
    #&gt; 
    #&gt; ■■■■                              10% | ETA:  9s
    #&gt; Cleaning suppress 14 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.08598284251112_48.368104535814"
    #&gt; 
    #&gt; ■■■■                              10% | ETA:  9s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.74687089422304_47.607560186642"
    #&gt; 
    #&gt; ■■■■                              10% | ETA:  9s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.44724646610911_47.7867795922324"
    #&gt; 
    #&gt; ■■■■                              10% | ETA:  9s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.0663936755713_48.0332313056654"
    #&gt; 
    #&gt; ■■■■                              10% | ETA:  9s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.97214352288645_47.9022671510561"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.85308123487484_47.8392111692866"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.44448144721521_47.763324903263"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.93542920824331_47.892187056794"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.79288270524681_47.6885860337873"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.01095053003934_47.8656553025311"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.30873698374988_48.1827150839206"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.19288925087306_47.8465526672591"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 15 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.63353943024224_48.1840541240744"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.02659226853732_48.0658387971879"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.79331959230777_48.0795230083027"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.65434255732162_47.570426152002"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.76802579363889_47.6170300174614"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.72131127980677_48.0283523239355"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.79961371093716_48.350155180349"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.26967838860372_48.18912205159"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.64483272251729_47.9772472595682"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.07407493883778_48.2542669233534"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.00839211726488_47.9729603298137"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.97344990234037_47.9980554748977"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.99721159495737_48.3059544969723"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.92679213991362_47.7622160668364"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.97896521076661_47.9708627024142"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.33204887542784_47.8270257481027"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.31101552438767_47.8912382437604"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 15 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.08864098816174_47.6746093975662"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.91226665571404_48.0242142090148"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.24197369107118_48.1962210380593"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.71541480102823_47.9825843883137"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.98822046729358_47.9405230350154"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.04074725983968_48.1227173690394"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.14860212709322_48.2699061175067"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 15 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.92446021338697_48.1975541261389"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.47573603535115_48.1599871868905"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 14 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.82241360859144_48.2826766231136"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.79278475007157_47.8021953142406"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.47355728451042_47.9873587306762"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; ℹ Processing GPS point: "2.11223080796197_48.1884219054786"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.91081198957966_47.881111340207"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 14 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.81311669773054_48.1434363909379"
    #&gt; 
    #&gt; ■■■■■■                            16% | ETA:  8s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.09590031143314_48.0170258264742"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 15 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.04739610995129_48.2070311662534"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.73211951840362_47.6305770132271"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.97851419330699_48.0662804997955"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.11554462478722_48.2044856399544"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.09081137617159_48.1102384124864"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.76193543373957_48.2881746626912"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.39464198059215_47.9851561969855"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.78479250334128_47.9773691191679"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.03879023271947_48.1712959674291"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.21720807714706_47.9628831799987"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.01574518616086_48.2856103699806"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.29403667272662_48.4163534888187"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.54286622905973_47.8865019789788"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 15 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.22326993686756_47.7824487152143"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.19775162080334_48.2642020387522"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.79481453458886_48.1436323701746"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; ℹ Processing GPS point: "2.33888517784386_48.1439008787853"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.99122841340288_47.8069803538511"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.08178486672333_48.0332917558771"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.02304189560034_48.2120686731868"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.96471936084553_47.9267551872031"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.41634326007292_48.0679548240668"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.40981323861475_47.5367224278271"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.83106223551841_48.237669582558"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.91548306761452_47.721932794701"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.99999141075865_47.6827629953391"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.7551222003322_48.2605867648398"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.12322898181546_48.1473636364065"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.11855781762107_47.8857781021683"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 15 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.27112092272644_47.9159238387849"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.83240831672601_48.1791838757857"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.20090689060169_48.2181408839314"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.18343642039568_47.9895943014687"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.97067542072508_47.8659840308792"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.74773434504351_47.9200897512053"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.94928705359645_48.0867780191893"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.33339013181718_47.9624972173242"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.14446270297036_47.801259009262"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; ℹ Processing GPS point: "2.11878112613652_47.8155179595565"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.42299641380355_47.9954827000658"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■                   45% | ETA:  6s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.00322229031568_47.9978520297291"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.1229417849427_47.8999526095235"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.7729631568431_47.9636656648816"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.90478975247052_48.0379082892981"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.06314094768762_48.1005977926983"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; ℹ Processing GPS point: "2.03277827839152_48.334783892024"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 15 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.19153167128152_48.5094456304701"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.97378073538867_48.104429767886"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.99064757126722_47.8215159743932"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.2165127788254_48.1456625214411"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.01121885130498_47.7682153945553"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 15 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.74367827703203_48.2986567500185"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.821043705051_47.8303500167269"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.15468493004139_48.0615363882137"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.1534748443053_48.3866044831587"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.14019479937274_48.1405086701922"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.10777709883748_48.0032619436257"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.22626599848211_48.1282937044844"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; ℹ Processing GPS point: "1.91232475814245_48.3310437936479"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.28046350192822_47.8280729053354"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.73229908399241_48.1234767986165"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.15280507237634_48.2671673126555"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.92089864516075_47.8931982444975"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.14133479319973_48.1056745687731"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.97677229416032_47.9852603543976"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.90372042172307_48.0218918972455"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.00976797910662_48.220036176224"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.06226060114487_47.9692843995802"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.99911596244422_47.968748417837"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.96090093122784_47.9227253749873"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 19 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "1.8219906649498_47.8306361012438"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 16 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.23955722388411_47.565414639602"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.00931500235313_47.8564187599255"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 15 taxa and 0 samples.
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.05234358121002_48.3399565520166"
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■          75% | ETA:  3s
    #&gt; Cleaning suppress 18 taxa and 0 samples.
    #&gt; 
    #&gt; ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
    #&gt; 
    #&gt; ℹ Processing GPS point: "2.26793905475309_47.9861613440118"
    #&gt; 
    #&gt; Cleaning suppress 17 taxa and 0 samples.
    #&gt; 
    #&gt; Cleaning suppress 9 taxa ( ASV7 / ASV12 / ASV25 / ASV27 / ASV34 / ASV42 / ASV46 / ASV49 / ASV54 ) and 32 sample(s) ( AD26-005-B_S9_MERGED.fastq.gz / AD26-005-H_S10_MERGED.fastq.gz / AD26-005-M_S11_MERGED.fastq.gz / ADABM30X-M_S16_MERGED.fastq.gz / B18-006-B_S19_MERGED.fastq.gz / BG7-010-H_S31_MERGED.fastq.gz / BO8-002_S41_MERGED.fastq.gz / BQ4-018-M_S51_MERGED.fastq.gz / BR8-005_S53_MERGED.fastq.gz / BT7-006_S56_MERGED.fastq.gz / CB8-019-B_S69_MERGED.fastq.gz / CB8-019-H_S70_MERGED.fastq.gz / CB8-019-M_S71_MERGED.fastq.gz / D18-003-M_S80_MERGED.fastq.gz / DJ2-008-H_S88_MERGED.fastq.gz / DS1-ABM002-B_S91_MERGED.fastq.gz / DS1-ABM002-H_S92_MERGED.fastq.gz / DS1-ABM002-M_S93_MERGED.fastq.gz / DY5-004-H_S97_MERGED.fastq.gz / F6-ABM-001_S105_MERGED.fastq.gz / F7-015-M_S106_MERGED.fastq.gz / H24-NVABM1-H_S111_MERGED.fastq.gz / J18-004-B_S114_MERGED.fastq.gz / J18-004-M_S116_MERGED.fastq.gz / N23-002-B_S130_MERGED.fastq.gz / NVABM-0163-H_S135_MERGED.fastq.gz / NVABM0216_S136_MERGED.fastq.gz / NVABM0244-M_S137_MERGED.fastq.gz / P27-ABM001_S155_MERGED.fastq.gz / T28-ABM602-B_S162_MERGED.fastq.gz / W25-ABMX_S164_MERGED.fastq.gz / W9-025-M_S169_MERGED.fastq.gz ).
    #&gt; 
    #&gt; ℹ After filtering taxa with at least 1 GBIF occurrences within 100km:
    #&gt; - Taxa: 11/20 remain
    #&gt; - Samples: 105/137 remain
    #&gt; - Occurrences: 187/357 remain
    </pre></div>


    ``` r
    sample_locations <- data.frame(
      longitude = rnorm(nsamples(data_clean), mean = 2, sd = 0.2),
      latitude = rnorm(nsamples(data_clean), mean = 48, sd = 0.2)
    )

    # Check occurrences for multiple locations
    multi_location_check <- tax_occur_multi_check_pq(
      data_clean,
      longitudes = sample_locations$longitude,
      latitude = sample_locations$latitude,
      radius_km = 100,
      n_occur = 500
    )

``` r

# Summarize by site
site_summary <- multi_location_check[[1]] |>
  group_by(sample_name) |>
  summarise(
    taxa_with_occurrences = sum(count_in_radius > 0),
    mean_nb_occurrences = mean(count_in_radius),
    .groups = "drop"
  ) |>
  arrange(desc(taxa_with_occurrences), desc(mean_nb_occurrences))

site_summary
```

    #> # A tibble: 121 × 3
    #>    sample_name                       taxa_with_occurrences mean_nb_occurrences
    #>    <chr>                                             <int>               <dbl>
    #>  1 T28-ABM602-B_S162_MERGED.fastq.gz                     9                99.8
    #>  2 NVABM0244-M_S137_MERGED.fastq.gz                      9                98.6
    #>  3 DY5-004-H_S97_MERGED.fastq.gz                         9                97.4
    #>  4 CB8-019-H_S70_MERGED.fastq.gz                         9                94.3
    #>  5 N23-002-B_S130_MERGED.fastq.gz                        9                76.3
    #>  6 C9-005_S65_MERGED.fastq.gz                            4               236. 
    #>  7 O9-005-B_S152_MERGED.fastq.gz                         3               225  
    #>  8 DZ6-ABM-001_S99_MERGED.fastq.gz                       3               208. 
    #>  9 BV11-002-B_S57_MERGED.fastq.gz                        3               118. 
    #> 10 A10-005-B_S188_MERGED.fastq.gz                        3               117  
    #> # ℹ 111 more rows

### Sample Site Validation

Validate your sampling sites against known distributions:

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
#> ℹ Download key: 0007771-261203113834103
#> 
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> 
#> status: succeeded
#> 
#> download is done, status: succeeded
#> 
#> ✔ Download complete. Importing data...
#> 
#> Download file size: 0.03 MB
#> 
#> On disk at ./0007771-261203113834103.zip
#> 
#> Reading 'ne_50m_land.zip' from naturalearth...
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data sources 13 and 1):
#> • TAXREF (id 210): 18 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 13)`.
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> • Mycena renatii → Mycena renati
#> ℹ Download key: 0007772-261203113834103
#> 
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> 
#> status: succeeded
#> 
#> download is done, status: succeeded
#> 
#> ✔ Download complete. Importing data...
#> 
#> Download file size: 0.26 MB
#> 
#> On disk at ./0007772-261203113834103.zip
#> 
#> Reading 'ne_50m_land.zip' from naturalearth...
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data sources 13 and 1):
#> • TAXREF (id 210): 18 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 13)`.
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> • Mycena renatii → Mycena renati
#> ℹ Download key: 0007775-261203113834103
#> 
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> 
#> status: succeeded
#> 
#> download is done, status: succeeded
#> 
#> ✔ Download complete. Importing data...
#> 
#> Download file size: 0 MB
#> 
#> On disk at ./0007775-261203113834103.zip
#> 
#> Reading 'ne_50m_land.zip' from naturalearth...
```

``` r
# Define your sampling coordinates
sample_coords <- data.frame(
  longitude = c(2.3, 5.4, -1.6), # Example coordinates
  latitude = c(48.9, 50.6, 47.2)
)

# Check if sampling sites overlap with known ranges
site_validation <- purrr::map_dfr(1:nrow(sample_coords), function(i) {
  tax_occur_check_pq(data_clean,
    longitude = sample_coords$longitude[i],
    latitude = sample_coords$latitude[i],
    radius_km = 50,
    add_to_phyloseq = FALSE
  )
})
```

``` r

# Summarize validation results
validation_summary <- site_validation |>
  group_by(sample_point_lon, sample_point_lat) |>
  summarise(
    taxa_with_occurrences = sum(count_in_radius > 0),
    mean_nb_occurrences = mean(count_in_radius),
    .groups = "drop"
  )

validation_summary
```

    #> # A tibble: 3 × 4
    #>   sample_point_lon sample_point_lat taxa_with_occurrences mean_nb_occurrences
    #>              <dbl>            <dbl>                 <int>               <dbl>
    #> 1             -1.6             47.2                     3                 1.8
    #> 2              2.3             48.9                     3                39.4
    #> 3              5.4             50.6                     6               414.

## Integration with Phyloseq

Add occurrence information directly to your phyloseq object:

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
#> ℹ Download key: 0007733-261203113834103
#> 
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> 
#> status: succeeded
#> 
#> download is done, status: succeeded
#> 
#> ✔ Download complete. Importing data...
#> 
#> Download file size: 0.08 MB
#> 
#> On disk at ./0007733-261203113834103.zip
#> 
#> Reading 'ne_50m_land.zip' from naturalearth...
```

``` r
# Add occurrence data to phyloseq tax_table
data_with_occurrence <- tax_occur_check_pq(data_clean,
  longitude = longitude,
  latitude = latitude,
  radius_km = 100
)
```

``` r

# View enhanced tax_table with occurrence columns
head(data_with_occurrence@tax_table)
```

    #> Taxonomy Table:     [6 taxa by 33 taxonomic ranks]:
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
    #>       scientificNameAuthorship count_in_radius closest_distance_km
    #> ASV7  NA                       NA              NA                 
    #> ASV8  "(Blume & T.Nees) Fr."   "  1"           "47.07"            
    #> ASV12 "(Pers.) Gray"           NA              NA                 
    #> ASV18 "(Blume & T.Nees) Fr."   "  1"           "47.07"            
    #> ASV25 "(Fr.) Contu"            "  0"           NA                 
    #> ASV26 "(Willd.) Pers."         "421"           " 8.30"            
    #>       mean_distance_km total_count_in_world search_radius closest_point_lat
    #> ASV7  NA               NA                   NA            NA               
    #> ASV8  "47.07"          "  8526"             "100"         "48.43261"       
    #> ASV12 NA               NA                   NA            NA               
    #> ASV18 "47.07"          "  8526"             "100"         "48.43261"       
    #> ASV25 NA               "   216"             "100"         NA               
    #> ASV26 "57.09"          "118485"             "100"         "48.79612"       
    #>       closest_point_lon sample_point_lat sample_point_lon
    #> ASV7  NA                NA               NA              
    #> ASV8  "2.278890"        "48.8534"        "2.3488"        
    #> ASV12 NA                NA               NA              
    #> ASV18 "2.278890"        "48.8534"        "2.3488"        
    #> ASV25 NA                "48.8534"        "2.3488"        
    #> ASV26 "2.421410"        "48.8534"        "2.3488"        
    #>       taxa_name             
    #> ASV7  ""                    
    #> ASV8  "Stereum ostrea"      
    #> ASV12 ""                    
    #> ASV18 "Stereum ostrea"      
    #> ASV25 "Ossicaulis lachnopus"
    #> ASV26 "Stereum hirsutum"

## Interpreting Results

### Occurrence Patterns

- **High local, high global**: Cosmopolitan species, expected presence
- **High local, low global**: Regionally endemic species
- **Low local, high global**: Cosmopolitan but locally rare
- **Low local, low global**: Rare species or potential errors

### Quality Control Applications

Use occurrence checking for:

1.  **Contamination detection**: Taxa with zero local occurrences may be
    contaminants

2.  **Sample validation**: Ensure detected communities match
    biogeographic expectations

3.  **Filtering decisions**: Remove unlikely taxa from downstream
    analyses

4.  **Hypothesis generation**: Identify interesting biogeographic
    patterns

### Best Practices

1.  **Use appropriate radii** for your study system and organism
    dispersal capability

2.  **Consider temporal factors** - GBIF data spans many years

3.  **Account for sampling bias** in GBIF data (some regions/taxa better
    sampled)

4.  **Validate results** with ecological knowledge of your study system

5.  **Document thresholds** used for filtering decisions

## Integration with Other Functions

Occurrence checking works well with other taxinfo functions:

🛈⚠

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
#> ℹ Download key: 0007781-261203113834103
#> 
#> ℹ Waiting for download to complete (this may take a few minutes)...
#> 
#> status: succeeded
#> 
#> download is done, status: succeeded
#> 
#> ✔ Download complete. Importing data...
#> 
#> Download file size: 0.16 MB
#> 
#> On disk at ./0007781-261203113834103.zip
#> 
#> Reading 'ne_50m_land.zip' from naturalearth...
#> ℹ Some taxa were verified with `gna_verifier_pq()` against another backbone
#>   than the one queried here (GNA data sources 13 and 1):
#> • TAXREF (id 210): 23 taxa
#> ℹ Aligning the names on the queried backbone improves match rates, e.g.
#>   `gna_verifier_pq(data_sources = 13)`.
#> ℹ 1 queried name matched GBIF as a spelling variant (queried → GBIF):
#> • Mycena renatii → Mycena renati
#> ℹ Processing GBIF occurrences for Stereum ostrea
#> 
#> ℹ Processing GBIF occurrences for Stereum hirsutum
#> 
#> ■■■■■■                            18% | ETA:  6s
#> 
#> ℹ Processing GBIF occurrences for Basidiodendron eyrei
#> 
#> ■■■■■■                            18% | ETA:  6s
#> ℹ Processing GBIF occurrences for Sistotrema oblongisporum
#> 
#> ■■■■■■                            18% | ETA:  6s
#> ℹ Processing GBIF occurrences for Fomes fomentarius
#> 
#> ■■■■■■                            18% | ETA:  6s
#> ℹ Processing GBIF occurrences for Mycena renati
#> 
#> ■■■■■■                            18% | ETA:  6s
#> ℹ Processing GBIF occurrences for Cerocorticium molare
#> 
#> ■■■■■■                            18% | ETA:  6s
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
#> ℹ Processing GBIF occurrences for Exidia glandulosa
#> 
#> ■■■■■■■■■■■■■■■                   47% | ETA:  5s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■        82% | ETA:  2s
#> 
#> ℹ Processing GBIF occurrences for Peniophorella pubera
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■        82% | ETA:  2s
#> ℹ Processing GBIF occurrences for Auricularia mesenterica
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■        82% | ETA:  2s
#> ℹ Processing GBIF occurrences for Hericium coralloides
#> 
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■        82% | ETA:  2s
#> ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> 
#> ℹ Processing GBIF occurrences for Xylodon flaviporus
#> 
#> Cleaning suppress 0 taxa and 25 samples.
```

×

**Warnings**

``` popup-pre
#> Warning in cc_outl(otl_test, lon = lon, lat = lat, species = species, method =
#> outliers_method, : Species with fewer than 7 unique records will not be tested.
```

``` r
data_complete <- data_fungi_mini |>
  # 1. Clean names
  gna_verifier_pq(data_sources = 210) |>
  # 2. Check occurrences
  tax_occur_check_pq(
    longitude = 2.3, latitude = 48.8,
    radius_km = 100
  ) |>
  subset_taxa(as.numeric(count_in_radius) > 0) |> # Keep only taxa known in a radius of 100km
  # 3. Add GBIF occurrence data
  tax_gbif_occur_pq() |>
  # 4. Filter based on frequency in samples (Keep taxa in >2 samples)
  filter_taxa(function(x) sum(x > 0) > 2, prune = TRUE) |>
  # 5. Remove empty samples and taxa
  clean_pq()
```

``` r
data_complete@tax_table[1:5, ]
```

    #> Taxonomy Table:     [5 taxa by 34 taxonomic ranks]:
    #>       Domain  Phylum          Class            Order           
    #> ASV8  "Fungi" "Basidiomycota" "Agaricomycetes" "Russulales"    
    #> ASV18 "Fungi" "Basidiomycota" "Agaricomycetes" "Russulales"    
    #> ASV26 "Fungi" "Basidiomycota" "Agaricomycetes" "Russulales"    
    #> ASV29 "Fungi" "Basidiomycota" "Agaricomycetes" "Auriculariales"
    #> ASV32 "Fungi" "Basidiomycota" "Agaricomycetes" "Cantharellales"
    #>       Family                              Genus            Species        
    #> ASV8  "Stereaceae"                        "Stereum"        "ostrea"       
    #> ASV18 "Stereaceae"                        "Stereum"        "ostrea"       
    #> ASV26 "Stereaceae"                        "Stereum"        "hirsutum"     
    #> ASV29 "Exidiaceae"                        "Basidiodendron" "eyrei"        
    #> ASV32 "Cantharellales_fam_Incertae_sedis" "Sistotrema"     "oblongisporum"
    #>       Trophic.Mode             Guild                             Trait      
    #> ASV8  "Saprotroph"             "Undefined Saprotroph"            "White Rot"
    #> ASV18 "Saprotroph"             "Undefined Saprotroph"            "White Rot"
    #> ASV26 "Saprotroph"             "Undefined Saprotroph"            "White Rot"
    #> ASV29 "Saprotroph"             "Undefined Saprotroph"            "NULL"     
    #> ASV32 "Saprotroph-Symbiotroph" "Ectomycorrhizal-Wood Saprotroph" "White Rot"
    #>       Confidence.Ranking Genus_species             
    #> ASV8  "Probable"         "Stereum_ostrea"          
    #> ASV18 "Probable"         "Stereum_ostrea"          
    #> ASV26 "Probable"         "Stereum_hirsutum"        
    #> ASV29 "Probable"         "Basidiodendron_eyrei"    
    #> ASV32 "Possible"         "Sistotrema_oblongisporum"
    #>       currentName                                             
    #> ASV8  "Stereum ostrea (Blume & T.Nees) Fr., 1838"             
    #> ASV18 "Stereum ostrea (Blume & T.Nees) Fr., 1838"             
    #> ASV26 "Stereum hirsutum (Willd.) Pers., 1800"                 
    #> ASV29 "Basidiodendron eyrei (Wakef.) Luck-Allen, 1963"        
    #> ASV32 "Sistotrema oblongisporum M.P.Christ. & Hauerslev, 1960"
    #>       currentCanonicalSimple     currentCanonicalSimple_dataSourceId
    #> ASV8  "Stereum ostrea"           "210"                              
    #> ASV18 "Stereum ostrea"           "210"                              
    #> ASV26 "Stereum hirsutum"         "210"                              
    #> ASV29 "Basidiodendron eyrei"     "210"                              
    #> ASV32 "Sistotrema oblongisporum" "210"                              
    #>       currentCanonicalSimple_dataSourceTitleShort genusEpithet    
    #> ASV8  "TAXREF"                                    "Stereum"       
    #> ASV18 "TAXREF"                                    "Stereum"       
    #> ASV26 "TAXREF"                                    "Stereum"       
    #> ASV29 "TAXREF"                                    "Basidiodendron"
    #> ASV32 "TAXREF"                                    "Sistotrema"    
    #>       specificEpithet genusSpeciesEpithet        namePublishedInYear
    #> ASV8  "ostrea"        "Stereum ostrea"           "1838"             
    #> ASV18 "ostrea"        "Stereum ostrea"           "1838"             
    #> ASV26 "hirsutum"      "Stereum hirsutum"         "1800"             
    #> ASV29 "eyrei"         "Basidiodendron eyrei"     "1963"             
    #> ASV32 "oblongisporum" "Sistotrema oblongisporum" "1960"             
    #>       authorship                bracketauthorship scientificNameAuthorship 
    #> ASV8  "Fr."                     "Blume & T.Nees"  "(Blume & T.Nees) Fr."   
    #> ASV18 "Fr."                     "Blume & T.Nees"  "(Blume & T.Nees) Fr."   
    #> ASV26 "Pers."                   "Willd."          "(Willd.) Pers."         
    #> ASV29 "Luck-Allen"              "Wakef."          "(Wakef.) Luck-Allen"    
    #> ASV32 "M.P.Christ. & Hauerslev" NA                "M.P.Christ. & Hauerslev"
    #>       count_in_radius closest_distance_km mean_distance_km total_count_in_world
    #> ASV8  "  1"           "40.88"             "40.88"          "  8526"            
    #> ASV18 "  1"           "40.88"             "40.88"          "  8526"            
    #> ASV26 "425"           " 5.83"             "56.02"          "118485"            
    #> ASV29 "  3"           "51.95"             "55.49"          "   891"            
    #> ASV32 "  1"           "49.56"             "49.56"          "   982"            
    #>       search_radius closest_point_lat closest_point_lon sample_point_lat
    #> ASV8  "100"         "48.43261"        "2.278890"        "48.8"          
    #> ASV18 "100"         "48.43261"        "2.278890"        "48.8"          
    #> ASV26 "100"         "48.76022"        "2.248180"        "48.8"          
    #> ASV29 "100"         "48.40650"        "2.680920"        "48.8"          
    #> ASV32 "100"         "48.42400"        "2.662000"        "48.8"          
    #>       sample_point_lon Global_occurences taxa_name                 
    #> ASV8  "2.3"            " 12133"          "Stereum ostrea"          
    #> ASV18 "2.3"            " 12133"          "Stereum ostrea"          
    #> ASV26 "2.3"            "125830"          "Stereum hirsutum"        
    #> ASV29 "2.3"            "  1197"          "Basidiodendron eyrei"    
    #> ASV32 "2.3"            "  1193"          "Sistotrema oblongisporum"

This approach provides a robust framework for validating taxa presence
and improving the reliability of your microbiome or environmental DNA
analyses.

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
    #> [1] leafpop_0.1.0           leaflet_2.2.3           purrr_1.2.2            
    #> [4] taxinfo_0.5.0.9000      MiscMetabar_0.19.0.9000 dplyr_1.2.1            
    #> [7] ggplot2_4.0.4           phyloseq_1.56.0        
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
    #>  [28] webshot2_0.1.2          Matrix_1.7-6            R6_2.6.1               
    #>  [31] fastmap_1.2.0           magic_1.6-1-1           rbibutils_2.4.1        
    #>  [34] digest_0.6.39           mapview_2.11.4          ps_1.9.3               
    #>  [37] S4Vectors_0.50.3        leafem_0.2.5            textshaping_1.1.0      
    #>  [40] crosstalk_1.2.2         vegan_2.7-8             labeling_0.4.3         
    #>  [43] urltools_1.7.3.1        abind_1.4-8             NMOF_2.12-0            
    #>  [46] httr_1.4.9              mgcv_1.9-5              compiler_4.6.1         
    #>  [49] proxy_0.4-29            bit64_4.8.6             withr_3.0.3            
    #>  [52] brew_1.0-10             S7_1.0.0                DBI_1.4.0              
    #>  [55] maps_3.4.4              MASS_7.3-66             gbif.range_1.9.2       
    #>  [58] classInt_0.4-11         biomformat_1.40.0       permute_0.10-1         
    #>  [61] chromote_0.5.1          oai_0.4.0               tools_4.6.1            
    #>  [64] units_1.0-1             otel_0.3.0              ape_5.8-1              
    #>  [67] rgbif_3.9.0             glue_1.8.1              satellite_1.0.6        
    #>  [70] promises_1.5.0          nlme_3.1-172            grid_4.6.1             
    #>  [73] sf_1.1-3                cluster_2.1.8.3         reshape2_1.4.5         
    #>  [76] ade4_1.7-24             generics_0.1.4          leaflet.providers_3.0.0
    #>  [79] gtable_0.3.6            tzdb_0.5.0              class_7.3-24           
    #>  [82] websocket_1.4.4         tidyr_1.3.2             data.table_1.18.6.1    
    #>  [85] hms_1.1.4               sp_2.2-4                xml2_1.6.0             
    #>  [88] utf8_1.2.6              XVector_0.52.0          BiocGenerics_0.58.1    
    #>  [91] ggrepel_0.9.8           foreach_1.5.2           pillar_1.11.1          
    #>  [94] stringr_1.6.0           vroom_1.7.1             later_1.4.8            
    #>  [97] rglobi_0.3.6            splines_4.6.1           lattice_0.23-1         
    #> [100] FNN_1.1.4.1             gmp_0.7-5.1             survival_3.8-13        
    #> [103] bit_4.6.0               tidyselect_1.2.1        pbapply_1.7-5          
    #> [106] Biostrings_2.80.2       knitr_1.52              IRanges_2.46.0         
    #> [109] Seqinfo_1.2.0           svglite_2.2.2           crul_1.6.0             
    #> [112] stats4_4.6.1            xfun_0.63               wikitaxa_0.5.0         
    #> [115] Biobase_2.72.0          taxize_0.10.1           stringi_1.8.9          
    #> [118] lazyeval_0.2.3          evaluate_1.0.5          codetools_0.2-20       
    #> [121] httpcode_0.3.0          tibble_3.3.1            cli_3.6.6              
    #> [124] RcppParallel_6.2.1      geometry_0.5.2          systemfonts_1.3.4      
    #> [127] Rdpack_2.6.6            processx_3.10.0         jquerylib_0.1.4        
    #> [130] Rcpp_1.1.2              rnaturalearth_1.2.0     triebeard_0.4.1        
    #> [133] png_0.1-9               parallel_4.6.1          readr_2.2.0            
    #> [136] openalexR_3.1.2         mclust_6.1.4            ClusterR_1.3.7         
    #> [139] WikipediR_1.7.1         bitops_1.1-0            scales_1.4.0           
    #> [142] e1071_1.7-17            crayon_1.5.3            geosphere_1.6-8        
    #> [145] rlang_1.3.0
