# Taxa occurrences check within a radius using GBIF data

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

Performs a species occurrence check within a fixed radius around a GPS
point using GBIF occurrence data.

## Usage

``` r
tax_occur_check(
  taxa_name,
  longitude,
  latitude,
  radius_km = 50,
  method = c("download", "search"),
  circle_form = TRUE,
  clean_coord = TRUE,
  info_names = c("decimalLongitude", "decimalLatitude", "country", "year",
    "scientificName", "recordedBy", "gbifRegion"),
  return_all_occ = FALSE,
  verbose = TRUE,
  clean_coord_verbose = FALSE,
  n_occur = 1000,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL,
  ...
)
```

## Arguments

- taxa_name:

  Character. Scientific name of the species to check.

- longitude:

  Numeric. Longitude of the test point in decimal degrees.

- latitude:

  Numeric. Latitude of the test point in decimal degrees.

- radius_km:

  Numeric. Search radius in kilometers (default: 50).

- method:

  (character, default `"download"`). How occurrences are fetched:

  - `"download"`: a single
    [`rgbif::occ_download()`](https://docs.ropensci.org/rgbif/reference/occ_download.html)
    request constrained to the search bounding box (mints a citable
    DOI). **Requires GBIF credentials** (see
    [`check_gbif_credentials()`](https://adrientaudiere.github.io/taxinfo/reference/check_gbif_credentials.md)).

  - `"search"`: the legacy
    [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
    call (fast, capped at `n_occur` records, no credentials).

- circle_form:

  (Logical, default: TRUE). Whether to use a circular search area. If
  FALSE, a square bounding box is used.

- clean_coord:

  (Logical, default: TRUE). Whether to clean coordinates using
  CoordinateCleaner

- info_names:

  Character vector. Columns to select from GBIF data
  (default:c("decimalLongitude", "decimalLatitude", "country", "year",
  "scientificName", "recordedBy", "gbifRegion")). Note that
  "scientificName", "decimalLongitude" and "decimalLatitude" are
  required. With `method = "download"`, `"country"` is mapped to
  `"countryCode"` and download-only absent columns (e.g. `"gbifRegion"`)
  are silently dropped.

- return_all_occ:

  (Logical, default: FALSE). If TRUE, return all occurrences found
  within the radius in a data frame called "occ_data" in the resulting
  list.

- verbose:

  (Logical, default: TRUE). Whether to print progress messages.

- clean_coord_verbose:

  (Logical, default: FALSE). Whether to print messages from
  CoordinateCleaner.

- n_occur:

  Numeric (default: 1000). Maximum number of occurrences to retrieve
  from GBIF. A server-side limit with `method = "search"`; applied as a
  local sample after import with `method = "download"`.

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

  Additional parameters passed to
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  (only used when `method = "search"`).

## Value

A list containing:

- count_in_radius: Number of occurrences found within the radius

- closest_distance_km: Distance to the closest occurrence in kilometers

- mean_distance_km: Mean distance to all occurrences in kilometers

- total_count_in_world: Total number of occurrences with coordinates
  worldwide

- search_radius: The search radius used (in kilometers)

- closest_point_lat: Latitude of the closest occurrence

- closest_point_lon: Longitude of the closest occurrence

- sample_point_lat: Latitude of the tested point

- sample_point_lon: Longitude of the tested point

- occ_data (optional, if `return_all_occ` is TRUE): Data frame of all
  occurrences found within the radius

## Coordinate cleaning

With `clean_coord = TRUE`, the occurrences are converted to a plain data
frame before they are passed to
[`CoordinateCleaner::clean_coordinates()`](https://ropensci.github.io/CoordinateCleaner/reference/clean_coordinates.html).
Given a tibble that holds several species, the outlier test of
CoordinateCleaner (seen in version 3.0.1) numbers the rows within each
species, then removes the flagged row numbers from the whole table. The
outliers of one species are thus removed from another one: the result
depends on the order of the rows, and a taxon with few records can lose
all of them when it is queried along with a taxon with many records.
Results obtained with `clean_coord = TRUE` and an earlier version of
taxinfo may be affected, e.g. a number of occurrences that decreases
when the search radius increases.

## See also

[`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
[`tax_occur_multi_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_multi_check_pq.md),
[`rgbif::occ_download()`](https://docs.ropensci.org/rgbif/reference/occ_download.html)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
# Check for Oak species near Paris
long <- 2.3522
lat <- 48.8566

Q_rob_in_Paris <- tax_occur_check("Quercus robur", long, lat, radius_km=10)
Q_rob_in_Paris

tax_occur_check("Trametopsis brasiliensis", long, lat, radius_km=100)


# Visualize occurrences around Paris for Fagus sylvatica
res_occ <- tax_occur_check("Fagus sylvatica", long, lat, radius_km=20,
  return_all_occ = TRUE
)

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
  setView(lat, long, zoom = 12) |>
  fitBounds(
    lat1 = as.vector(sf::st_bbox(occ_data_sf))[2],
    lng1 = as.vector(sf::st_bbox(occ_data_sf))[1],
    lat2 = as.vector(sf::st_bbox(occ_data_sf))[4],
    lng2 = as.vector(sf::st_bbox(occ_data_sf))[3]
  ) |>
  leaflet::addCircles(data = occ_data_sf, color = "blue", stroke = 1, opacity = 0.8) |>
  leaflet::addCircleMarkers(lat, long, color = "orange", radius = 2, opacity = 1)
} # }
```
