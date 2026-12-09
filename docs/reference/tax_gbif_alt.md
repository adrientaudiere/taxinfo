# Get altitude range statistics for each taxa from GBIF

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

Retrieve altitude/elevation statistics (minimum, maximum, 5%, 50%, 95%
quantiles, mean and standard deviation) for taxa from GBIF occurrence
data.

Two methods are available:

- **"gbif"** (default): Uses GBIF's Download API (`occ_download()`) to
  retrieve occurrence records with non-null elevation values. This is
  the recommended approach by GBIF for research purposes. **Requires
  GBIF credentials.**

- **"elevatr"**: Computes elevation from GPS coordinates retrieved from
  GBIF using AWS Terrain Tiles via the `elevatr` package. By default,
  the coordinates come from a direct GBIF search capped at `n_coor_alt`
  occurrences per taxon, which needs no GBIF credentials. This provides
  more complete coverage for occurrences that lack elevation data but
  requires the `elevatr` and `rnaturalearth` packages.

## Usage

``` r
tax_gbif_alt(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  add_to_phyloseq = NULL,
  col_prefix = NULL,
  overwrite = FALSE,
  method = c("gbif", "elevatr"),
  elev_zoom = 5,
  n_coor_alt = NULL,
  verbose = TRUE,
  discard_genus_alone = identical(taxonomic_rank, "currentCanonicalSimple"),
  discard_NA = TRUE,
  return_raw = FALSE,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL
)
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

- add_to_phyloseq:

  (logical, default TRUE when physeq is provided, FALSE when taxnames is
  provided) If TRUE, add new column(s) in the tax_table of the phyloseq
  object. Automatically set to TRUE when a phyloseq object is provided
  and FALSE when taxnames is provided. Cannot be TRUE if `taxnames` is
  provided.

- col_prefix:

  A character string to be added as a prefix to the new columns names
  added to the tax_table slot of the phyloseq object (default: NULL).

- overwrite:

  (logical, default `FALSE`) What to do when a new column already exists
  in the `tax_table`, for instance when the function is run a second
  time on its own result. If `FALSE`, the function stops; if `TRUE`, the
  existing columns are replaced. A `col_prefix` adds the new columns
  under other names instead.

- method:

  (character, default "gbif") Method to retrieve elevation data:

  - "gbif": Use GBIF's Download API with `pred_notnull("elevation")` to
    retrieve only records with elevation data. This is the recommended
    approach by GBIF for research. **Requires GBIF credentials** (see
    Details).

  - "elevatr": Compute elevation from GPS coordinates using AWS Terrain
    Tiles. Requires the `elevatr` and `rnaturalearth` packages.

- elev_zoom:

  (numeric, default 5) Zoom level for AWS Terrain Tiles. Only used when
  `method = "elevatr"`. Higher values give finer resolution but are
  slower. Range: 1-14. See
  [`elevatr::get_elev_point()`](https://rdrr.io/pkg/elevatr/man/get_elev_point.html)
  for details.

- n_coor_alt:

  (int, default NULL) Number of occurrences used per taxon.

  - With `method = "gbif"`, the occurrences are sampled after the
    download; `NULL` uses all of them.

  - With `method = "elevatr"`, it is the limit of the GBIF search:
    `NULL` stands for 1000, and at most `n_coor_alt` occurrences per
    taxon are fetched (about one second per 100 occurrences, before the
    elevation lookup). These are the first records returned by GBIF, not
    a random sample. `Inf` fetches every occurrence through the Download
    API instead, which requires GBIF credentials and takes several
    minutes for a widespread taxon.

- verbose:

  (logical, default TRUE) If TRUE, prompt some messages.

- discard_genus_alone:

  (logical, default `TRUE` when
  `taxonomic_rank == "currentCanonicalSimple"`). Passed to
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md).

- discard_NA:

  (logical, default `TRUE`). Passed to
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md).

- return_raw:

  (logical, default FALSE) If TRUE, return the elevation of each GBIF
  occurrence used, as a long tibble with columns `canonicalName` and
  `elevation` (one row per occurrence), instead of the per-taxon
  statistics. `add_to_phyloseq` is then ignored. This is the input
  expected by
  [`plot_tax_alt_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_alt_pq.md).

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

## Value

Either a tibble (if add_to_phyloseq = FALSE) or a new phyloseq object,
if add_to_phyloseq = TRUE, with new column(s) in the tax_table. The
returned data includes: altitude_min, altitude_max, altitude_q05,
altitude_q50, altitude_q95, altitude_mean, altitude_sd,
altitude_n_records, and canonicalName. When `method = "elevatr"`, also
includes altitude_n_ocean (number of points detected in ocean). The
column `canonicalName` holds the submitted name, which can differ from
the name GBIF matched (a name matched at a higher rank, for example). If
`return_raw = TRUE`, a long tibble of occurrence elevations.

## Details

### Method "gbif" (default)

This method uses GBIF's Download API via
[`rgbif::occ_download()`](https://docs.ropensci.org/rgbif/reference/occ_download.html)
with the following predicates:

- `pred_in("taxonKey", gbif_taxon_keys)` - Filter by taxon keys

- `pred("hasCoordinate", TRUE)` - Only records with coordinates

- `pred("hasGeospatialIssue", FALSE)` - Exclude records with geospatial
  issues

- `pred_notnull("elevation")` - Only records with elevation data

This is the recommended approach by GBIF for research purposes as it
provides citable downloads with DOIs.

**GBIF credentials are required.** You must:

1.  Register at <https://www.gbif.org/user/register>

2.  Store credentials in your `.Renviron` file:

    - `GBIF_USER=your_username`

    - `GBIF_PWD=your_password`

    - `GBIF_EMAIL=your_email`

3.  See <https://docs.ropensci.org/rgbif/reference/occ_download.html>
    for more details.

Note: Downloads are asynchronous and may take some time to complete.

### Method "elevatr"

This method retrieves GPS coordinates from GBIF occurrence records and
computes elevation using AWS Terrain Tiles via the `elevatr` package.
This provides more complete coverage than relying on GBIF's elevation
field.

The coordinates come from
[`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html),
capped at `n_coor_alt` occurrences per taxon (1000 by default), so no
GBIF credentials are needed. The first records returned by GBIF are not
a random sample of the range of a taxon: for a result based on every
occurrence, use `n_coor_alt = Inf` (Download API) or `method = "gbif"`.

The elevation lookup downloads the terrain tiles covering the extent of
the occurrences: for a taxon with a worldwide range and `elev_zoom = 5`,
it takes about a minute and a half, almost whatever `n_coor_alt`.

Ocean points are detected using land boundaries from `rnaturalearth` and
are reported in the `altitude_n_ocean` column. A warning is issued if
ocean points are detected for a taxon.

Please cite `rgbif` package. When using method "elevatr", also cite
`elevatr` and `rnaturalearth` packages.

## See also

[`rgbif::occ_download()`](https://docs.ropensci.org/rgbif/reference/occ_download.html),
[`elevatr::get_elev_point()`](https://rdrr.io/pkg/elevatr/man/get_elev_point.html),
[`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
[`plot_tax_gbif_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_gbif_pq.md),
[`plot_tax_alt_pq()`](https://adrientaudiere.github.io/taxinfo/reference/plot_tax_alt_pq.md)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
data_fungi_mini_cleanNames <-
  gna_verifier_pq(data_fungi_mini)

# Get altitude range statistics using GBIF Download API (default)
# Note: Requires GBIF credentials (GBIF_USER, GBIF_PWD, GBIF_EMAIL)
# Register at https://www.gbif.org/user/register
data_fungi_mini_alt <- tax_gbif_alt(data_fungi_mini_cleanNames,
  add_to_phyloseq = FALSE
)

# Using taxnames vector (returns a tibble)
altitude_gbif <- tax_gbif_alt(
  taxnames = c("Amanita muscaria", "Boletus edulis")
)

# Use elevatr method to compute elevation from GPS coordinates
# (provides more coverage, no GBIF credentials needed: the coordinates
# come from a search capped at n_coor_alt occurrences per taxon)
altitude_elevatr <- tax_gbif_alt(
  taxnames = c("Amanita muscaria"),
  method = "elevatr",
  n_coor_alt = 100,
  verbose = FALSE
)

# Add altitude data to phyloseq object
data_fungi_mini_with_alt <- tax_gbif_alt(data_fungi_mini_cleanNames)

data_fungi_mini_with_alt@tax_table |>
  as.data.frame() |>
  tibble() |>
  filter(as.numeric(altitude_n_records) > 100) |>
  distinct(taxa_name, .keep_all = TRUE) |>
  ggplot(aes(y = as.numeric(altitude_mean), x = taxa_name, fill = Guild)) +
  geom_col() +
  coord_flip() +
  geom_errorbar(
    aes(ymin = as.numeric(altitude_q05), ymax = as.numeric(altitude_q95)),
    width = 0.2
  ) +
  geom_label(aes(label = paste0("n=", altitude_n_records)), size = 2) +
  labs(
    title = "Mean altitude with 5%-95% quantiles (only taxa with >100 records)",
    subtitle = "Labels depict the number of gbif records with altitude data, \n
    color depict ecological Guild",
    x = "Taxa names",
    fill = "Guild"
  ) +
  theme(legend.position = "bottom")
} # }
```
