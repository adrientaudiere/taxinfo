# Fetch GBIF occurrences of taxa in the bounding box of given ecoregions

Behind `sampling = "points"` of
[`tax_check_ecoregion()`](https://adrientaudiere.github.io/taxinfo/reference/tax_check_ecoregion.md):
one
[`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
request per (taxon, ecoregion), restricted to the bounding box of the
ecoregion, so that the number of requests depends on the ecoregions to
test and not on the number of GBIF records of the taxon.

## Usage

``` r
ecoregion_points_fetch(
  gbif_taxa,
  eco_names,
  ecoregions,
  n_occur = 1000,
  country = NULL,
  time_to_sleep = 0.3,
  fetch_page = NULL
)
```

## Arguments

- gbif_taxa:

  (tibble) Resolved GBIF taxa with columns `usageKey` and
  `verbatim_name`.

- eco_names:

  (character) Names (`ECO_NAME`) of the ecoregions to query.

- ecoregions:

  An `sf` object of ecoregions with an `ECO_NAME` column.

- n_occur:

  (numeric) Maximum number of occurrences per taxon, shared equally
  between the ecoregions.

- country:

  (character or `NULL`) ISO 3166-1 alpha-2 country codes used as a
  server-side filter.

- time_to_sleep:

  (numeric) Seconds to sleep before the call (GBIF rate-limiting
  courtesy delay).

- fetch_page:

  (function or `NULL`) `function(taxon_key, limit, geometry)` returning
  one page of occurrences. Defaults to
  [`gbif_occ_search_page()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_occ_search_page.md).

## Value

A tibble of occurrences with `taxon_name` and `usageKey`.
`attr(, "truncated")` lists the (`taxon_name`, `ECO_NAME`) pairs whose
request reached its limit: GBIF holds more records in the bounding box
than were examined.

## Author

Adrien Taudiere
