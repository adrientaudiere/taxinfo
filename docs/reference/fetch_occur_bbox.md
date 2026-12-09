# Fetch GBIF occurrences for one taxon within a bounding box

Fetch GBIF occurrences for one taxon within a bounding box

## Usage

``` r
fetch_occur_bbox(
  taxon_key,
  bbox,
  method = "download",
  n_occur = 1000,
  verbose = TRUE,
  ...
)
```

## Arguments

- taxon_key:

  (integer) GBIF usage key.

- bbox:

  (list) Bounding box with `xmin`, `xmax`, `ymin`, `ymax`.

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

- n_occur:

  Numeric (default: 1000). Maximum number of occurrences to retrieve
  from GBIF. A server-side limit with `method = "search"`; applied as a
  local sample after import with `method = "download"`.

- verbose:

  (Logical, default: TRUE). Whether to print progress messages.

- ...:

  Additional parameters passed to
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  (only used when `method = "search"`).

## Value

A list with `data` (occurrence data frame) and `count` (number of
records in the bounding box).

## Author

Adrien Taudiere
