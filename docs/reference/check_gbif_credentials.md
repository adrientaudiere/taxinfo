# Abort if GBIF credentials are missing

Internal helper that stops with an informative message (registration
link and `.Renviron` guidance) when the GBIF credentials required by the
Download API are not set. Used by
[`gbif_download()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_download.md)
and every function that relies on
[`rgbif::occ_download()`](https://docs.ropensci.org/rgbif/reference/occ_download.html)
/
[`rgbif::occ_download_sql()`](https://docs.ropensci.org/rgbif/reference/occ_download_sql.html).

## Usage

``` r
check_gbif_credentials()
```

## Value

Invisibly `TRUE` when credentials are available; otherwise aborts.

## Author

Adrien Taudiere
