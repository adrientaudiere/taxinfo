# Single GBIF download for [`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md)

Single GBIF download for
[`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md)

## Usage

``` r
gbif_occur_coords_download(
  gbif_taxa,
  n_occur,
  keep_cols,
  method = "download",
  country = NULL,
  year_gte = NULL,
  year_lte = NULL,
  geometry = NULL,
  verbose = TRUE,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL
)
```

## Arguments

- gbif_taxa:

  (tibble) Resolved GBIF taxa with `usageKey`, `canonicalName` and
  `verbatim_name`.

- n_occur:

  (numeric, default `1000`). Maximum number of occurrences to keep per
  taxon. With `method = "search"` this is a server-side limit; with the
  download methods it is applied as a local sample after import (a
  warning is issued when a taxon exceeded `n_occur`).

- keep_cols:

  (character) Occurrence columns to retain.

- method:

  (character, default `"download"`). How occurrences are fetched.
  **Prefer `"download"` whenever GBIF credentials are available**: a
  single asynchronous request for all taxa is much lighter for the GBIF
  infrastructure than repeated
  [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
  calls, it is not capped, it mints a citable DOI and `n_occur` is then
  a random sample of all the records. Keep `"search"` for quick looks at
  a few taxa.

  - `"download"`: a single
    [`rgbif::occ_download()`](https://docs.ropensci.org/rgbif/reference/occ_download.html)
    request for all taxa at once (no 100,000-record cap, mints a citable
    DOI). **Requires GBIF credentials** (see
    [`check_gbif_credentials()`](https://adrientaudiere.github.io/taxinfo/reference/check_gbif_credentials.md)).

  - `"download_sql"`:
    [`rgbif::occ_download_sql()`](https://docs.ropensci.org/rgbif/reference/occ_download_sql.html)
    with server-side column selection and `WHERE` filtering (gated
    preview, must be enabled for your account). **Requires GBIF
    credentials.** Because GBIF SQL `taxonkey` is not hierarchical, this
    method matches `taxonkey`/`specieskey` directly and may under-return
    records for names matched at a higher rank (`HIGHERRANK`); use
    `"download"` if you need full hierarchical coverage.

  - `"search"`: the legacy per-taxon
    [`rgbif::occ_search()`](https://docs.ropensci.org/rgbif/reference/occ_search.html)
    loop (fast, capped at 100,000 records, no credentials). The
    `n_occur` records are the first ones returned by GBIF, **not a
    random sample**.

- country:

  (character vector, default `NULL`). Optional ISO 3166-1 alpha-2
  country codes (e.g. `"FR"` or `c("FR", "CH")`) used as a server-side
  filter by the three methods.

- year_gte, year_lte:

  (numeric, default `NULL`). Optional inclusive year bounds used as
  server-side filters for the download methods.

- geometry:

  (character, default `NULL`). Optional WKT polygon used as a
  server-side spatial filter for `method = "download"` (via
  [`rgbif::pred_within()`](https://docs.ropensci.org/rgbif/reference/download_predicate_dsl.html)).
  Not supported with `method = "download_sql"`.

- verbose:

  (logical, default `TRUE`). If `TRUE`, print progress messages.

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

A tibble of occurrences with `taxon_name` and `usageKey`, or `NULL`.

## Author

Adrien Taudiere
