# GBIF checklist compatibility layer for rgbif 3.9.0 (COL Extended Release)

[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

Converts legacy GBIF Backbone numeric taxon keys (e.g. `5231190`,
*Passer domesticus*) to Catalogue of Life Extended Release ("COL XR")
alpha-numeric keys (e.g. `"4DXXM"`), the identifiers returned by `rgbif`
3.9.0 and later by default. Each key is matched by GBIF with
[`rgbif::gbif_to_col()`](https://docs.ropensci.org/rgbif/reference/gbif_to_col.html);
the key of the matched COL XR usage is returned. A backbone synonym is
therefore converted to its accepted COL XR name (e.g. `5451774`,
*Agaricus muscarius*, gives `"5TYZ9"`, *Amanita muscaria*).

## Usage

``` r
gbif_key_to_col(keys)
```

## Arguments

- keys:

  A vector of GBIF Backbone numeric taxon keys (numeric or character),
  or a data frame with a `usageKey` column of such keys (e.g. the output
  of
  [`rgbif::name_backbone_checklist()`](https://docs.ropensci.org/rgbif/reference/name_backbone_checklist.html)
  with rgbif \< 3.9.0). `NA` keys are allowed.

## Value

For a vector, a character vector of COL XR keys with the length and
order of `keys` (`NA` for `NA` keys and for keys without a COL XR
match). For a data frame, the input data frame with an added `col_key`
column. Requires `rgbif` \>= 3.9.0 (`gbif_to_col()`).

## GBIF checklist migration (rgbif 3.9.0)

Since `rgbif` 3.9.0 the default GBIF taxonomy is the COL Extended
Release (checklistKey `"7ddf754f-d193-4cc9-b351-99906754a03b"`) instead
of the legacy GBIF Backbone (`"d7dddbf4-2cf0-4f39-9b2a-bb099caae36c"`),
and taxon keys become alpha-numeric. taxinfo routes every key-resolving
call site through a pinning wrapper so its behaviour does not silently
change across rgbif versions (the `checklistKey` pin is only sent when
it differs from the checklist the installed rgbif uses by default). The
checklist used by the `tax_*` functions is controlled by:

- the `taxinfo.gbif_checklist` option (`"colxr"` or `"backbone"`), e.g.
  `options(taxinfo.gbif_checklist = "backbone")`. When the option is
  unset, taxinfo follows the checklist your installed rgbif uses by
  default (the GBIF Backbone before rgbif 3.9.0, COL XR from 3.9.0 on)
  and sends no `checklistKey`, so requests stay identical to plain rgbif
  calls;

- the `checklist` argument of the functions whose downstream GBIF calls
  require legacy backbone keys
  ([`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md)
  and
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md):
  [`rgbif::name_usage()`](https://docs.ropensci.org/rgbif/reference/name_usage.html)
  is a GBIF-Backbone API and cannot resolve COL XR keys), which default
  to `"backbone"`.

GBIF occurrence queries interpret taxon keys in the installed rgbif's
default checklist, so taxinfo sends the `checklistKey` of the resolved
keys (numeric keys: GBIF Backbone, alpha-numeric keys: COL XR) whenever
it differs from that default. Predicate downloads of COL XR keys
therefore require rgbif \>= 3.9.0, and `method = "download_sql"`
re-matches COL XR taxa in the GBIF Backbone because the SQL `taxonkey` /
`specieskey` columns only hold backbone keys.

Use `gbif_key_to_col()` to migrate stored numeric keys to COL XR keys.

## See also

[`tax_gbif_occur_coords()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_coords.md),
[`rgbif::name_backbone_checklist()`](https://docs.ropensci.org/rgbif/reference/name_backbone_checklist.html)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
# Migrate stored numeric keys to COL XR alpha-numeric keys
gbif_key_to_col(c(5231190, 5451774))
#> [1] "4DXXM" "5TYZ9"

# Add a `col_key` column to a table of backbone keys
gbif_key_to_col(data.frame(usageKey = c(5231190, NA, 5451774)))
} # }
```
