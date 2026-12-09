# Checklist-pinned [`rgbif::name_backbone()`](https://docs.ropensci.org/rgbif/reference/name_backbone.html)

Same interface as
[`rgbif::name_backbone()`](https://docs.ropensci.org/rgbif/reference/name_backbone.html),
with the checklist pinned as in
[`gbif_backbone_checklist()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_backbone_checklist.md).

## Usage

``` r
gbif_backbone(name, checklist = NULL, ...)
```

## Arguments

- name:

  (character) Name to match.

- checklist:

  Checklist spec, see
  [`gbif_checklist_key()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_checklist_key.md).

- ...:

  Passed on to
  [`rgbif::name_backbone()`](https://docs.ropensci.org/rgbif/reference/name_backbone.html).

## Author

Adrien Taudiere
