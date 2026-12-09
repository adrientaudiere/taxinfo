# Resolve names to GBIF taxa

Runs
[`gbif_backbone_checklist()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_backbone_checklist.md)
and keeps, one row per (`usageKey`, `canonicalName`, `verbatim_name`):

- the `EXACT` matches;

- the `VARIANT` matches (a spelling variant, e.g. *Gautiera citrina* for
  *Gautieria citrina*), which GBIF only returns as its main match when
  no other candidate competes: `canonicalName` then holds the name as
  GBIF spells it, and a message lists every pair (queried name, GBIF
  name). After
  [`gna_verifier_pq()`](https://adrientaudiere.github.io/taxinfo/reference/gna_verifier_pq.md),
  these are mostly spelling differences between the GNA data source and
  the GBIF checklist (e.g. *Gautiera* in TAXREF, *Gautieria* in COL XR).
  Neither the GBIF confidence nor the edit distance tells such a variant
  from another species with a close name (*Inocybe umbrosa* for *Inocybe
  umbrina*: confidence 93, edit distance 2), so no threshold is applied:
  check the listed pairs;

- for a name shared by homonyms (same name, different authors), which
  GBIF matches at their common higher rank, the only accepted homonym
  when the others are synonyms (see `gbif_higherrank`);

- the other `HIGHERRANK` matches with `gbif_higherrank = TRUE`.

## Usage

``` r
gbif_match_taxa(
  taxnames,
  checklist = NULL,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL
)
```

## Arguments

- taxnames:

  (character) Names to match.

- checklist:

  Checklist spec, see
  [`gbif_checklist_key()`](https://adrientaudiere.github.io/taxinfo/reference/gbif_checklist_key.md).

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

A tibble with columns `usageKey`, `canonicalName` and `verbatim_name`.

## Details

When no name matches, GBIF returns neither a `usageKey` nor a
`canonicalName` column; the result is then a zero-row tibble with these
three columns, so callers can rely on them, and a warning alert is shown
(callers then skip every GBIF occurrence call and return their usual,
empty output).

## Author

Adrien Taudiere
