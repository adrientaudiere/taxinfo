# Re-express resolved GBIF taxa with GBIF Backbone keys

GBIF SQL downloads filter on the literal \`taxonkey\` / \`specieskey\`
occurrence columns, which always hold GBIF Backbone numeric keys. Taxa
resolved in another checklist (COL XR) are therefore re-matched by name
in the GBIF Backbone; taxa without a backbone match are dropped with a
warning.

## Usage

``` r
gbif_taxa_to_backbone(
  gbif_taxa,
  verbose = TRUE,
  gbif_higherrank = FALSE,
  gbif_kingdom = NULL
)
```

## Arguments

- gbif_taxa:

  (tibble) Resolved taxa with \`usageKey\` and \`verbatim_name\`.

- verbose:

  (logical) Report the re-matching and the dropped taxa.

- gbif_higherrank:

  (logical, default \`FALSE\`) What to do with a name that GBIF does not
  know and only matches at a higher rank (e.g. the genus of an unknown
  species, \`matchType\` \`"HIGHERRANK"\`). If \`FALSE\` (recommended),
  the name is left out and gets \`NA\`. If \`TRUE\`, the name is kept
  and gets the values of the higher-rank taxon, e.g. the occurrences of
  the whole genus. GBIF also falls back to a higher rank for a name
  shared by homonyms (same name, different authors): whatever the value
  of \`gbif_higherrank\`, such a name gets its homonym if exactly one of
  them is accepted and the others are synonyms (e.g. \*Tremella
  mesenterica\* (Schaeff.) Pers., where \*Tremella mesenterica\* Retz.
  is a synonym of \*Auricularia\* species).

- gbif_kingdom:

  (character of length 1, default \`NULL\`) Kingdom sent to GBIF with
  every name (e.g. \`"Fungi"\`), to match a name shared by taxa of
  several kingdoms (e.g. \*Clavulina rugosa\* matches nothing without
  \`gbif_kingdom = "Fungi"\`). If \`NULL\`, names are matched without
  kingdom.

## Value

\`gbif_taxa\` with GBIF Backbone \`usageKey\`s (unchanged when its keys
already are backbone keys).

## Author

Adrien Taudiere
