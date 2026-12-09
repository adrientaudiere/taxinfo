# Verify (and fix) scientific names (Genus species) of a phyloseq object.

[![lifecycle-maturing](https://img.shields.io/badge/lifecycle-maturing-blue)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

A wrapper of
[`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)
apply to phyloseq object

## Usage

``` r
gna_verifier_pq(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = c("Genus", "Species"),
  data_sources = 1,
  all_matches = FALSE,
  capitalize = FALSE,
  species_group = FALSE,
  fuzzy_uninomial = FALSE,
  verbose = TRUE,
  add_to_phyloseq = NULL,
  col_prefix = NULL,
  overwrite = FALSE,
  genus_species_canonical_col = TRUE,
  year_col = TRUE,
  id_col = FALSE,
  data_source_col = TRUE,
  classification_col = FALSE,
  classification_ranks = c("kingdom", "phylum", "class", "order", "family", "genus"),
  authorship_col = TRUE,
  discard_NA = TRUE,
  problematic_chars = "[?\\\\#|&]",
  clean_problematic_chars = TRUE,
  force_recompute = FALSE,
  species_only = TRUE,
  max_age_days = 365
)
```

## Arguments

- physeq:

  (optional) A phyloseq object. Either `physeq` or `taxnames` must be
  provided, but not both.

- taxnames:

  (optional) A character vector of taxonomic names.

- taxonomic_rank:

  (Character) The column(s) present in the @tax_table slot of the
  phyloseq object. Can be a vector of two columns (e.g. the default
  c("Genus", "Species")).

- data_sources:

  (integer or character, default `1`, Catalogue of Life) Global Names
  Architecture (GNA) data source id(s). See
  [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html).
  For example, 1=Catalogue of Life, 3=ITIS, 4=NCBI, 5=Index Fungorum,
  11=GBIF backbone, 13=Catalogue of Life XR and 210=TaxRef. The
  [`vignette("data-sources")`](https://adrientaudiere.github.io/taxinfo/articles/data-sources.md)
  article lists the data source matching each function of taxinfo. The
  function stops for an id that is not in
  [`taxize::gna_data_sources()`](https://docs.ropensci.org/taxize/reference/gna_data_sources.html)
  (the check is skipped when this list cannot be fetched).

  **Use a single data source.** With several ids, such as `c(1, 12)`,
  the GNA Verifier picks the best match of each name from whichever of
  these data sources it comes from, so the result mixes several
  taxonomic backbones: `currentCanonicalSimple` can follow Catalogue of
  Life for one taxon and Encyclopedia of Life for another (the
  `currentCanonicalSimple_dataSourceId` column records which one). To
  keep verifications against several data sources, chain several calls
  with one data source each and a different `col_prefix`, e.g.
  `gna_verifier_pq(physeq, data_sources = 210, col_prefix = "taxref_") |> gna_verifier_pq(data_sources = 11, col_prefix = "gbif_")`:
  each set of columns keeps its own data source.

  The choice of `data_sources` matters and should be adapted to the
  database queried by the downstream function: aligning names to the
  same backbone as the target greatly improves match rates. In
  particular, before the GBIF-based functions
  ([`tax_gbif_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_occur_pq.md),
  [`tax_gbif_alt()`](https://adrientaudiere.github.io/taxinfo/reference/tax_gbif_alt.md),
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md),
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md),
  [`tax_occur_check_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_occur_check_pq.md),
  [`tax_ecoregion_occur_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_ecoregion_occur_pq.md)),
  use the source matching the GBIF checklist they query:
  `data_sources = 11` (GBIF backbone; the default checklist with rgbif
  \< 3.9.0, with `options(taxinfo.gbif_checklist = "backbone")`, and for
  [`tax_iucn_code_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_iucn_code_pq.md)
  and
  [`tax_photos_pq()`](https://adrientaudiere.github.io/taxinfo/reference/tax_photos_pq.md))
  or `data_sources = 13` (Catalogue of Life XR, the checklist used by
  default from rgbif 3.9.0). These functions inform when the sources
  differ (see
  [`check_backbone_pq()`](https://adrientaudiere.github.io/taxinfo/reference/check_backbone_pq.md)).
  The data sources are **not** all refreshed on the same schedule
  (<https://verifier.globalnames.org/data_sources>), so no single source
  is universally best; a stale source can silently miss recently
  described taxa (see `max_age_days`).

- all_matches:

  (Logical) See
  [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)
  documentation.

- capitalize:

  (Logical) See
  [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)
  documentation.

- species_group:

  (Logical) See
  [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)
  documentation.

- fuzzy_uninomial:

  (Logical) See
  [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)
  documentation.

- verbose:

  (logical, default TRUE) If TRUE, prompt some messages.

- add_to_phyloseq:

  (logical, default TRUE when physeq is provided, FALSE when taxnames is
  provided)

  - If FALSE, return a cleaned tibble derived from
    [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)
    output, with columns `submittedName`, `currentName`,
    `currentCanonicalSimple` (and `genusEpithet`/`specificEpithet` when
    `genus_species_canonical_col = TRUE`, `namePublishedInYear` when
    `year_col = TRUE`, authorship columns when `authorship_col = TRUE`),
    plus a column `taxa_names_in_phyloseq`, identical to `submittedName`
    unless `taxnames` is a named vector: it then holds the names of the
    vector.

  - If TRUE return a phyloseq object with amended slot `@taxtable`.
    Cannot be TRUE if `taxnames` is provided. At least three new columns
    are added:

    - **taxa_name**: The character string sent to gna_verifier (e.g.
      `Antrodiella brasiliensis`)

    - **currentName**: The current accepted name (resolve the synonym)
      with authorities at the end of the binomial name (e.g.
      `Trametopsis brasiliensis (Ryvarden & de Meijer) Gomez-Mont. & Robledo)`.

    - **currentCanonicalSimple**: The current accepted name without
      authorities (e.g. `Trametopsis brasiliensis`, `Russula`).

      Other columns can be added depending on the parameters:
      `genus_species_canonical_col` (adds "genusEpithet",
      "specificEpithet", and "genusSpeciesEpithet"), `year_col`,
      `id_col`, `data_source_col`, `authorship_col`.

- col_prefix:

  A character string to be added as a prefix to the new columns names
  added to the tax_table slot of the phyloseq object (default: NULL).

- overwrite:

  (logical, default `FALSE`) What to do when a new column already exists
  in the `tax_table`, for instance when the function is run a second
  time on its own result. If `FALSE`, the function stops; if `TRUE`, the
  existing columns are replaced. A `col_prefix` adds the new columns
  under other names instead.

- genus_species_canonical_col:

  (logical, default TRUE) If TRUE three new columns are added along with
  "currentCanonicalSimple": "genusEpithet", "specificEpithet" and
  "genusSpeciesEpithet". "genusSpeciesEpithet" is identical to
  "currentCanonicalSimple" but is NA when "specificEpithet" is NA or
  empty (i.e. genus-only names are excluded).

- year_col:

  (logical, default TRUE) If TRUE a new column "namePublishedInYear" is
  added with the year of publication.

- id_col:

  (logical, default FALSE) If TRUE, two new columns are added with the
  identifiers of the best match in its data source: "recordId" (the id
  of the matched name, which can be a synonym) and "currentRecordId"
  (the id of the current accepted name). For example, with
  `data_sources = 210` (TaxRef), "recordId" is the TAXREF `CD_NOM` and
  "currentRecordId" is the TAXREF `CD_REF`. With `data_sources = 11`
  (GBIF backbone), they are GBIF taxon keys. When only a genus (or a
  higher rank) was matched, they are set to `NA` if
  `species_only = TRUE` (the default), so that a genus id is never
  reported for a species name, and are the ids of that higher-rank name
  otherwise.

- data_source_col:

  (logical, default TRUE) If TRUE, two new columns record the data
  source of the best match of each taxon:
  "currentCanonicalSimple_dataSourceId" (the GNA data source id, e.g.
  `11` for the GBIF backbone) and
  "currentCanonicalSimple_dataSourceTitleShort" (e.g.
  `"GBIF Backbone Taxonomy"`). They are named after the
  "currentCanonicalSimple" column they document and take the same
  `col_prefix`, so a tax_table verified against several data sources
  (e.g. `col_prefix = "taxref_"` then `col_prefix = "gbif_"`) keeps the
  source of each set of columns. The information is stored per taxon in
  the `tax_table` (so it survives subsetting) and is used by
  [`check_backbone_pq()`](https://adrientaudiere.github.io/taxinfo/reference/check_backbone_pq.md)
  to detect a mismatch between the backbone used to verify the names and
  the database queried by a downstream function.

- classification_col:

  (logical, default FALSE) If TRUE, the classification of the best match
  is added: "classificationPath" and "classificationRanks" (the
  `|`-separated lineage and rank names returned by the GNA Verifier) and
  one column per rank of `classification_ranks` (e.g.
  "classificationKingdom", "classificationGenus"), `NA` when the data
  source does not provide that rank. The lineage is the one of the
  **current** (accepted) name, so it can differ from the submitted name
  when the latter is a synonym. This needs a second request to the GNA
  Verifier API per batch of names, because
  [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)
  drops the classification from its table output.

- classification_ranks:

  (character vector, default
  `c("kingdom", "phylum", "class", "order", "family", "genus")`) Ranks
  extracted into their own column when `classification_col = TRUE`,
  spelled as in the GNA Verifier `classificationRanks` field (lower
  case).

- authorship_col:

  (logical, default TRUE) If TRUE three new columns are added:
  "authorship", "bracketauthorship" and "scientificNameAuthorship".

- discard_NA:

  (logical, default `TRUE`). Passed to
  [`taxonomic_rank_to_taxnames()`](https://adrientaudiere.github.io/taxinfo/reference/taxonomic_rank_to_taxnames.md).

- problematic_chars:

  A regex pattern (character string) to detect characters that are
  problematic for the GNA Verifier API URL. The API pastes names
  pipe-separated into a GET URL path, so characters like `?`
  (query-string delimiter), `\\` (escape), `|` (pipe separator), `#`
  (fragment), or `&` (parameter separator) corrupt the URL and can cause
  a length-mismatch crash in
  [`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html).
  Names containing these characters are reported and, if
  `clean_problematic_chars` is `TRUE`, handled before verification. Set
  to `NULL` to disable detection. Default: `"[?\\\\#|&]"`.

- clean_problematic_chars:

  (logical, default `TRUE`) If `TRUE` (the default), the names that
  match `problematic_chars` are not sent to the GNA Verifier: a warning
  lists them and they get `NA` in the new columns. The `tax_table` keeps
  its original names. If `FALSE`, a warning lists the problematic names
  and they are sent as they are: the batch query can then fail, in which
  case the names are verified one at a time (slower, with a second
  warning) and the problematic ones get no match. The data can also be
  cleaned upstream (e.g. with
  [`MiscMetabar::simplify_taxo()`](https://adrientaudiere.github.io/MiscMetabar/reference/simplify_taxo.html)).

- force_recompute:

  (logical, default `FALSE`) If `TRUE`, remove any existing columns in
  the `tax_table` that would be re-added by this call (i.e. columns
  matching `col_prefix` when `col_prefix` is set, or columns in
  `new_cols` when `col_prefix` is `NULL`) before performing the
  verification. This is useful when re-running `gna_verifier_pq()` on a
  phyloseq that already contains result columns from a previous call.
  Same effect as `overwrite = TRUE`, kept for backward compatibility. If
  both are `FALSE`, a second run on the same phyloseq stops (see
  `overwrite`).

- species_only:

  (logical, default TRUE) If TRUE, `currentCanonicalSimple` (and
  `recordId` / `currentRecordId` when `id_col = TRUE`) is set to `NA`
  for uninomial names (i.e. when `matchedCardinality == 1`, meaning only
  a genus or higher-rank name was matched, not a proper species
  binomial). The `genusEpithet` column is always populated from the
  matched name regardless of this setting. The `specificEpithet` column
  is always `NA` for uninomials, independently of this parameter.

- max_age_days:

  (numeric, default `365`) Age threshold, in days, above which a
  selected `data_sources` entry triggers an informative message about
  its last update date. The check is best-effort and silent when
  offline.

## Value

Either a tibble (if add_to_phyloseq = FALSE) or a new phyloseq object
with new columns (see param add_to_phyloseq) in the tax_table slot. The
tibble holds one row per distinct submitted name, in the order of
submission: a name for which the GNA Verifier returns nothing (or that
`clean_problematic_chars` removed) gets a row of `NA`.

## Details

This function is mainly a wrapper of the work of others. Please cite
`taxize` package.

## See also

[`taxize::gna_verifier()`](https://docs.ropensci.org/taxize/reference/gna_verifier.html)

## Author

Adrien Taudiere

## Examples

``` r
if (FALSE) { # \dontrun{
df <- gna_verifier_pq(data_fungi, data_sources = 210, add_to_phyloseq = FALSE)

data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini, data_sources = 210)

data_fungi_cleanNames <- gna_verifier_pq(data_fungi, data_sources = 210)

sum(!is.na(data_fungi_cleanNames@tax_table[, "currentName"]))
sum(data_fungi_cleanNames@tax_table[, "currentCanonicalSimple"] !=
  data_fungi_cleanNames@tax_table[, "taxa_name"], na.rm = TRUE)
# 1010 taxa (71% of total) are identified using a currentName including 434
# corrected values (correction using synonym disambiguation)


# Add the TAXREF CD_NOM (recordId) and CD_REF (currentRecordId) of each
# taxon, e.g. to share a list of taxa with French institutions
data_fungi_mini_taxref <- gna_verifier_pq(data_fungi_mini,
  data_sources = 210,
  id_col = TRUE
)
data_fungi_mini_taxref@tax_table[, c("taxa_name", "recordId", "currentRecordId")]

tr <- rotl_pq(data_fungi_cleanNames,
  taxonomic_rank = "currentCanonicalSimple",
  context_name = "Basidiomycetes"
)

p <- ggtree::ggtree(tr, layout = "roundrect") +
  ggtree::geom_nodelab(hjust = 1, vjust = -1.2, size = 2) +
  ggtree::geom_tiplab(size = 2)

p + xlim(0, max(p$data$x) + 1)


psmelt(data_fungi_mini_cleanNames) |>
  filter(Abundance > 0) |>
  mutate(namePublishedInYear = as.numeric(namePublishedInYear)) |>
  pull(namePublishedInYear) |>
  hist(breaks = 100)


# Does the fungal species discovered more recently tend to be found at
# greater heights in the tree?
psmelt(data_fungi_mini_cleanNames) |>
  filter(Abundance > 0) |>
  group_by(Height) |>
  mutate(namePublishedInYear = as.numeric(namePublishedInYear)) |>
  ggstatsplot::ggbetweenstats("Height", "namePublishedInYear")
} # }
```
