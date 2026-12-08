#' Verify (and fix) scientific names (Genus species) of a phyloseq object.
#'
#' @description
#' <a href="https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle">
#' <img src="https://img.shields.io/badge/lifecycle-maturing-blue" alt="lifecycle-maturing"></a>
#'
#'  A wrapper of [taxize::gna_verifier()] apply to phyloseq object
#'
#' @param physeq (optional) A phyloseq object. Either `physeq` or `taxnames` must be provided, but not both.
#' @param taxnames (optional) A character vector of taxonomic names.
#' @param taxonomic_rank (Character)
#'   The column(s) present in the @tax_table slot of the phyloseq object. Can
#'   be a vector of two columns (e.g. the default c("Genus", "Species")).
#' @param data_sources (integer or character, default `1`, Catalogue of Life)
#'   Global Names Architecture (GNA) data source id(s). See
#'   [taxize::gna_verifier()]. For example, 1=Catalogue of Life, 3=ITIS,
#'   4=NCBI, 5=Index Fungorum, 11=GBIF backbone, 13=Catalogue of Life XR and
#'   210=TaxRef. The `vignette("data-sources")` article lists the data source
#'   matching each function of taxinfo. The function stops for an id that is
#'   not in [taxize::gna_data_sources()] (the check is skipped when this list
#'   cannot be fetched).
#'
#'   **Use a single data source.** With several ids, such as `c(1, 12)`, the
#'   GNA Verifier picks the best match of each name from whichever of these
#'   data sources it comes from, so the result mixes several taxonomic
#'   backbones: `currentCanonicalSimple` can follow Catalogue of Life for one
#'   taxon and Encyclopedia of Life for another (the
#'   `currentCanonicalSimple_dataSourceId` column records which one). To keep
#'   verifications against several data sources, chain several calls with one
#'   data source each and a different `col_prefix`, e.g.
#'   `gna_verifier_pq(physeq, data_sources = 210, col_prefix = "taxref_") |>
#'   gna_verifier_pq(data_sources = 11, col_prefix = "gbif_")`: each set of
#'   columns keeps its own data source.
#'
#'   The choice of `data_sources` matters and should be adapted to the database
#'   queried by the downstream function: aligning names to the same backbone as
#'   the target greatly improves match rates. In particular, before the
#'   GBIF-based functions ([tax_gbif_occur_pq()], [tax_gbif_alt()],
#'   [tax_iucn_code_pq()], [tax_photos_pq()], [tax_occur_check_pq()],
#'   [tax_ecoregion_occur_pq()]), use the source matching the GBIF checklist
#'   they query: `data_sources = 11` (GBIF backbone; the default checklist
#'   with rgbif < 3.9.0, with `options(taxinfo.gbif_checklist = "backbone")`,
#'   and for [tax_iucn_code_pq()] and [tax_photos_pq()]) or
#'   `data_sources = 13` (Catalogue of Life XR, the checklist used by default
#'   from rgbif 3.9.0). These functions inform when
#'   the sources differ (see [check_backbone_pq()]). The data sources are
#'   **not** all refreshed on the same schedule
#'   (<https://verifier.globalnames.org/data_sources>), so no single source is
#'   universally best; a stale source can silently miss recently described taxa
#'   (see `max_age_days`).
#' @param max_age_days (numeric, default `365`) Age threshold, in days, above
#'   which a selected `data_sources` entry triggers an informative message about
#'   its last update date. The check is best-effort and silent when offline.
#' @param all_matches (Logical) See [taxize::gna_verifier()] documentation.
#' @param capitalize (Logical) See [taxize::gna_verifier()] documentation.
#' @param species_group (Logical) See [taxize::gna_verifier()] documentation.
#' @param fuzzy_uninomial (Logical) See [taxize::gna_verifier()] documentation.
#' @param verbose (logical, default TRUE) If TRUE, prompt some messages.
#' @param add_to_phyloseq (logical, default TRUE when physeq is provided, FALSE when taxnames is provided)
#'
#'  - If FALSE, return a cleaned tibble derived from [taxize::gna_verifier()]
#'    output, with columns `submittedName`, `currentName`,
#'    `currentCanonicalSimple` (and `genusEpithet`/`specificEpithet` when
#'    `genus_species_canonical_col = TRUE`, `namePublishedInYear` when
#'    `year_col = TRUE`, authorship columns when `authorship_col = TRUE`),
#'    plus a column `taxa_names_in_phyloseq`, identical to `submittedName`
#'    unless `taxnames` is a named vector: it then holds the names of the
#'    vector.
#'
#'  - If TRUE return a phyloseq object with amended slot `@taxtable`. Cannot be TRUE if `taxnames` is provided.
#'    At least three new columns are added:
#'    - **taxa_name**: The character string sent to gna_verifier (e.g.
#'    `Antrodiella brasiliensis`)
#'    - **currentName**: The current accepted name (resolve the synonym) with
#'      authorities at the end of the binomial name (e.g.
#'      `Trametopsis brasiliensis (Ryvarden & de Meijer) Gomez-Mont. & Robledo)`.
#'    - **currentCanonicalSimple**: The current accepted name without authorities
#'      (e.g. `Trametopsis brasiliensis`, `Russula`).
#'
#'      Other columns can be added depending on the parameters:
#'       `genus_species_canonical_col` (adds "genusEpithet", "specificEpithet",
#'       and "genusSpeciesEpithet"), `year_col`, `id_col`, `data_source_col`,
#'       `authorship_col`.
#' @param col_prefix A character string to be added as a prefix to the new
#' columns names added to the tax_table slot of the phyloseq object (default: NULL).
#' @param genus_species_canonical_col (logical, default TRUE) If TRUE
#'   three new columns are added along with "currentCanonicalSimple":
#'   "genusEpithet", "specificEpithet" and "genusSpeciesEpithet".
#'   "genusSpeciesEpithet" is identical to "currentCanonicalSimple" but is NA
#'   when "specificEpithet" is NA or empty (i.e. genus-only names are excluded).
#' @param year_col (logical, default TRUE) If TRUE
#'  a new column "namePublishedInYear" is added with the year of publication.
#' @param id_col (logical, default FALSE) If TRUE, two new columns are added
#'   with the identifiers of the best match in its data source: "recordId"
#'   (the id of the matched name, which can be a synonym) and
#'   "currentRecordId" (the id of the current accepted name). For example,
#'   with `data_sources = 210` (TaxRef), "recordId" is the TAXREF `CD_NOM` and
#'   "currentRecordId" is the TAXREF `CD_REF`. With `data_sources = 11`
#'   (GBIF backbone), they are GBIF taxon keys.
#'   When only a genus (or a higher rank) was matched, they are set to `NA` if
#'   `species_only = TRUE` (the default), so that a genus id is never reported
#'   for a species name, and are the ids of that higher-rank name otherwise.
#' @param data_source_col (logical, default TRUE) If TRUE, two new columns
#'   record the data source of the best match of each taxon:
#'   "currentCanonicalSimple_dataSourceId" (the GNA data source id, e.g. `11`
#'   for the GBIF backbone) and "currentCanonicalSimple_dataSourceTitleShort"
#'   (e.g. `"GBIF Backbone Taxonomy"`). They are named after the
#'   "currentCanonicalSimple" column they document and take the same
#'   `col_prefix`, so a tax_table verified against several data sources (e.g.
#'   `col_prefix = "taxref_"` then `col_prefix = "gbif_"`) keeps the source of
#'   each set of columns. The
#'   information is stored per taxon in the `tax_table` (so it survives
#'   subsetting) and is used by [check_backbone_pq()] to detect a mismatch
#'   between the backbone used to verify the names and the database queried
#'   by a downstream function.
#' @param classification_col (logical, default FALSE) If TRUE, the
#'   classification of the best match is added: "classificationPath" and
#'   "classificationRanks" (the `|`-separated lineage and rank names returned
#'   by the GNA Verifier) and one column per rank of `classification_ranks`
#'   (e.g. "classificationKingdom", "classificationGenus"), `NA` when the data
#'   source does not provide that rank. The lineage is the one of the
#'   **current** (accepted) name, so it can differ from the submitted name
#'   when the latter is a synonym. This needs a second request to the GNA
#'   Verifier API per batch of names, because [taxize::gna_verifier()] drops
#'   the classification from its table output.
#' @param classification_ranks (character vector, default
#'   `c("kingdom", "phylum", "class", "order", "family", "genus")`) Ranks
#'   extracted into their own column when `classification_col = TRUE`, spelled
#'   as in the GNA Verifier `classificationRanks` field (lower case).
#' @param species_only (logical, default TRUE) If TRUE, `currentCanonicalSimple`
#'   (and `recordId` / `currentRecordId` when `id_col = TRUE`)
#'   is set to `NA` for uninomial names (i.e. when `matchedCardinality == 1`,
#'   meaning only a genus or higher-rank name was matched, not a proper species
#'   binomial). The `genusEpithet` column is always populated from the matched
#'   name regardless of this setting. The `specificEpithet` column is always
#'   `NA` for uninomials, independently of this parameter.
#' @param authorship_col (logical, default TRUE) If TRUE three new columns are added:
#'  "authorship", "bracketauthorship" and "scientificNameAuthorship".
#' @param discard_NA (logical, default `TRUE`). Passed to
#'  [taxonomic_rank_to_taxnames()].
#' @param problematic_chars A regex pattern (character string) to detect
#'  characters that are problematic for the GNA Verifier API URL. The API
#'  pastes names pipe-separated into a GET URL path, so characters like
#'  `?` (query-string delimiter), `\\` (escape), `|` (pipe separator),
#'  `#` (fragment), or `&` (parameter separator) corrupt the URL and can
#'  cause a length-mismatch crash in [taxize::gna_verifier()]. Names
#'  containing these characters are reported and, if
#'  `clean_problematic_chars` is `TRUE`, handled before verification.
#'  Set to `NULL` to disable detection. Default: `"[?\\\\#|&]"`.
#' @param clean_problematic_chars (logical, default `TRUE`) If `TRUE`
#'  (the default), the names that match `problematic_chars` are not sent to
#'  the GNA Verifier: a warning lists them and they get `NA` in the new
#'  columns. The `tax_table` keeps its original names.
#'  If `FALSE`, a warning lists the problematic names and they are sent as
#'  they are: the batch query can then fail, in which case the names are
#'  verified one at a time (slower, with a second warning) and the
#'  problematic ones get no match.
#'  The data can also be cleaned upstream (e.g. with
#'  [MiscMetabar::simplify_taxo()]).
#' @param force_recompute (logical, default `FALSE`) If `TRUE`, remove
#'  any existing columns in the `tax_table` that would be re-added by
#'  this call (i.e. columns matching `col_prefix` when `col_prefix` is
#'  set, or columns in `new_cols` when `col_prefix` is `NULL`) before
#'  performing the verification. This is useful when re-running
#'  `gna_verifier_pq()` on a phyloseq that already contains result
#'  columns from a previous call. Same effect as `overwrite = TRUE`, kept
#'  for backward compatibility. If both are `FALSE`, a second run on the
#'  same phyloseq stops (see `overwrite`).
#' @returns
#'   Either a tibble (if add_to_phyloseq = FALSE) or a new phyloseq object
#'   with new columns (see param add_to_phyloseq) in the tax_table slot.
#'   The tibble holds one row per distinct submitted name, in the order of
#'   submission: a name for which the GNA Verifier returns nothing (or that
#'   `clean_problematic_chars` removed) gets a row of `NA`.
#' @export
#' @author Adrien Taudiere
#'
#' @seealso [taxize::gna_verifier()]
#' @examples
#' \dontrun{
#' df <- gna_verifier_pq(data_fungi, data_sources = 210, add_to_phyloseq = FALSE)
#'
#' data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini, data_sources = 210)
#'
#' data_fungi_cleanNames <- gna_verifier_pq(data_fungi, data_sources = 210)
#'
#' sum(!is.na(data_fungi_cleanNames@tax_table[, "currentName"]))
#' sum(data_fungi_cleanNames@tax_table[, "currentCanonicalSimple"] !=
#'   data_fungi_cleanNames@tax_table[, "taxa_name"], na.rm = TRUE)
#' # 1010 taxa (71% of total) are identified using a currentName including 434
#' # corrected values (correction using synonym disambiguation)
#'
#'
#' # Add the TAXREF CD_NOM (recordId) and CD_REF (currentRecordId) of each
#' # taxon, e.g. to share a list of taxa with French institutions
#' data_fungi_mini_taxref <- gna_verifier_pq(data_fungi_mini,
#'   data_sources = 210,
#'   id_col = TRUE
#' )
#' data_fungi_mini_taxref@tax_table[, c("taxa_name", "recordId", "currentRecordId")]
#'
#' tr <- rotl_pq(data_fungi_cleanNames,
#'   taxonomic_rank = "currentCanonicalSimple",
#'   context_name = "Basidiomycetes"
#' )
#'
#' p <- ggtree::ggtree(tr, layout = "roundrect") +
#'   ggtree::geom_nodelab(hjust = 1, vjust = -1.2, size = 2) +
#'   ggtree::geom_tiplab(size = 2)
#'
#' p + xlim(0, max(p$data$x) + 1)
#'
#'
#' psmelt(data_fungi_mini_cleanNames) |>
#'   filter(Abundance > 0) |>
#'   mutate(namePublishedInYear = as.numeric(namePublishedInYear)) |>
#'   pull(namePublishedInYear) |>
#'   hist(breaks = 100)
#'
#'
#' # Does the fungal species discovered more recently tend to be found at
#' # greater heights in the tree?
#' psmelt(data_fungi_mini_cleanNames) |>
#'   filter(Abundance > 0) |>
#'   group_by(Height) |>
#'   mutate(namePublishedInYear = as.numeric(namePublishedInYear)) |>
#'   ggstatsplot::ggbetweenstats("Height", "namePublishedInYear")
#' }
#' @details
#' This function is mainly a wrapper of the work of others.
#'   Please cite `taxize` package.
#' @inheritParams augment_tax_table
gna_verifier_pq <- function(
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
  classification_ranks = c(
    "kingdom",
    "phylum",
    "class",
    "order",
    "family",
    "genus"
  ),
  authorship_col = TRUE,
  discard_NA = TRUE,
  problematic_chars = "[?\\\\#|&]",
  clean_problematic_chars = TRUE,
  force_recompute = FALSE,
  species_only = TRUE,
  max_age_days = 365
) {
  resolved <- resolve_taxa_input(
    physeq = physeq,
    taxnames = taxnames,
    add_to_phyloseq = add_to_phyloseq,
    taxonomic_rank = taxonomic_rank,
    discard_genus_alone = FALSE,
    discard_NA = discard_NA
  )
  taxnames <- resolved$taxnames
  add_to_phyloseq <- resolved$add_to_phyloseq
  # The GNA Verifier returns one row per distinct non-NA name
  taxnames <- taxnames[!is.na(taxnames) & !duplicated(taxnames)]
  if (length(taxnames) == 0) {
    cli::cli_abort("No taxonomic name to verify: all names are {.val NA}.")
  }
  submitted <- taxnames

  check_data_sources_exist(data_sources)
  if (verbose) {
    check_data_sources_freshness(data_sources, max_age_days = max_age_days)
  }

  # Detect and handle problematic characters that break the GNA Verifier URL
  if (!is.null(problematic_chars)) {
    problematic <- grepl(problematic_chars, taxnames)
    if (any(problematic)) {
      n_problematic <- sum(problematic)
      examples <- utils::head(taxnames[problematic], 5)
      if (clean_problematic_chars) {
        cli::cli_warn(c(
          "!" = "{n_problematic} taxonomic name(s) contain characters problematic for the GNA Verifier API.",
          "i" = "Pattern: {.val {problematic_chars}}",
          "i" = "Examples: {.val {examples}}",
          "i" = "They are not sent to the GNA Verifier and get {.val NA}; the {.field tax_table} keeps the original names.",
          "i" = "Set {.code clean_problematic_chars = FALSE} to send them anyway (the batch query can then fail and the names are verified one at a time)."
        ))
        taxnames <- taxnames[!problematic]
      } else {
        cli::cli_warn(c(
          "!" = "{n_problematic} taxonomic name(s) contain characters problematic for the GNA Verifier API.",
          "i" = "Pattern: {.val {problematic_chars}}",
          "i" = "Examples: {.val {examples}}",
          "i" = "They are sent as they are: the batch query can fail, the names are then verified one at a time (slower) and these ones get no match.",
          "i" = "{.code clean_problematic_chars = TRUE} (the default) avoids the failed query."
        ))
      }
    }
  }

  # Determine column names that will be added
  new_cols <- c("submittedName", "currentName", "currentCanonicalSimple")
  if (genus_species_canonical_col) {
    new_cols <- c(
      new_cols,
      "genusEpithet",
      "specificEpithet",
      "genusSpeciesEpithet"
    )
  }
  id_cols <- if (id_col) c("recordId", "currentRecordId")
  # Named after the column they document (new name = GNA field), so that
  # several verifications (e.g. with different `col_prefix`) each keep the
  # data source of their own `currentCanonicalSimple` column
  data_source_cols <- if (data_source_col) {
    c(
      currentCanonicalSimple_dataSourceId = "dataSourceId",
      currentCanonicalSimple_dataSourceTitleShort = "dataSourceTitleShort"
    )
  }
  new_cols <- c(new_cols, id_cols, names(data_source_cols))
  if (classification_col) {
    new_cols <- c(
      new_cols,
      "classificationPath",
      "classificationRanks",
      gna_classification_colnames(classification_ranks)
    )
  }
  if (year_col) {
    new_cols <- c(new_cols, "namePublishedInYear")
  }
  if (authorship_col) {
    new_cols <- c(
      new_cols,
      "authorship",
      "bracketauthorship",
      "scientificNameAuthorship"
    )
  }

  # Optionally remove existing result columns so verification can be re-run.
  # Any remaining collision is handled by augment_tax_table() below.
  if (add_to_phyloseq && force_recompute) {
    prefixed_new_cols <- paste0(col_prefix, new_cols)
    common_cols <- intersect(prefixed_new_cols, colnames(physeq@tax_table))
    if (length(common_cols) > 0) {
      cli::cli_alert_info(
        "Removing {.val {length(common_cols)}} existing column(s) before re-adding: {.val {utils::head(common_cols, 5)}}"
      )
      tax_mat <- as(physeq@tax_table, "matrix")
      tax_mat <- tax_mat[,
        !(colnames(tax_mat) %in% common_cols),
        drop = FALSE
      ]
      physeq@tax_table <- tax_table(tax_mat)
    }
  }

  slice_taxnames <- if (length(taxnames) > 50) {
    # gna_verifier can show bugs when handle more than 49 names at a time
    split(taxnames, ceiling(seq_along(taxnames) / 49))
  } else {
    list(taxnames)
  }

  .call_gna <- function(x) {
    taxize::gna_verifier(
      x,
      data_sources = data_sources,
      all_matches = all_matches,
      capitalize = capitalize,
      species_group = species_group,
      fuzzy_uninomial = fuzzy_uninomial,
      output_type = "table"
    )
  }

  res_verifier <- bind_rows(lapply(slice_taxnames, function(x) {
    tryCatch(
      .call_gna(x),
      error = function(e) {
        # taxize::gna_verifier can fail when the API returns fewer records than
        # expected (mismatched names vector). Fall back to one-by-one queries.
        cli::cli_warn(c(
          "!" = "A batch query to the GNA Verifier failed: the names are verified one at a time.",
          "i" = "Usual cause: a name with a character matching {.arg problematic_chars}, for which the API returns no row.",
          "i" = "Original error: {conditionMessage(e)}"
        ))
        bind_rows(lapply(x, \(name) {
          tryCatch(.call_gna(name), error = \(e2) NULL)
        }))
      }
    )
  }))

  if (!"submittedName" %in% names(res_verifier)) {
    if (length(taxnames) > 0) {
      # Every query failed: the API answers even for an unknown name
      cli::cli_abort(c(
        "The GNA Verifier returned no result for any of the {.val {length(taxnames)}} name{?s}.",
        "i" = "Usual cause: no internet connection, or {.url https://verifier.globalnames.org} is down."
      ))
    }
    # No name got any row from the API
    res_verifier <- tibble(
      submittedName = character(),
      currentName = character(),
      currentCanonicalSimple = character(),
      matchedCardinality = numeric()
    )
  }
  res_verifier_clean <-
    res_verifier |>
    select(
      submittedName,
      currentName,
      currentCanonicalSimple,
      matchedCardinality,
      any_of(c(id_cols, data_source_cols))
    ) |>
    distinct(submittedName, .keep_all = TRUE)
  # One row per submitted name: the API returns no row for some names, and
  # the names removed by `clean_problematic_chars` are not sent.
  res_verifier_clean <- tibble(submittedName = unname(submitted)) |>
    left_join(res_verifier_clean, by = "submittedName")

  # Names without any match may come back without the id / source fields
  for (col in setdiff(
    c(id_cols, names(data_source_cols)),
    names(res_verifier_clean)
  )) {
    res_verifier_clean[[col]] <- NA_character_
  }
  res_verifier_clean <- res_verifier_clean |>
    mutate(across(all_of(c(id_cols, names(data_source_cols))), as.character))

  if (genus_species_canonical_col) {
    res_verifier_clean <- res_verifier_clean |>
      mutate(
        genusEpithet = stringr::str_split_i(currentCanonicalSimple, " ", 1),
        specificEpithet = if_else(
          !is.na(matchedCardinality) & matchedCardinality == 1,
          NA_character_,
          stringr::str_split_i(currentCanonicalSimple, " ", 2)
        ),
        genusSpeciesEpithet = ifelse(
          is.na(.data$specificEpithet) | .data$specificEpithet == "",
          NA_character_,
          .data$currentCanonicalSimple
        )
      )
  }

  if (species_only) {
    res_verifier_clean <- res_verifier_clean |>
      mutate(
        currentCanonicalSimple = if_else(
          !is.na(matchedCardinality) & matchedCardinality == 1,
          NA_character_,
          currentCanonicalSimple
        ),
        across(
          all_of(id_cols),
          function(x) {
            if_else(
              !is.na(matchedCardinality) & matchedCardinality == 1,
              NA_character_,
              x
            )
          }
        )
      )
  }

  res_verifier_clean <- res_verifier_clean |> select(-matchedCardinality)

  if (classification_col) {
    # unname(): split() names the batches "1", "2", ..., and unlist() would
    # prefix every submitted name with its batch number.
    gna_lists <- lapply(unname(slice_taxnames), function(x) {
      tryCatch(
        taxize::gna_verifier(
          x,
          data_sources = data_sources,
          all_matches = all_matches,
          capitalize = capitalize,
          species_group = species_group,
          fuzzy_uninomial = fuzzy_uninomial,
          output_type = "list"
        ),
        error = function(e) {
          cli::cli_warn(c(
            "!" = "GNA classification query failed ({conditionMessage(e)}); classification left NA for this batch."
          ))
          NULL
        }
      )
    })
    classif <- gna_classification_table(
      unlist(gna_lists, recursive = FALSE),
      ranks = classification_ranks
    )
    res_verifier_clean <- res_verifier_clean |>
      left_join(classif, by = "submittedName")
  }

  if (year_col || authorship_col) {
    # name_parse() omits a field (year, authorship...) that no name has
    parsed <- rgbif::name_parse(res_verifier_clean$currentName)
    parsed_field <- \(field) parsed[[field]] %||% NA_character_
  }

  if (year_col) {
    res_verifier_clean$namePublishedInYear <- parsed_field("year")
  }

  if (authorship_col) {
    res_verifier_clean <- res_verifier_clean |>
      mutate(
        authorship = parsed_field("authorship"),
        bracketauthorship = parsed_field("bracketauthorship"),
        scientificNameAuthorship = ifelse(
          is.na(bracketauthorship),
          authorship,
          paste0("(", bracketauthorship, ") ", authorship)
        )
      )
  }

  if (add_to_phyloseq) {
    new_physeq <- augment_tax_table(
      physeq,
      res_verifier_clean,
      taxonomic_rank = taxonomic_rank,
      info_key = "submittedName",
      col_prefix = col_prefix,
      overwrite = overwrite
    )

    taxtab_new <- new_physeq@tax_table |>
      as.data.frame() |>
      tibble()

    if (verbose) {
      total_taxa <- ntaxa(physeq)
      submitted_taxa <- sum(taxtab_new$taxa_name != "")
      genus_only_taxa <- sum(
        !grepl(" ", taxtab_new$taxa_name) & taxtab_new$taxa_name != ""
      )
      total_matches <- sum(
        res_verifier$taxonomicStatus %in% c("Synonym", "Accepted")
      )
      synonyms <- sum(res_verifier$taxonomicStatus == "Synonym", na.rm = TRUE)
      uninomial_synonyms <- sum(
        res_verifier$matchedCardinality == 1 &
          res_verifier$taxonomicStatus == "Synonym",
        na.rm = TRUE
      )
      accepted_names <- sum(
        res_verifier$taxonomicStatus == "Accepted",
        na.rm = TRUE
      )
      uninomial_accepted <- sum(
        res_verifier$matchedCardinality == 1 &
          res_verifier$taxonomicStatus == "Accepted",
        na.rm = TRUE
      )

      species_only_msg <- if (species_only && uninomial_accepted > 0) {
        c(
          "i" = "{.val {uninomial_accepted}} uninomial accepted name(s) have {.code currentCanonicalSimple} set to {.val NA} ({.arg species_only} = TRUE)"
        )
      }

      cli::cli_bullets(c(
        "v" = "GNA verification summary:",
        "*" = "Total taxa in phyloseq: {.val {total_taxa}}",
        "*" = "Taxa submitted for verification: {.val {submitted_taxa}}",
        "*" = "Genus-level only taxa: {.val {genus_only_taxa}}",
        "*" = "Total matches found: {.val {total_matches}}",
        "*" = "Synonyms: {.val {synonyms}} (including {.val {uninomial_synonyms}} uninomial)",
        "*" = "Accepted names: {.val {accepted_names}} (including {.val {uninomial_accepted}} uninomial)",
        species_only_msg
      ))
    }
    return(new_physeq)
  } else {
    if (verbose) {
      total_matches <- sum(
        res_verifier$taxonomicStatus %in% c("Synonym", "Accepted")
      )
      synonyms <- sum(
        res_verifier$taxonomicStatus == "Synonym",
        na.rm = TRUE
      )
      uninomial_synonyms <- sum(
        res_verifier$matchedCardinality == 1 &
          res_verifier$taxonomicStatus == "Synonym",
        na.rm = TRUE
      )
      accepted_names <- sum(
        res_verifier$taxonomicStatus == "Accepted",
        na.rm = TRUE
      )
      uninomial_accepted <- sum(
        res_verifier$matchedCardinality == 1 &
          res_verifier$taxonomicStatus == "Accepted",
        na.rm = TRUE
      )

      species_only_msg <- if (species_only && uninomial_accepted > 0) {
        c(
          "i" = "{.val {uninomial_accepted}} uninomial accepted name(s) have {.code currentCanonicalSimple} set to {.val NA} ({.arg species_only} = TRUE)"
        )
      }

      cli::cli_bullets(c(
        "v" = "GNA verification summary:",
        "*" = "Taxa submitted for verification: {.val {length(taxnames)}}",
        "*" = "Total matches found: {.val {total_matches}}",
        "*" = "Synonyms: {.val {synonyms}} (including {.val {uninomial_synonyms}} uninomial)",
        "*" = "Accepted names: {.val {accepted_names}} (including {.val {uninomial_accepted}} uninomial)",
        species_only_msg
      ))
    }
    res_verifier_clean$taxa_names_in_phyloseq <- (names(submitted) %||%
      submitted)[match(res_verifier_clean$submittedName, submitted)]

    # Apply col_prefix to returned tibble if specified
    if (!is.null(col_prefix)) {
      res_verifier_clean <- res_verifier_clean |>
        rename_with(~ paste0(col_prefix, .), .cols = -taxa_names_in_phyloseq)
    }

    return(res_verifier_clean)
  }
}

#' Column names of the per-rank classification columns
#'
#' @param ranks Character vector of GNA Verifier rank names (lower case).
#' @returns `"classification"` followed by each rank with a capital first
#'   letter (e.g. `"classificationKingdom"`).
#' @noRd
gna_classification_colnames <- function(ranks) {
  paste0(
    "classification",
    toupper(substring(ranks, 1, 1)),
    substring(ranks, 2)
  )
}

#' Classification of the best GNA Verifier match, one row per name
#'
#' @param gna_list The named list returned by
#'   `taxize::gna_verifier(output_type = "list")`: one element per submitted
#'   name, holding `bestResult` (or `results` when `all_matches = TRUE`, in
#'   which case the first result is used).
#' @param ranks Character vector of ranks to extract into their own column.
#' @returns A tibble with `submittedName`, `classificationPath`,
#'   `classificationRanks` and one column per rank (see
#'   `gna_classification_colnames()`), `NA` when absent.
#' @noRd
gna_classification_table <- function(gna_list, ranks) {
  rank_cols <- gna_classification_colnames(ranks)
  rows <- lapply(names(gna_list), function(name) {
    entry <- gna_list[[name]]
    best <- entry$bestResult %||% entry$results[[1]]
    path <- best$classificationPath %||% NA_character_
    path_ranks <- best$classificationRanks %||% NA_character_
    values <- rep(NA_character_, length(ranks))
    if (!is.na(path) && !is.na(path_ranks)) {
      lineage <- strsplit(path, "|", fixed = TRUE)[[1]]
      lineage_ranks <- strsplit(path_ranks, "|", fixed = TRUE)[[1]]
      if (length(lineage) == length(lineage_ranks)) {
        values <- unname(lineage[match(ranks, lineage_ranks)])
      }
    }
    row <- c(
      list(
        submittedName = name,
        classificationPath = path,
        classificationRanks = path_ranks
      ),
      as.list(stats::setNames(values, rank_cols))
    )
    tibble::as_tibble(row)
  })
  if (length(rows) == 0) {
    empty <- c(
      "submittedName",
      "classificationPath",
      "classificationRanks",
      rank_cols
    )
    return(tibble::as_tibble(
      stats::setNames(
        rep(list(character(0)), length(empty)),
        empty
      )
    ))
  }
  dplyr::bind_rows(rows)
}
