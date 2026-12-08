#' Get biotic interactions for taxa present in a phyloseq object using rglobi
#'
#' @description
#' <a href="https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle">
#' <img src="https://img.shields.io/badge/lifecycle-experimental-orange" alt="lifecycle-experimental"></a>
#'
#'  A wrapper of [rglobi::get_interactions_by_taxa()] function to get biotic
#'  interactions for each taxa of a phyloseq object
#' @param physeq (optional) A phyloseq object. Either `physeq` or `taxnames` must be provided, but not both.
#' @param taxnames (optional) A character vector of taxonomic names.
#' @param taxonomic_rank (Character, default "currentCanonicalSimple")
#'   The column(s) present in the @tax_table slot of the phyloseq object. Can
#'   be a vector of two columns (e.g. c("Genus", "Species")).
#' @param discard_synonym (logical, default TRUE) If TRUE, discard interactions
#'   where the source_taxon_name is a synonym of the taxon name used to query
#' @param add_to_phyloseq (logical, default TRUE when physeq is provided, FALSE when taxnames is provided)
#' If TRUE, return a new phyloseq object with new columns in the tax_table slot. If FALSE, return a tibble
#' with the interactions found for each taxon.
#' Automatically set to TRUE when a phyloseq object is provided and FALSE when taxnames is provided.
#' Cannot be TRUE if `taxnames` is provided.
#' @param col_prefix A character string to be added as a prefix to the new
#' columns names added to the tax_table slot of the phyloseq object (default: NULL).
#' @param interaction_types A character vector of interaction types to
#'   query. See [rglobi::get_interaction_types()]. If NULL (default),
#'   all interaction types are queried.
#' @param valid_taxo_target_taxon (logical, default TRUE) If TRUE, verify the
#'  scientific names of the target_taxon_name using [taxize::gna_verifier()]
#'  function and keep only valid names.
#' @param add_target_canonical (logical, default TRUE) Only used if
#'   `valid_taxo_target_taxon` is TRUE. If TRUE, the interaction columns hold
#'   the current accepted name (resolve the synonymie) of the target taxa,
#'   given by [taxize::gna_verifier()]. If FALSE, they hold the verified names
#'   as GloBI returns them.
#' @param data_sources (integer, default `1`, Catalogue of Life) GNA data
#'  source used to verify the target taxon names. Use a single data source:
#'  several ids mix several taxonomic backbones (see [gna_verifier_pq()] and
#'  `vignette("data-sources")`).
#' @param verbose (logical, default FALSE) If TRUE, prompt some messages.
#' @param strict_interaction_types (logical, default TRUE) If TRUE, keep only
#'  interactions exactly matching the interaction_types provided. If FALSE, keep
#'  all interactions returned by rglobi for the queried taxon. For example,
#'  rglobi for interaction_types = "hasHost" will also return interactions
#'   with interaction_type = "pathogenOf" and "parasiteOf" if
#'   strict_interaction_types is set to FALSE.
#' @param max_interactions (numeric, default 1000) The maximum number of interactions
#'  to query for each taxon.
#' @param batch_size_gna_verifier (numeric, default 50) The number of names to
#'  verify at once with' [taxize::gna_verifier()] function. Its a hack because
#'  gna_verifier seems to fail when too many names are sent at once including
#'  strange ones such as what is obtain with rglobi. Only used if
#'   `valid_taxo_target_taxon` is set to TRUE.
#' @param discard_genus_alone (logical, default `TRUE` when
#'  `taxonomic_rank == "currentCanonicalSimple"`). Passed to
#'  [taxonomic_rank_to_taxnames()].
#' @param discard_NA (logical, default `TRUE`). Passed to
#'  [taxonomic_rank_to_taxnames()].
#' @returns Either a tibble (if add_to_phyloseq = FALSE) or a new phyloseq
#' object, if add_to_phyloseq = TRUE, with new column(s) in the tax_table.
#' When no interaction is found for any taxon, `NULL` (if
#' add_to_phyloseq = FALSE) or the unchanged phyloseq object.
#' @author Adrien Taudiere
#' @export
#'
#' @importFrom rglobi get_interactions_by_taxa
#'
#' @examples
#' \dontrun{
#' data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini,
#'   data_sources = 210
#' )
#'
#' data_fungi_mini_cleanNames <- tax_globi_pq(data_fungi_mini_cleanNames,
#'   interaction_types = c("hasHost")
#' )
#'
#' res_globi <- tax_globi_pq(data_fungi_mini,
#'   taxonomic_rank = c("Genus", "Species"),
#'   interaction_types = list("parasiteOf", "hasHost"),
#'   verbose = TRUE,
#'   max_interactions = 10
#' )
#' }
#'
#' @details
#'
#'  This function is mainly a wrapper of the work of others.
#'  Please cite `rglobi` and `taxize` packages.
#' @inheritParams augment_tax_table
tax_globi_pq <- function(
  physeq = NULL,
  taxnames = NULL,
  taxonomic_rank = "currentCanonicalSimple",
  discard_synonym = TRUE,
  add_to_phyloseq = NULL,
  col_prefix = NULL,
  overwrite = FALSE,
  interaction_types = NULL,
  valid_taxo_target_taxon = TRUE,
  add_target_canonical = TRUE,
  data_sources = 1,
  verbose = FALSE,
  strict_interaction_types = TRUE,
  max_interactions = 1000,
  batch_size_gna_verifier = 50,
  discard_genus_alone = identical(taxonomic_rank, "currentCanonicalSimple"),
  discard_NA = TRUE
) {
  check_package("rglobi")

  resolved <- resolve_taxa_input(
    physeq = physeq,
    taxnames = taxnames,
    add_to_phyloseq = add_to_phyloseq,
    taxonomic_rank = taxonomic_rank,
    discard_genus_alone = discard_genus_alone,
    discard_NA = discard_NA
  )
  taxnames <- resolved$taxnames
  add_to_phyloseq <- resolved$add_to_phyloseq

  tib_globi_all <- NULL

  for (tax_i in taxnames) {
    tib_globi <- rglobi::get_interactions_by_taxa(
      interactiontype = interaction_types,
      sourcetaxon = tax_i,
      showfield = c(
        "source_taxon_name",
        "interaction_type",
        "target_taxon_name"
      ),
      otherkeys = list(limit = max_interactions)
    ) |>
      group_by(across(everything())) |>
      summarise(nb = n(), .groups = "keep")

    if (strict_interaction_types & !is.null(interaction_types)) {
      tib_globi <- tib_globi |>
        filter(interaction_type %in% interaction_types)
    }

    if (discard_synonym) {
      tib_globi <- tib_globi |>
        filter(source_taxon_name == tax_i)
    }

    if (nrow(tib_globi) == 0) {
      if (verbose) {
        cli::cli_alert_warning("No interaction found for {.emph {tax_i}}")
      }
    } else {
      tib_globi <- tib_globi |>
        group_by(interaction_type, target_taxon_name) |>
        summarise(nb = sum(nb), .groups = "keep") |>
        arrange(desc(nb))

      if (valid_taxo_target_taxon) {
        nb_int_before <- nrow(tib_globi)
        # extract only letters and space to avoid issues with gna_verifier
        target_taxon_name <- stringr::str_extract_all(
          pattern = "[A-Za-z ]+",
          unique(tib_globi$target_taxon_name),
          simplify = TRUE
        )[, 1]

        if (length(target_taxon_name) > batch_size_gna_verifier) {
          n_names <- length(target_taxon_name)
          n_batches <- ceiling(n_names / batch_size_gna_verifier)

          verif_target_taxon_list <- list()

          for (i in 1:n_batches) {
            start_idx <- (i - 1) * batch_size_gna_verifier + 1
            end_idx <- min(i * batch_size_gna_verifier, n_names)
            current_batch <- target_taxon_name[start_idx:end_idx]

            batch_result <- taxize::gna_verifier(
              current_batch,
              data_sources = data_sources
            )
            verif_target_taxon_list[[i]] <- batch_result
          }
          verif_target_taxon <- do.call(rbind, verif_target_taxon_list)
        } else {
          verif_target_taxon <- taxize::gna_verifier(
            target_taxon_name,
            data_sources = data_sources
          )
        }

        tib_globi <- tib_globi |>
          filter(
            target_taxon_name %in%
              verif_target_taxon$submittedName[
                !is.na(verif_target_taxon$currentCanonicalSimple)
              ]
          )

        tib_globi <- tib_globi |>
          right_join(
            distinct(data.frame(
              "target_taxon_name" = verif_target_taxon$submittedName,
              "target_taxon_Canonical" = verif_target_taxon$currentCanonicalSimple
            )),
            by = join_by(target_taxon_name)
          ) |>
          filter(!is.na(interaction_type))

        if (!add_target_canonical) {
          tib_globi <- tib_globi |>
            mutate(target_taxon_Canonical = target_taxon_name)
        }

        tib_globi_i <- tib_globi |>
          tidyr::pivot_wider(
            names_from = interaction_type,
            values_from = target_taxon_Canonical
          ) |>
          ungroup() |>
          mutate(across(everything(), function(x) {
            paste0(na.omit(x), collapse = "; ")
          })) |>
          distinct()

        if (verbose) {
          cli::cli_alert_info(
            "After verification of valid target taxon names: {.val {nrow(tib_globi)}}/{.val {nb_int_before}} interactions kept for {.emph {tax_i}}"
          )
        }
      } else {
        tib_globi_i <- tib_globi |>
          tidyr::pivot_wider(
            names_from = interaction_type,
            values_from = target_taxon_name,
            values_fn = \(x) paste0(x, collapse = "; ")
          ) |>
          mutate(across(everything(), function(x) {
            paste0(na.omit(x), collapse = "; ")
          })) |>
          distinct()
      }

      tib_globi_i$taxa_name <- tax_i
      tib_globi_all <- bind_rows(
        tib_globi_all,
        tib_globi_i
      )
    }
  }
  if (is.null(tib_globi_all)) {
    if (verbose) {
      cli::cli_alert_warning(c(
        "No interaction found for any taxon at the specified taxonomic rank.",
        "i" = "Please check the {.arg taxonomic_rank} parameter and your phyloseq object."
      ))
    }
    if (add_to_phyloseq) {
      return(physeq)
    } else {
      return(tib_globi_all)
    }
  }

  if (add_to_phyloseq) {
    return(augment_tax_table(
      physeq,
      tib_globi_all,
      taxonomic_rank = taxonomic_rank,
      col_prefix = col_prefix,
      overwrite = overwrite
    ))
  } else {
    return(tib_globi_all |> relocate(taxa_name))
  }
}
