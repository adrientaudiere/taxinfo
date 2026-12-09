#' Select taxa in a phyloseq object based on names in a given column of the tax_table
#'
#' @description
#' <a href="https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle">
#' <img src="https://img.shields.io/badge/lifecycle-experimental-orange" alt="lifecycle-experimental"></a>
#'
#' Select taxa in a phyloseq object based on names in a given column of the tax_table.
#'
#' @param physeq A phyloseq object
#' @param taxnames (required) A character vector of taxonomic names to
#'  select. When a single taxon is selected, the phylogenetic tree of
#'  `physeq` is dropped (a tree cannot hold a single tip).
#' @param taxonomic_rank (Character, default "currentCanonicalSimple")
#'  The column(s) present in the @tax_table slot of the phyloseq object. Can
#'  be a vector of two columns (e.g. c("Genus", "Species")).
#' @param verbose (logical, default TRUE) If TRUE, prompt some messages.
#' @param clean_pq (logical, default FALSE) If TRUE, clean the phyloseq object
#' after subsetting (i.e. remove empty taxa and samples). If FALSE, only
#' empty taxa are removed to take all samples.
#' @param ... Additional arguments to pass to [MiscMetabar::subset_taxa_pq()].
#'
#' @returns A new phyloseq object containing only the selected taxa.
#' @export
#' @seealso [MiscMetabar::subset_taxa_pq()]
#' @author Adrien Taudiere
#'
#' @examples
#' \dontrun{
#' data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini, data_sources = 210)
#'
#' select_taxa_pq(data_fungi_mini_cleanNames,
#'   taxonomic_rank = "currentCanonicalSimple",
#'   taxnames = c("Xylodon flaviporus", "Basidiodendron eyrei"),
#'   verbose = FALSE,
#'   clean_pq = FALSE
#' )
#' }
#' select_taxa_pq(data_fungi,
#'   taxonomic_rank = c("Genus", "Species"),
#'   taxnames = c("Xylodon flaviporus"), verbose = FALSE, clean_pq = FALSE
#' )
#'
#' select_taxa_pq(data_fungi, taxonomic_rank = "Trait", taxnames = c("Soft Rot")) |>
#'   summary_plot_pq()
select_taxa_pq <- function(
  physeq,
  taxnames,
  taxonomic_rank = "currentCanonicalSimple",
  verbose = TRUE,
  clean_pq = FALSE,
  ...
) {
  verify_pq(physeq, verbose = verbose)
  if (missing(taxnames) || length(taxnames) == 0) {
    cli::cli_abort(
      "{.arg taxnames} must hold at least one taxonomic name to select."
    )
  }

  taxnames_in_physeq <- apply(
    physeq@tax_table[, taxonomic_rank],
    1,
    paste,
    collapse = " "
  )

  cond <- taxnames_in_physeq %in% taxnames
  names(cond) <- taxa_names(physeq)

  if (!any(cond)) {
    cli::cli_abort(c(
      "No taxa match the requested {.arg taxnames}.",
      "i" = "Searched the {.val {taxonomic_rank}} tax_table column(s) for {.val {taxnames}}."
    ))
  }

  if (verbose && sum(cond) < 2 && !is.null(phyloseq::phy_tree(physeq, FALSE))) {
    cli::cli_alert_info(
      "A single taxon is selected: the phylogenetic tree is dropped."
    )
  }
  # phyloseq warns that a tree cannot hold a single tip
  new_physeq <- muffle_warning(
    subset_taxa_pq(
      physeq,
      cond,
      verbose = verbose,
      clean_pq = clean_pq,
      ...
    ) |>
      clean_pq(silent = !verbose, remove_empty_samples = FALSE),
    "attempted to reduce tree"
  )

  return(new_physeq)
}
