#' Verify taxonomic assignment using BLAST against NCBI nucleotide database
#'
#' @description
#' <a href="https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle">
#' <img src="https://img.shields.io/badge/lifecycle-experimental-orange" alt="lifecycle-experimental"></a>
#'
#' The idea is to take the binomial taxonomic name assigned to each ASV/OTU at
#' the Genus_species level, search for sequences in NCBI nucleotide database
#' corresponding to this taxon name (with some additional filters including
#' the marker name), retrieve the sequences in fasta format, and then perform
#' a BLAST search of retrieved sequences against the ASV/OTU sequences.
#'
#' We can therefore test for each ASV/OTU if the best BLAST hit corresponds
#' to the same taxon name as the one assigned to the ASV/OTU. Moreover, we
#' can also detect some cases where a better taxonomic assignment can be
#' proposed based on the BLAST results limited to species name already present
#' in the phyloseq object.
#'
#' Note that this function need a physeq object and cannot works with a
#' list of taxonomic names (taxnames is not a parameter of the function).
#'
#' @param physeq (required) A phyloseq object
#' @param taxonomic_rank (required, default = "currentCanonicalSimple")
#' The column(s) present in the @tax_table slot of the phyloseq object. Can
#' be a vector of two columns (e.g. c("Genus", "Species")).
#' @param marker (required) A character vector of marker names to be used
#' in the search term. For example, c("ITS", "internal transcribed spacer")
#' for fungal ITS sequences.
#' Note that the marker names should be present in the title of the sequences
#' in NCBI nucleotide database.
#' @param id_cut (default: 99) minimum % identity to consider a BLAST hit
#' as a good match. A 100 value means that only perfect matches are considered
#' as good matches.
#' @param retmax (default: 500) maximum number of sequences to retrieve
#' from NCBI nucleotide database for each taxon name.
#' @param add_to_phyloseq (logical, default TRUE) If TRUE, a new phyloseq object
#' is returned with new columns in the tax_table.
#' @param verbose (logical, default TRUE) If TRUE, prompt some messages.
#' @param start_date The start date for the search. If NULL (default),
#' the search is not limited by date. The date must be in the format
#' "YYYY-MM-DD".
#' @param end_date The end date for the search. If NULL (default), the search
#' is not limited by date. If start_date is not NULL and end_date is NULL,
#' the end_date is set to today's date. The date must be in the format
#' "YYYY-MM-DD".
#' @param min_length (int, default 300) Minimum sequence length to consider
#'  in the search.
#' @param max_length (int, default 4000) Maximum sequence length to consider
#'  in the search.
#' @param refseq_only (logical, default FALSE) If TRUE, only sequences from the
#'  RefSeq database are retrieved. RefSeq is a curated non-redundant database
#'  of sequences from NCBI. If FALSE, all sequences from NCBI nucleotide database
#'  are retrieved. Note that using refseq_only = TRUE is experimental and may
#'  lead to no sequence retrieved for some taxon names.
#' @param sup_params (char) Additional parameters to be added to the search term.
#'   By default set to ("NOT uncultured[Title] NOT clone[Title]") to exclude
#'   uncultured and clone sequences.
#' @param min_cover_cut (default: 50) minimum percentage of the ASV/OTU
#'   sequence covered by the alignment. The cover is computed on the ASV/OTU
#'   sequence, not on the NCBI one, which is usually much longer than a
#'   metabarcoding amplicon.
#' @param ... Additional parameters to be passed to
#'    [MiscMetabar::blast_to_phyloseq()] including: `nproc`, `e_value_cut` and
#'     `args_blastn`
#' @param discard_genus_alone (logical, default `TRUE` when
#'  `taxonomic_rank == "currentCanonicalSimple"`). Passed to
#'  [taxonomic_rank_to_taxnames()].
#' @param discard_NA (logical, default `TRUE`). Passed to
#'  [taxonomic_rank_to_taxnames()].
#'
#' @returns Either a list (if add_to_phyloseq = FALSE) or a new phyloseq
#' object, if add_to_phyloseq = TRUE, with new columns based on the
#'  `tib_retroblast` tibble describe below:
#'
#'  The list is composed of two elements:
#'   1. `tib_retroblast`: A tibble with one row for each taxa of the phyloseq object:
#'      - `taxa_name`: Name of the taxa (ASV/OTU) in the phyloseq object
#'      - `taxnames_species`: Taxonomic name of the taxa, used to query NCBI
#'      nucleotide database
#'      - `blast_queried`: (logical) TRUE if the taxonomic name was queried
#'      for sequences
#'      - `blast_result`: (logical) TRUE if the queried name has at least one
#'       blast result
#'      - `good_assign`: (logical) TRUE for a good assignation (best blast
#'      hit with %identity >= id_cut corresponding to the same taxon name
#'      as the one assigned to the ASV/OTU)
#'      - `alt_assign`: (character) The alternative assignation proposed
#'      (best blast hit with %identity >= id_cut and taxon name present in
#'       the phyloseq object), `NA` for a taxa without alternative. The
#'       column is `FALSE` when no taxa has an alternative.
#'
#'   2. `entrez_search`: A list of the rentrez::entrez_search results
#'   for each taxon name
#' @export
#' @author Adrien Taudiere
#' @seealso [MiscMetabar::blast_to_phyloseq()], [rentrez::entrez_search()]
#' @examples
#' \dontrun{
#' data_fungi_mini_cleanNames <-
#'   gna_verifier_pq(data_fungi_mini,
#'     data_sources = 210)
#'
#' res_retro <- tax_retroblast_pq(data_fungi_mini_cleanNames,
#'   marker = c("ITS", "internal transcribed spacer"),
#'   retmax = 10,
#'    id_cut = 99,
#'    add_to_phyloseq = FALSE
#' )
#'
#' res_retro$tib_retroblast |>
#'   summarise(
#'     prop_good_assign = sum(good_assign) / sum(blast_result),
#'     n_alt_assign = sum(!is.na(alt_assign))
#'   )
#'
#' table(res_retro$tib_retroblast$alt_assign)
#'
#' res_retro_100 <- tax_retroblast_pq(data_fungi_mini_cleanNames,
#'   marker = c("ITS", "internal transcribed spacer"),
#'   retmax = 100, id_cut = 100,
#'   add_to_phyloseq = FALSE
#' )
#'
#' # nb of queried names for sequences (id=100%)
#' res_retro_100$tib_retroblast$blast_queried |> sum()
#' # nb of queried names with at least one blast result (id=100%)
#' res_retro_100$tib_retroblast$blast_result |> sum()
#' # nb of good assignation (id=100%)
#' res_retro_100$tib_retroblast$good_assign |> sum()
#' # nb of alternative assignation proposed (id=100%)
#' res_retro_100$tib_retroblast$alt_assign |>
#'   is.na() |>
#'   sapply(isFALSE) |>
#'   sum()
#'
#' }
#' @inheritParams augment_tax_table
tax_retroblast_pq <- function(
  physeq,
  taxonomic_rank = "currentCanonicalSimple",
  marker = NULL,
  id_cut = 99,
  retmax = 500,
  add_to_phyloseq = TRUE,
  overwrite = FALSE,
  verbose = TRUE,
  start_date = NULL,
  end_date = NULL,
  min_length = 300,
  max_length = 4000,
  refseq_only = FALSE,
  sup_params = "NOT uncultured[Title] NOT clone[Title]",
  min_cover_cut = 50,
  discard_genus_alone = identical(taxonomic_rank, "currentCanonicalSimple"),
  discard_NA = TRUE,
  ...
) {
  check_package("rentrez")
  if (verbose) {
    # NCBI nucleotide is searched by NCBI Taxonomy organism names
    check_source_backbone(
      physeq,
      expected_source = 4L,
      taxonomic_rank = taxonomic_rank
    )
  }

  # Without these checks every taxon comes back with blast_result = FALSE,
  # which reads as "no hit"
  if (is.null(marker)) {
    cli::cli_abort(
      "{.arg marker} is required, e.g. {.code c(\"ITS\", \"internal transcribed spacer\")}."
    )
  }
  if (is.null(physeq@refseq)) {
    cli::cli_abort(
      "The phyloseq object has no {.field refseq} slot: the sequences are needed for the BLAST."
    )
  }
  for (date in c(start_date, end_date)) {
    if (is.na(as.Date(date, format = "%Y-%m-%d"))) {
      cli::cli_abort(
        "{.arg start_date} and {.arg end_date} must be in the format {.val YYYY-MM-DD}, not {.val {date}}."
      )
    }
  }

  taxnames <- taxonomic_rank_to_taxnames(
    physeq = physeq,
    taxonomic_rank = taxonomic_rank,
    discard_genus_alone = discard_genus_alone,
    discard_NA = discard_NA
  )

  res_tax <- vector("list", length = length(taxnames))
  names(res_tax) <- taxnames
  res_tax2 <- vector("list", length = length(taxnames))
  names(res_tax2) <- taxnames
  search_res <- vector("list", length = length(taxnames))
  names(search_res) <- taxnames

  if (verbose) {
    pb <- cli::cli_progress_bar(total = length(taxnames))
  }

  for (i in seq_along(taxnames)) {
    tax_i <- taxnames[i]
    if (verbose) {
      cli::cli_progress_update(id = pb, set = i)
      cli::cli_alert_info("Processing taxon: {.emph {tax_i}}")
    }

    taxa_pq_i <- select_taxa_pq(
      physeq,
      taxnames = tax_i,
      taxonomic_rank = taxonomic_rank,
      verbose = FALSE
    ) |>
      clean_pq(silent = TRUE) |>
      taxa_names()

    if (!is.null(start_date)) {
      if (is.null(end_date)) {
        end_date <- format(Sys.Date(), "%Y-%m-%d")
      }
      search_term <-
        paste0(
          tax_i,
          "[Organism]",
          # " AND ", marker, "[Title] ",
          paste0(
            " AND (",
            paste(paste0(marker, "[Title]"), collapse = " OR "),
            ")"
          ),
          " AND ",
          # Entrez reads date ranges written YYYY/MM/DD only
          gsub("-", "/", start_date),
          ":",
          gsub("-", "/", end_date),
          "[PDAT]",
          " AND ",
          min_length,
          ":",
          max_length,
          "[SLEN] ",
          sup_params
        )
    } else {
      search_term <-
        paste0(
          tax_i,
          "[Organism]",
          ifelse(
            length(marker) == 1,
            paste0(" AND ", marker, "[Title]"),
            paste0(
              " AND (",
              paste(paste0(marker, "[Title]"), collapse = " OR "),
              ")"
            )
          ),
          " AND ",
          min_length,
          ":",
          max_length,
          "[SLEN] ",
          sup_params
        )
    }

    if (refseq_only) {
      search_term <- paste0(search_term, " AND refseq[Filter]")
    }
    search_res[[tax_i]] <- rentrez::entrez_search(
      db = "nucleotide",
      term = search_term,
      retmax = retmax
    )

    if (verbose) {
      cli::cli_alert_info("Search term: {.code {search_term}}")
      cli::cli_alert_info(
        "Number of results for {.emph {tax_i}}: {.val {search_res[[tax_i]]$count}}"
      )
      cli::cli_alert_info(
        "Number of FASTA sequences retrieved: {.val {length(search_res[[tax_i]]$ids)}}"
      )
    }
    if (search_res[[tax_i]]$count == 0) {
      if (verbose) {
        cli::cli_alert_warning("No sequence found for {.emph {tax_i}}")
      }
      res_tax_i <- FALSE
      res_tax[[tax_i]] <- res_tax_i
      next
    }
    if (length(search_res[[tax_i]]$ids) < 101) {
      search_id <- search_res[[tax_i]]$ids
      seq_fasta <- rentrez::entrez_fetch(
        db = "nucleotide",
        id = search_id,
        rettype = "fasta"
      )
    } else {
      search_id <-
        split(
          search_res[[tax_i]]$ids,
          ceiling(seq_along(search_res[[tax_i]]$ids) / 100)
        )

      seq_fasta <- lapply(search_id, function(x) {
        rentrez::entrez_fetch(
          db = "nucleotide",
          id = x,
          rettype = "fasta"
        )
      })
      seq_fasta <- paste0(seq_fasta, collapse = "\n")
    }
    temp_fasta <- tempfile()
    write(seq_fasta, file = temp_fasta)

    res_b_raw <- blast_to_phyloseq(
      physeq,
      seq2search = temp_fasta,
      unique_per_seq = FALSE,
      id_cut = id_cut,
      min_cover_cut = 0,
      ...
    )
    if (!is.null(res_b_raw)) {
      taxa_cover <- 100 *
        res_b_raw[["Alignment length"]] /
        res_b_raw[["Taxa seq. length"]]
      res_b_raw <- res_b_raw[taxa_cover >= min_cover_cut, , drop = FALSE]
    }
    if (is.null(res_b_raw) || nrow(res_b_raw) == 0) {
      res_tax_i <- FALSE
      res_tax[[tax_i]] <- res_tax_i
    } else {
      res_b <- res_b_raw |>
        group_by(`Taxa name`) |>
        arrange(desc(`% id. match`)) |>
        filter(row_number() == 1)

      taxa_blast <- res_b |>
        pull(`Taxa name`)

      res_tax_i <- taxa_pq_i %in% taxa_blast
      names(res_tax_i) <- taxa_pq_i
      res_tax[[tax_i]] <- res_tax_i

      res_tax2[[tax_i]] <- taxa_blast[!taxa_blast %in% taxa_pq_i]
    }
  }

  # Complete progress bar
  if (verbose) {
    cli::cli_progress_done(id = pb)
  }

  no_blast_results <- lapply(res_tax2, is.null) |>
    unlist()

  good_taxa <- unlist(lapply(res_tax, \(x) names(x)[x]), use.names = FALSE)

  alternative_assignation <- tibble(
    "alt_assign" = rep(names(res_tax2), lengths(res_tax2)),
    "taxa_name" = unlist(res_tax2, use.names = FALSE)
  )

  tib_retroblast <-
    tibble(
      "taxa_name" = taxa_names(physeq),
      "taxnames_species" = taxonomic_rank_to_taxnames(
        physeq,
        taxonomic_rank = taxonomic_rank,
        discard_genus_alone = FALSE,
        discard_NA = FALSE,
        distinct_names = FALSE
      ),
    ) |>
    mutate("blast_queried" = taxnames_species %in% taxnames) |>
    mutate(
      "blast_result" = taxnames_species %in%
        names(no_blast_results)[!no_blast_results]
    ) |>
    mutate(
      "good_assign" = taxa_name %in% good_taxa
    )

  if (nrow(alternative_assignation) > 0) {
    tib_retroblast <- tib_retroblast |>
      left_join(alternative_assignation, by = join_by(taxa_name)) |>
      mutate(good_assign = ifelse(is.na(alt_assign), good_assign, FALSE))
  } else {
    tib_retroblast <- tib_retroblast |>
      mutate("alt_assign" = FALSE)
  }
  if (add_to_phyloseq) {
    new_physeq <- drop_existing_tax_cols(
      physeq,
      setdiff(colnames(tib_retroblast), "taxa_name"),
      overwrite = overwrite
    )

    tax_tab <- as.data.frame(new_physeq@tax_table)
    tax_tab$taxa_name <- taxa_names(physeq)

    new_physeq@tax_table <-
      left_join(tax_tab, tib_retroblast, by = join_by(taxa_name)) |>
      as.matrix() |>
      tax_table()

    taxa_names(new_physeq@tax_table) <- taxa_names(physeq)

    return(new_physeq)
  } else {
    return(list(
      "tib_retroblast" = tib_retroblast,
      "entrez_search" = search_res
    ))
  }
}
