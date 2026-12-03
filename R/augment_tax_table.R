#' Merge per-taxon information into the tax_table of a phyloseq object
#'
#' @description
#' <a href="https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle">
#' <img src="https://img.shields.io/badge/lifecycle-experimental-orange" alt="lifecycle-experimental"></a>
#'
#' Internal helper shared by the `tax_*_pq` family. It owns the "merge-back"
#' step common to every function that augments a phyloseq object with
#' externally-fetched, per-taxon information: build the join key from the
#' `taxonomic_rank` column(s), handle `col_prefix` collisions, left-join the
#' information tibble, and rebuild the `tax_table` slot while preserving the
#' original taxa order and names. Each `tax_*_pq` function only has to produce
#' `info_tbl`; the external fetch stays in the caller.
#'
#' @details
#' **Key invariant.** `info_tbl` must be keyed (column `info_key`) by the
#' *submitted query name* -- the value produced by [taxnames_from_rank()] /
#' [taxonomic_rank_to_taxnames()] that was sent to the external database -- and
#' **not** by whatever name the database returned. Keying on the query name is
#' what makes the join correct without re-verifying names: both sides live in
#' the same namespace by construction. This module is deliberately network-free
#' and does not call [gna_verifier_pq()]; name harmonisation belongs upstream
#' (run [gna_verifier_pq()] first and pass
#' `taxonomic_rank = "currentCanonicalSimple"`) or inside the caller's fetch.
#'
#' The join is a `left_join` with `relationship = "many-to-one"`: every taxon is
#' kept (unmatched taxa get `NA`), and a duplicated key in `info_tbl` is a hard
#' error rather than a silent row multiplication.
#'
#' @param physeq (required) A phyloseq object.
#' @param info_tbl (required) A tibble or data frame with one row per taxon,
#'  keyed by `info_key`. All other columns are added to the `tax_table`.
#' @param taxonomic_rank (character) The column(s) of `physeq@tax_table` whose
#'  pasted value (via [taxnames_from_rank()]) forms the join key.
#' @param info_key (character, default `"taxa_name"`) The column of `info_tbl`
#'  holding the submitted query name to join on.
#' @param col_prefix (character, default `NULL`) Prefix added to every new
#'  column.
#' @param keep_key (logical, default `TRUE`) If `TRUE`, retain the join key in
#'  the result as a `taxa_name` column (overwriting any existing one); if
#'  `FALSE`, drop it and leave any existing `taxa_name` column untouched.
#' @param overwrite (logical, default `FALSE`) What to do when a new column
#'  already exists in the `tax_table`, for instance when the function is run
#'  a second time on its own result. If `FALSE`, the function stops; if
#'  `TRUE`, the existing columns are replaced. A `col_prefix` adds the new
#'  columns under other names instead.
#'
#' @returns A phyloseq object whose `tax_table` carries the new columns, with
#'  the original taxa order and `taxa_names()` preserved.
#'
#' @author Adrien Taudiere
#' @keywords internal
#' @seealso [taxnames_from_rank()], [taxonomic_rank_to_taxnames()]
augment_tax_table <- function(
  physeq,
  info_tbl,
  taxonomic_rank,
  info_key = "taxa_name",
  col_prefix = NULL,
  keep_key = TRUE,
  overwrite = FALSE
) {
  if (!info_key %in% colnames(info_tbl)) {
    cli::cli_abort(
      "{.arg info_key} = {.val {info_key}} is not a column of {.arg info_tbl}."
    )
  }

  new_cols <- setdiff(colnames(info_tbl), info_key)

  physeq <- drop_existing_tax_cols(
    physeq,
    paste0(col_prefix, new_cols),
    overwrite = overwrite,
    protected = taxonomic_rank
  )

  if (!is.null(col_prefix)) {
    info_tbl <- info_tbl |>
      dplyr::rename_with(
        ~ paste0(col_prefix, .x),
        .cols = -dplyr::all_of(info_key)
      )
  }

  # Build the phyloseq-side join key with the same cleanup as the query side.
  tax_tab <- as.data.frame(unclass(physeq@tax_table), stringsAsFactors = FALSE)
  if (keep_key) {
    tax_tab[["taxa_name"]] <- NULL
  }
  tax_tab$.taxa_key <- taxnames_from_rank(
    physeq@tax_table,
    taxonomic_rank,
    clean = TRUE
  )

  join_by <- info_key
  names(join_by) <- ".taxa_key"
  merged <- dplyr::left_join(
    tax_tab,
    info_tbl,
    by = join_by,
    relationship = "many-to-one"
  )

  if (keep_key) {
    merged$taxa_name <- merged$.taxa_key
  }
  merged$.taxa_key <- NULL

  new_physeq <- physeq
  new_physeq@tax_table <- phyloseq::tax_table(as.matrix(merged))
  rownames(new_physeq@tax_table) <- phyloseq::taxa_names(physeq)

  new_physeq
}

#' Single rule for new `tax_table` columns that already exist
#'
#' Every function that adds columns to a `tax_table` goes through this check:
#' it stops when a new column already exists, unless `overwrite = TRUE`, in
#' which case the existing columns are dropped so that the new ones replace
#' them.
#'
#' @param physeq A phyloseq object.
#' @param new_cols (character) Names of the columns about to be added.
#' @param overwrite (logical) Replace the existing columns instead of stopping.
#' @param protected (character) Columns that are never replaced (the
#'  `taxonomic_rank` used as join key).
#' @param call Environment used in the error message.
#'
#' @returns `physeq`, without the columns of `new_cols` when `overwrite` is
#'  `TRUE`.
#'
#' @author Adrien Taudiere
#' @keywords internal
drop_existing_tax_cols <- function(
  physeq,
  new_cols,
  overwrite = FALSE,
  protected = NULL,
  call = parent.frame()
) {
  existing <- intersect(new_cols, colnames(physeq@tax_table))
  if (length(existing) == 0) {
    return(physeq)
  }
  if (!overwrite) {
    cli::cli_abort(
      c(
        "Column{?s} {.val {existing}} already exist{?s/} in the {.field tax_table}.",
        "i" = "Pass {.code overwrite = TRUE} to replace {cli::qty(length(existing))}{?it/them}, or a column prefix to add the new columns under other names."
      ),
      call = call
    )
  }
  locked <- intersect(existing, protected)
  if (length(locked) > 0) {
    cli::cli_abort(
      "Column{?s} {.val {locked}} {?is/are} used as {.arg taxonomic_rank} and cannot be replaced: pass a column prefix.",
      call = call
    )
  }
  cli::cli_alert_info(
    "{.val {length(existing)}} existing column{?s} of the {.field tax_table} {?is/are} replaced."
  )
  physeq@tax_table <- physeq@tax_table[,
    setdiff(colnames(physeq@tax_table), existing),
    drop = FALSE
  ]
  physeq
}
