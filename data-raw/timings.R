# Elapsed time of the main taxinfo functions for several dataset sizes.
#
# Usage, from the taxinfo root:        Rscript data-raw/timings.R
# Other sizes (distinct species names): Rscript data-raw/timings.R 5 20
# Writes data-raw/timings.csv, read by README.Rmd.
#
# The size of a dataset is its number of distinct species names, because the
# functions query each name once. The names of `data_fungi` (MiscMetabar) are
# shuffled once and a dataset keeps the taxa bearing the first `n` names, so
# each dataset contains the smaller ones. Its names are verified with
# gna_verifier_pq(), then every other function runs on the verified object,
# with its default arguments. tax_gbif_alt() needs GBIF credentials: it files
# one download request per dataset on the GBIF account. All functions but
# tax_info_pq() query an online service: a time depends on the network and on
# the load of the service that day. Each cell is a single run, to be read as an
# order of magnitude. A call that fails is left empty with a message. The CSV
# is rewritten after each size, so an interrupted run keeps the sizes done.
#
# To add a function: add one entry to `funs`.

suppressMessages(pkgload::load_all(".", quiet = TRUE))
data("data_fungi", package = "MiscMetabar")

# Species names (binomials) of every taxon of data_fungi, NA when unidentified.
names_all <- as.vector(
  gna_verifier_pq(data_fungi, verbose = FALSE)@tax_table[,
    "currentCanonicalSimple"
  ]
)
names_all[!grepl(" ", names_all)] <- NA
set.seed(1)
species <- sample(unique(stats::na.omit(names_all)))

sizes <- as.integer(commandArgs(trailingOnly = TRUE))
if (length(sizes) == 0) {
  sizes <- c(5, 20, 80, length(species))
}
stopifnot(!anyNA(sizes), sizes > 0, sizes <= length(species))

out_csv <- file.path("data-raw", "timings.csv")
fungal_traits <- system.file(
  "extdata",
  "fungal_traits.csv",
  package = "taxinfo"
)

funs <- list(
  tax_gbif_occur_pq = \(pq) tax_gbif_occur_pq(pq, verbose = FALSE),
  tax_gbif_alt = \(pq) tax_gbif_alt(pq, verbose = FALSE),
  # One test point (Paris), as in the example of the function.
  tax_check_ecoregion = \(pq) {
    tax_check_ecoregion(
      pq,
      longitudes = 2.3522,
      latitudes = 48.8566,
      verbose = FALSE
    )
  },
  tax_get_wk_info_pq = \(pq) tax_get_wk_info_pq(pq, verbose = FALSE),
  tax_globi_pq = \(pq) tax_globi_pq(pq, verbose = FALSE),
  tax_oa_pq = \(pq) tax_oa_pq(pq, verbose = FALSE),
  tax_info_pq = \(pq) {
    tax_info_pq(
      pq,
      taxonomic_rank = "genusEpithet",
      file_name = fungal_traits,
      csv_taxonomic_rank = "GENUS",
      col_prefix = "ft_",
      sep = "\t",
      verbose = FALSE
    )
  }
)

# Elapsed seconds of `fun(pq)`, with its result (NULL when the call fails).
time_one <- function(label, fun, pq) {
  res <- NULL
  elapsed <- tryCatch(
    unname(system.time(res <- suppressWarnings(fun(pq)))["elapsed"]),
    error = function(e) {
      message(label, " failed: ", conditionMessage(e))
      NA_real_
    }
  )
  message(sprintf(
    "%-20s %5d taxa %8.1f s",
    label,
    phyloseq::ntaxa(pq),
    elapsed
  ))
  list(elapsed = elapsed, result = res)
}

rows <- list()
for (n in sizes) {
  pq <- phyloseq::prune_taxa(names_all %in% species[seq_len(n)], data_fungi)
  verified <- time_one(
    "gna_verifier_pq",
    \(pq) gna_verifier_pq(pq, verbose = FALSE),
    pq
  )
  elapsed <- c(gna_verifier_pq = verified$elapsed)
  n_names <- NA_integer_
  if (!is.null(verified$result)) {
    n_names <- length(taxonomic_rank_to_taxnames(
      verified$result,
      taxonomic_rank = "currentCanonicalSimple",
      discard_genus_alone = TRUE
    ))
    for (f in names(funs)) {
      elapsed[f] <- time_one(f, funs[[f]], verified$result)$elapsed
    }
  }
  rows[[length(rows) + 1]] <- data.frame(
    date = as.character(Sys.Date()),
    fun = names(elapsed),
    n_names = n_names,
    n_taxa = phyloseq::ntaxa(pq),
    elapsed_s = round(unname(elapsed), 1)
  )
  utils::write.csv(do.call(rbind, rows), out_csv, row.names = FALSE, na = "")
  message("Wrote ", out_csv, " (", n, " species names)")
}
