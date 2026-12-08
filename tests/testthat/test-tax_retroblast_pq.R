# Test tax_retroblast_pq function
# Examples from man page: tax_retroblast_pq.Rd

# Prune to 2 taxa: tax_retroblast_pq runs a local makeblastdb + blastn per
# taxon, so the cost scales with taxa count. Two taxa exercise the full code
# path while keeping the (cassette-replayed) tests fast.
retro_pq <- function() {
  pq <- load_clean_pq()
  phyloseq::prune_taxa(phyloseq::taxa_names(pq)[1:2], pq)
}

test_that("tax_retroblast_pq input validation", {
  # Test with NULL phyloseq object
  expect_error(tax_retroblast_pq(NULL))
})

# Examples from man page: tax_retroblast_pq.Rd (lines 114-144)
test_that("tax_retroblast_pq returns list with expected structure and columns", {
  skip_on_cran()
  skip_if(Sys.which("blastn") == "" || Sys.which("makeblastdb") == "")
  vcr::use_cassette("retroblast_structure", {
    res_retro <- tax_retroblast_pq(
      retro_pq(),
      marker = c("ITS", "internal transcribed spacer"),
      retmax = 5,
      id_cut = 99,
      add_to_phyloseq = FALSE
    )
  })

  # Should return a list
  expect_type(res_retro, "list")
  expect_true("tib_retroblast" %in% names(res_retro))
  expect_true("entrez_search" %in% names(res_retro))

  # tib_retroblast should be a tibble with the expected columns
  expect_s3_class(res_retro$tib_retroblast, "tbl_df")
  expected_cols <- c(
    "taxa_name",
    "taxnames_species",
    "blast_queried",
    "blast_result",
    "good_assign"
  )
  for (col in expected_cols) {
    expect_true(
      col %in% colnames(res_retro$tib_retroblast),
      info = paste("Missing column:", col)
    )
  }
})

test_that("tax_retroblast_pq returns phyloseq with add_to_phyloseq = TRUE", {
  skip_on_cran()
  skip_if(Sys.which("blastn") == "" || Sys.which("makeblastdb") == "")
  vcr::use_cassette("retroblast_phyloseq", {
    res_retro <- tax_retroblast_pq(
      retro_pq(),
      marker = c("ITS", "internal transcribed spacer"),
      retmax = 5,
      id_cut = 99
    )
  })

  expect_s4_class(res_retro, "phyloseq")
})

test_that("tax_retroblast_pq verbose parameter works", {
  skip_on_cran()
  skip_if(Sys.which("blastn") == "" || Sys.which("makeblastdb") == "")
  vcr::use_cassette("retroblast_verbose", {
    expect_no_error(tax_retroblast_pq(
      retro_pq(),
      marker = c("ITS"),
      retmax = 5,
      id_cut = 99,
      add_to_phyloseq = FALSE,
      verbose = FALSE
    ))
  })
})

test_that("tax_retroblast_pq rejects a missing marker and a wrong date format", {
  skip_if_not_installed("rentrez")
  physeq <- no_match_physeq()
  expect_error(
    tax_retroblast_pq(physeq, taxonomic_rank = "Genus", verbose = FALSE),
    "marker"
  )
  expect_error(
    tax_retroblast_pq(
      physeq,
      taxonomic_rank = "Genus",
      marker = "ITS",
      start_date = "01/01/2015",
      verbose = FALSE
    ),
    "YYYY-MM-DD"
  )
})

test_that("tax_retroblast_pq computes the cover on the taxon sequence", {
  skip_if_not_installed("rentrez")
  pq <- load_clean_pq()
  pq <- phyloseq::prune_taxa(c("ASV35", "ASV53"), pq)
  blast_args <- NULL
  local_mocked_bindings(
    entrez_search = function(...) list(count = 1, ids = "1"),
    entrez_fetch = function(...) ">seq\nACGT",
    .package = "rentrez"
  )
  local_mocked_bindings(
    blast_to_phyloseq = function(...) {
      blast_args <<- list(...)
      data.frame(
        "Taxa name" = c("ASV53", "ASV35"),
        "Taxa seq. length" = c(344, 344),
        "Alignment length" = c(344, 100),
        "% id. match" = c(100, 99.5),
        check.names = FALSE
      )
    }
  )
  retro <- function(...) {
    res <- tax_retroblast_pq(
      pq,
      marker = "ITS",
      add_to_phyloseq = FALSE,
      verbose = FALSE,
      ...
    )$tib_retroblast
    stats::setNames(res$good_assign, res$taxa_name)
  }

  expect_identical(retro(), c(ASV35 = FALSE, ASV53 = TRUE))
  expect_identical(blast_args$min_cover_cut, 0)
  expect_identical(retro(min_cover_cut = 0), c(ASV35 = TRUE, ASV53 = TRUE))
})

test_that("tax_retroblast_pq sends a valid Entrez date range", {
  skip_if_not_installed("rentrez")
  pq <- phyloseq::prune_taxa(c("ASV35", "ASV53"), load_clean_pq())
  term <- NULL
  local_mocked_bindings(
    entrez_search = function(term, ...) {
      term <<- term
      list(count = 0, ids = character())
    },
    .package = "rentrez"
  )
  suppressWarnings(tax_retroblast_pq(
    pq,
    marker = "ITS",
    start_date = "2015-01-01",
    end_date = "2020-12-31",
    add_to_phyloseq = FALSE,
    verbose = FALSE
  ))
  expect_match(term, ") AND 2015/01/01:2020/12/31[PDAT] AND ", fixed = TRUE)
})
