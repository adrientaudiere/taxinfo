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
