# Test tax_iucn_code_pq function
# Examples from man page: tax_iucn_code_pq.Rd

test_that("tax_iucn_code_pq input validation", {
  # Test with NULL phyloseq object
  expect_error(tax_iucn_code_pq(NULL))
})

# Examples from man page: tax_iucn_code_pq.Rd (lines 45-53)
test_that("tax_iucn_code_pq returns phyloseq with iucn_code column", {
  skip_on_cran()
  # Example: data_fungi_mini_cleanNames <- gna_verifier_pq(data_fungi_mini) |>
  #   tax_iucn_code_pq()
  vcr::use_cassette("iucn_phyloseq", {
    result <- tax_iucn_code_pq(load_clean_pq())
  })

  expect_s4_class(result, "phyloseq")
  expect_true("iucn_code" %in% colnames(result@tax_table))
})

test_that("tax_iucn_code_pq with taxnames returns tibble", {
  skip_on_cran()
  # Example: tax_iucn_code_pq(taxnames = c("Amanita muscaria", "Boletus edulis"))
  vcr::use_cassette("iucn_taxnames", {
    result <- tax_iucn_code_pq(
      taxnames = c("Amanita muscaria", "Boletus edulis")
    )
  })

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 2)
  expect_true("iucn_code" %in% colnames(result))
})

test_that("tax_iucn_code_pq returns NA for a taxon without IUCN category", {
  local_mocked_bindings(
    gbif_backbone_checklist = function(name_data, checklist = NULL, ...) {
      tibble::tibble(
        usageKey = c(1, 2),
        canonicalName = name_data,
        matchType = "EXACT",
        verbatim_name = name_data
      )
    },
    gbif_name_usage = function(key, ...) {
      list(data = list(code = if (key == 1) "LC"))
    }
  )
  res <- tax_iucn_code_pq(taxnames = c("Amanita muscaria", "Boletus edulis"))
  expect_equal(res$iucn_code, c("LC", NA))
})
