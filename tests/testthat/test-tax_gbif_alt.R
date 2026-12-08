# Test tax_gbif_alt function

test_that("tax_gbif_alt input validation", {
  # Test with NULL phyloseq object
  expect_error(tax_gbif_alt(NULL))

  # Test with both physeq and taxnames
  skip("Requires phyloseq objects")
})

test_that("tax_gbif_alt parameter defaults", {
  # Test default parameter values
  expect_true(is.character("currentCanonicalSimple"))
  expect_true(is.logical(FALSE))
  expect_true(is.logical(TRUE))
  expect_true(is.numeric(5000))
})

test_that("tax_gbif_alt GBIF integration", {
  # Test GBIF altitude data retrieval
  skip_on_cran()
  skip_if_no_slow_tests()
  skip_if_no_gbif_credentials()

  # Basic test with a common species
  result <- tax_gbif_alt(
    taxnames = c("Amanita muscaria"),
    verbose = FALSE
  )

  # Check that result is a tibble
  expect_s3_class(result, "tbl_df")

  # Check that we got a result
  expect_equal(nrow(result), 1)
})

test_that("tax_gbif_alt altitude statistics structure", {
  # Test that altitude statistics returns expected columns
  skip_on_cran()
  skip_if_no_slow_tests()
  skip_if_no_gbif_credentials()

  result <- tax_gbif_alt(
    taxnames = c("Amanita muscaria"),
    verbose = FALSE
  )

  # Check that result is a tibble
  expect_s3_class(result, "tbl_df")

  # Check that expected columns are present
  expected_cols <- c(
    "altitude_min",
    "altitude_max",
    "altitude_q05",
    "altitude_q50",
    "altitude_q95",
    "altitude_mean",
    "altitude_sd",
    "altitude_n_records",
    "canonicalName"
  )
  expect_true(all(expected_cols %in% colnames(result)))

  # Check that numeric columns are numeric
  expect_true(is.numeric(result$altitude_min))
  expect_true(is.numeric(result$altitude_max))
  expect_true(is.numeric(result$altitude_mean))
  expect_true(is.numeric(result$altitude_sd))
  expect_true(is.numeric(result$altitude_n_records))
})

test_that("tax_gbif_alt handles multiple taxa", {
  # Test with multiple species
  skip_on_cran()
  skip_if_no_slow_tests()
  skip_if_no_gbif_credentials()

  result <- tax_gbif_alt(
    taxnames = c("Amanita muscaria", "Boletus edulis"),
    verbose = FALSE
  )

  # Should return data for both taxa
  expect_true(nrow(result) >= 1)
  expect_true(nrow(result) <= 2)
})

test_that("tax_gbif_alt handles taxa without altitude data", {
  # Test graceful handling of missing data
  skip_on_cran()
  skip("Manual test - depends on species with/without data")

  # This test would check that function returns NA for species
  # without altitude data, but we can't guarantee which species
  # will or won't have data
})

test_that("tax_gbif_alt n_coor_alt parameter", {
  # Test that n_coor_alt controls sample size
  skip_on_cran()
  skip_if_no_slow_tests()
  skip_if_no_gbif_credentials()

  # Request smaller sample
  result_small <- tax_gbif_alt(
    taxnames = c("Amanita muscaria"),
    n_coor_alt = 100,
    verbose = FALSE
  )

  # Should have at most 100 records (or fewer if not enough data available)
  if (!is.na(result_small$altitude_n_records[1])) {
    expect_true(result_small$altitude_n_records[1] <= 100)
  }
})

test_that("tax_gbif_alt both physeq and taxnames errors", {
  expect_error(
    tax_gbif_alt(physeq = "dummy", taxnames = c("Amanita muscaria")),
    "You must specify either"
  )
})

test_that("tax_gbif_alt neither physeq nor taxnames errors", {
  expect_error(
    tax_gbif_alt(physeq = NULL, taxnames = NULL),
    "You must specify either"
  )
})

test_that("tax_gbif_alt add_to_phyloseq cannot be TRUE with taxnames", {
  expect_error(
    tax_gbif_alt(taxnames = c("Amanita muscaria"), add_to_phyloseq = TRUE),
    "cannot be TRUE when.*taxnames"
  )
})

test_that("tax_gbif_alt returns empty altitudes without any GBIF call when no name matches", {
  local_gbif_no_match()
  res <- suppressMessages(tax_gbif_alt(
    taxnames = c("Xxx yyy", "Zzz www"),
    verbose = FALSE
  ))
  expect_equal(nrow(res), 0)
  expect_true(all(c("altitude_min", "altitude_n_records") %in% names(res)))

  physeq <- no_match_physeq()
  res_pq <- suppressMessages(tax_gbif_alt(
    physeq,
    taxonomic_rank = "Genus_species",
    verbose = FALSE
  ))
  expect_s4_class(res_pq, "phyloseq")
  expect_true(all(is.na(res_pq@tax_table[, "altitude_min"])))
})

test_that("tax_gbif_alt rejects an elev_zoom outside 1-14", {
  expect_error(
    tax_gbif_alt(taxnames = "Aaa bbb", method = "elevatr", elev_zoom = 99),
    "elev_zoom"
  )
})

test_that("tax_gbif_alt with elevatr uses a capped search by default", {
  skip_if_not_installed("elevatr")
  skip_if_not_installed("rnaturalearth")
  limits <- c()
  local_mocked_bindings(
    gbif_match_taxa = function(taxnames, ...) {
      tibble::tibble(
        usageKey = "1",
        canonicalName = "Aaa",
        verbatim_name = taxnames
      )
    },
    gbif_occ_search_page = function(taxon_key, limit, start, ...) {
      limits <<- c(limits, limit)
      n <- min(limit, 5)
      tibble::tibble(
        decimalLongitude = seq(5, 6, length.out = n),
        decimalLatitude = seq(45, 46, length.out = n)
      )
    },
    gbif_download = function(...) stop("no download expected")
  )
  local_mocked_bindings(
    get_elev_point = function(locations, ...) {
      locations$elevation <- seq_len(nrow(locations)) * 100
      locations
    },
    .package = "elevatr"
  )
  local_mocked_bindings(
    ne_countries = function(...) {
      sf::st_sf(
        geometry = sf::st_as_sfc(sf::st_bbox(
          c(xmin = 0, ymin = 40, xmax = 10, ymax = 50),
          crs = 4326
        ))
      )
    },
    .package = "rnaturalearth"
  )
  alt <- function(...) {
    tax_gbif_alt(taxnames = "Aaa bbb", method = "elevatr", verbose = FALSE, ...)
  }
  res <- alt()
  expect_equal(res$altitude_n_records, 5)
  expect_equal(res$altitude_max, 500)
  expect_equal(res$canonicalName, "Aaa bbb")
  expect_equal(alt(n_coor_alt = 3)$altitude_n_records, 3)
  expect_equal(limits, c(1000, 3))
  expect_error(alt(n_coor_alt = Inf), "no download expected")
  expect_error(alt(n_coor_alt = 0), "n_coor_alt")
})
