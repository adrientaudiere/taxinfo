# Test plot_tax_gbif_pq function
# Examples from man page: plot_tax_gbif_pq.Rd

data_fungi_cleanNames <- load_clean_pq()

data_fungi_cleanNames_3sp <- subset_taxa_pq(
  data_fungi_cleanNames,
  grepl(
    "Sistotrema raduloides|Stypella subgelatinosa",
    data_fungi_cleanNames@tax_table[, "currentCanonicalSimple"]
  ),
  taxa_names_from_physeq = TRUE
)

test_that("plot_tax_gbif_pq input validation", {
  # Test with NULL phyloseq object
  expect_error(plot_tax_gbif_pq(NULL))
})


test_that("plot_tax_gbif_pq plotting functionality", {
  skip_if_no_slow_tests()
  p1 <- plot_tax_gbif_pq(
    data_fungi_cleanNames_3sp,
    hexagons = TRUE,
    verbose = TRUE,
    bins = 50,
    n_occur = 10
  )
  expect_equal(length(p1), 2)
  expect_s3_class(p1[[1]], "ggplot")

  p2 <- plot_tax_gbif_pq(
    data_fungi_cleanNames_3sp,
    interactive_plot = TRUE,
    countries = "france",
    bins = 50,
    n_occur = 10
  )
  expect_equal(length(p2), 2)
  expect_s4_class(p2[[1]], "mapview")
})

# Examples from man page: plot_tax_gbif_pq.Rd (lines 62-106)
test_that("plot_tax_gbif_pq with taxnames parameter returns list of ggplots", {
  skip_if_no_slow_tests()
  p <- plot_tax_gbif_pq(
    taxnames = c("Fomes fomentarius", "Xylodon flaviporus")
  )

  expect_type(p, "list")
  expect_true(length(p) >= 1)
})

test_that("plot_tax_gbif_pq with hexagons = TRUE and taxnames", {
  skip_if_no_slow_tests()
  p <- plot_tax_gbif_pq(
    taxnames = c("Fomes fomentarius", "Xylodon flaviporus"),
    hexagons = TRUE,
    verbose = FALSE
  )

  expect_type(p, "list")
})

test_that("plot_tax_gbif_pq with countries filter", {
  skip_if_no_slow_tests()
  p <- plot_tax_gbif_pq(
    taxnames = c("Fomes fomentarius", "Xylodon flaviporus"),
    hexagons = TRUE,
    verbose = FALSE,
    countries = c("france", "spain")
  )

  expect_type(p, "list")
})

test_that("plot_tax_gbif_pq both physeq and taxnames errors", {
  expect_error(
    plot_tax_gbif_pq(physeq = "dummy", taxnames = c("Amanita muscaria")),
    "You must specify either"
  )
})

test_that("plot_tax_gbif_pq neither physeq nor taxnames errors", {
  expect_error(
    plot_tax_gbif_pq(physeq = NULL, taxnames = NULL),
    "You must specify either"
  )
})

test_that("plot_tax_gbif_pq verbose parameter works", {
  skip_if_no_slow_tests()
  expect_no_error(
    plot_tax_gbif_pq(
      taxnames = c("Amanita muscaria"),
      verbose = FALSE,
      n_occur = 10
    )
  )
})

test_that("plot_tax_gbif_pq caps the fetch at n_occur without gbif.range", {
  asked <- NULL
  local_mocked_bindings(
    gbif_match_taxa = function(taxnames, ...) {
      tibble::tibble(
        usageKey = 1,
        canonicalName = "Aaa bbb",
        verbatim_name = "Aaa bbb"
      )
    },
    gbif_occ_search_page = function(taxon_key, limit, ...) {
      asked <<- limit
      tibble::tibble(
        decimalLongitude = seq_len(limit),
        decimalLatitude = 45,
        basisOfRecord = "HUMAN_OBSERVATION",
        acceptedScientificName = "Aaa bbb L."
      )
    }
  )
  expect_message(
    p <- plot_tax_gbif_pq(
      taxnames = c("Aaa bbb", "Ccc ddd"),
      hexagons = TRUE,
      n_occur = 5
    ),
    "hexagon counts describe this sample"
  )
  expect_equal(asked, 5)
  expect_s3_class(p[[1]], "ggplot")
  expect_null(p[[2]])
  expect_warning(
    plot_tax_gbif_pq(taxnames = "Aaa bbb", occ_samp = 10, verbose = FALSE),
    "ignored"
  )
})
