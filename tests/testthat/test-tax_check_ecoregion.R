test_that("tax_check_ecoregion input validation", {
  expect_error(tax_check_ecoregion(
    taxnames = "X",
    longitudes = c(1, 2),
    latitudes = 1
  ))
  expect_error(tax_check_ecoregion(
    longitudes = 1,
    latitudes = 1
  ))
  expect_error(tax_check_ecoregion(
    taxnames = "X",
    physeq = data_fungi_mini,
    longitudes = 1,
    latitudes = 1
  ))
  expect_error(tax_check_ecoregion(
    taxnames = "X",
    longitudes = 200,
    latitudes = 1
  ))
  expect_error(tax_check_ecoregion(
    taxnames = "X",
    longitudes = 1,
    latitudes = 100
  ))
})

test_that("tax_check_ecoregion returns expected structure", {
  skip_on_cran()
  vcr::use_cassette("check_ecoregion_structure", {
    res <- tax_check_ecoregion(
      taxnames = "Xylobolus subpileatus",
      longitudes = c(2.3522, 4.2),
      latitudes = c(48.8566, 33),
      n_occur = 20,
      sampling = "first",
      time_to_sleep = 0,
      verbose = FALSE
    )
  })
  expect_type(res, "list")
  expect_named(
    res,
    c("taxon_ecoregions", "points_ecoregion", "is_in_ecoregion", "ecoregion")
  )
  expect_true(is.matrix(res$is_in_ecoregion))
  expect_equal(dim(res$is_in_ecoregion), c(1, 2))
  expect_equal(rownames(res$is_in_ecoregion), "Xylobolus subpileatus")
  expect_equal(colnames(res$is_in_ecoregion), c("point_1", "point_2"))
  expect_true(is.logical(res$is_in_ecoregion))
  expect_s3_class(res$taxon_ecoregions, "tbl_df")
  expect_s3_class(res$points_ecoregion, "tbl_df")
})

fake_ecoregions <- function() {
  sf::st_sf(
    ECO_NAME = c("Square", "Triangle"),
    WWF_MHTNAM = c("biome 1", "biome 2"),
    WWF_REALM2 = c("realm 1", "realm 2"),
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(
        c(0, 0),
        c(10, 0),
        c(10, 10),
        c(0, 10),
        c(0, 0)
      ))),
      sf::st_polygon(list(rbind(c(20, 20), c(30, 20), c(20, 30), c(20, 20)))),
      crs = 4326
    )
  )
}

local_fake_gbif_points <- function(env = parent.frame()) {
  local_mocked_bindings(
    load_ecoregions = function(...) fake_ecoregions(),
    gbif_match_taxa = function(taxnames, ...) {
      tibble::tibble(
        usageKey = seq_along(taxnames),
        canonicalName = taxnames,
        verbatim_name = taxnames
      )
    },
    gbif_occ_search_page = function(taxon_key, limit, start, ..., geometry) {
      in_square <- grepl("^POLYGON \\(\\(0 0", geometry)
      if (taxon_key == 1 && in_square) {
        return(tibble::tibble(decimalLongitude = 5, decimalLatitude = 5))
      }
      if (taxon_key == 2 && !in_square) {
        return(tibble::tibble(
          decimalLongitude = rep(29, limit),
          decimalLatitude = rep(29, limit)
        ))
      }
      tibble::tibble()
    },
    .env = env
  )
}

test_that("tax_check_ecoregion queries the ecoregions of the points", {
  local_fake_gbif_points()
  expect_warning(
    res <- tax_check_ecoregion(
      taxnames = c("Aaa bbb", "Ccc ddd"),
      longitudes = c(5, 22, 50),
      latitudes = c(5, 22, 50),
      n_occur = 4,
      time_to_sleep = 0,
      verbose = FALSE
    ),
    "not certain"
  )
  expect_equal(res$points_ecoregion$ECO_NAME, c("Square", "Triangle", NA))
  expect_equal(
    unname(res$is_in_ecoregion["Aaa bbb", ]),
    c(TRUE, FALSE, FALSE)
  )
  expect_false(any(res$is_in_ecoregion["Ccc ddd", ]))
  expect_equal(
    res$taxon_ecoregions$n_occur[res$taxon_ecoregions$taxon_name == "Ccc ddd"],
    0L
  )
})

test_that("tax_check_ecoregion rejects saturation with point sampling and invalid countries", {
  expect_error(
    tax_check_ecoregion(
      taxnames = "Aaa bbb",
      longitudes = 5,
      latitudes = 5,
      saturation = TRUE
    ),
    "sampling"
  )
  expect_error(
    tax_check_ecoregion(
      taxnames = "Aaa bbb",
      longitudes = 5,
      latitudes = 5,
      country = "France"
    ),
    "ISO"
  )
})
