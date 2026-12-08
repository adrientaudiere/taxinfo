# tax_photos_pq(gallery = TRUE, add_to_phyloseq = TRUE) prints its gallery:
# outside RStudio, htmltools::html_print() opens it in the web browser. No
# viewer during tests (setup files are not sourced by load_all()).
withr::local_options(
  viewer = function(url, ...) invisible(NULL),
  .local_envir = testthat::teardown_env()
)
