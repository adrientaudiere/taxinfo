test_that("idest_colors rejects a number of colors below 1", {
  withr::local_options(lifecycle_verbosity = "quiet")
  expect_error(idest_colors(n = 0), "at least 1")
  expect_length(idest_colors(n = 2), 2)
})

test_that("scale_fill_idest_c is a fill scale", {
  withr::local_options(lifecycle_verbosity = "quiet")
  expect_identical(scale_fill_idest_c()$aesthetics, "fill")
})

test_that("theme_idest reads a single letter for both axis titles", {
  withr::local_options(lifecycle_verbosity = "quiet")
  expect_identical(theme_idest(axis_title_just = "r")$axis.title.y$hjust, 1)
})
