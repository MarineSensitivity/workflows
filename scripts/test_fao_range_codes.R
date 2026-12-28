# test of fao_range_codes() in libs/ranges.R: Rscript scripts/test_fao_range_codes.R
suppressMessages(library(testthat))
source(here::here("libs/ranges.R"))

test_that("every pair of FAO codes gives its IUCN codes; only DISPORDER 1 is at sea", {
  r <- fao_range_codes(c(1, 1, 2, 2), c(1, 2, 1, 2))
  expect_identical(r$at_sea,   c(TRUE, TRUE, FALSE, FALSE))
  expect_identical(r$presence, c(1L, 6L, 1L, 6L))
  expect_identical(r$origin,   rep(1L, 4)); expect_identical(r$seasonal, rep(1L, 4))
})
test_that("an unknown or missing code stops", {
  expect_error(fao_range_codes(3, 1), "DISPORDER"); expect_error(fao_range_codes(1, 0), "presence")
  expect_error(fao_range_codes(NA, 1), "DISPORDER"); expect_error(fao_range_codes(1, NA), "presence")
})
cat("fao_range_codes: ok\n")
