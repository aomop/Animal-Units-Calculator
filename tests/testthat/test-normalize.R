test_that("percents are left alone", {
  res <- normalize_grass_pct(c(50, 100, 0, 80))
  expect_equal(res$pct, c(50, 100, 0, 80))
  expect_false(res$converted)
  expect_false(res$clamped)
})

test_that("proportions are converted to percents", {
  res <- normalize_grass_pct(c(0.5, 1, 0, 0.8))
  expect_equal(res$pct, c(50, 100, 0, 80))
  expect_true(res$converted)
  expect_false(res$clamped)
})

test_that("values up to 1.05 still count as proportions", {
  res <- normalize_grass_pct(c(0.2, 1.05))
  expect_true(res$converted)
  expect_equal(res$pct, c(20, 100), tolerance = 1e-8)
  expect_true(res$clamped)
})

test_that("mostly proportions (80% or more at most 1) are converted", {
  res <- normalize_grass_pct(c(0.1, 0.2, 0.3, 0.4, 5))
  expect_true(res$converted)
  expect_equal(res$pct, c(10, 20, 30, 40, 100))
  expect_true(res$clamped)
})

test_that("out-of-range percents are clamped to 0-100", {
  res <- normalize_grass_pct(c(-5, 50, 120))
  expect_equal(res$pct, c(0, 50, 100))
  expect_false(res$converted)
  expect_true(res$clamped)
})

test_that("NA values survive and all-NA input is untouched", {
  expect_equal(normalize_grass_pct(c(NA, 50, 70))$pct, c(NA, 50, 70))
  res <- normalize_grass_pct(c(NA_real_, NA_real_))
  expect_equal(res$pct, c(NA_real_, NA_real_))
  expect_false(res$converted)
  expect_false(res$clamped)
})
