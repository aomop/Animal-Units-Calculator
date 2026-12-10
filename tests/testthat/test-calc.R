test_that("K_CONST converts g/ft^2 to lb/acre", {
  expect_equal(K_CONST, 43560 / 453.592, tolerance = 1e-4)
})

test_that("numify parses numbers stored as text", {
  expect_equal(numify(c(1L, 2L)), c(1, 2))
  expect_equal(numify(c("10", "1,250", "3.5")), c(10, 1250, 3.5))
  expect_equal(numify(c("abc", NA, "")), c(NA_real_, NA_real_, NA_real_))
  expect_equal(numify(factor(c("7", "8"))), c(7, 8))
})

test_that("au_components multiplies w * g * K with g as a proportion", {
  expect_equal(au_components(10, 50, k_const = 2), 10 * 0.5 * 2)
  expect_equal(
    au_components(c(10, 20, 30), c(50, 100, 0)),
    c(5, 20, 0) * K_CONST
  )
})

test_that("au_components gives NA when either value is missing", {
  expect_equal(
    au_components(c(10, NA, 30), c(50, 100, NA)),
    c(5 * K_CONST, NA, NA)
  )
})

test_that("calc_aus follows AUs = A * L * sum / (C * n)", {
  # 100 acres, 40% limit, sum 2400.825, 3 samples, 10,950 lb/yr
  expect_equal(
    calc_aus(100, 2400.825, 3, 10950, 40),
    100 * 0.40 * 2400.825 / (10950 * 3)
  )
  expect_equal(round(calc_aus(100, 2400.825, 3, 10950, 40), 3), 2.923)
})

test_that("calc_aus scales linearly with acreage and limit factor", {
  base <- calc_aus(10, 1000, 4, 9490, 40)
  expect_equal(calc_aus(20, 1000, 4, 9490, 40), 2 * base)
  expect_equal(calc_aus(10, 1000, 4, 9490, 80), 2 * base)
  expect_equal(calc_aus(10, 1000, 4, 9490, 100), base * 100 / 40)
})

test_that("the lower intake basis supports more AUs", {
  expect_gt(calc_aus(10, 1000, 4, 9490, 40), calc_aus(10, 1000, 4, 10950, 40))
})

test_that("calc_aus returns NA without usable samples", {
  expect_true(is.na(calc_aus(10, 0, 0, 10950, 40)))
  expect_true(is.na(calc_aus(10, 0, NA, 10950, 40)))
})
