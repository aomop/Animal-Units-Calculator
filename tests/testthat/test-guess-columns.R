test_that("guess_column tries patterns in order", {
  nm <- c("a", "grass_total", "grass_pct")
  expect_equal(guess_column(nm, c("pct", "grass")), "grass_pct")
  expect_equal(guess_column(nm, c("grass", "pct")), "grass_total")
})

test_that("guess_column skips excluded names and falls back to the first", {
  expect_equal(guess_column(c("grass", "b"), "grass", exclude = "grass"), "b")
  expect_equal(guess_column(c("x", "y"), "nomatch"), "x")
  expect_null(guess_column(character(0), "grass"))
  expect_null(guess_column("only", "only", exclude = "only"))
})

test_that("common grass and dry weight headers are recognised", {
  cases <- list(
    list(nm = c("plot", "prairie_unit", "grass_percent", "dry_weight_g"),
         grass = "grass_percent", dry = "dry_weight_g"),
    list(nm = c("plot", "pct_grass", "dry_wt"),
         grass = "pct_grass", dry = "dry_wt"),
    list(nm = c("plot", "grasses", "weight_dry"),
         grass = "grasses", dry = "weight_dry"),
    list(nm = c("plot", "grass", "grams"),
         grass = "grass", dry = "grams"),
    list(nm = c("plot", "grass_prop", "g_sq_ft"),
         grass = "grass_prop", dry = "g_sq_ft"),
    # The historic misspelling in the field sheets.
    list(nm = c("plot", "grass", "dry_wegith"),
         grass = "grass", dry = "dry_wegith")
  )
  for (case in cases) {
    g <- guess_au_columns(case$nm)
    expect_equal(g$grass, case$grass, info = paste(case$nm, collapse = ","))
    expect_equal(g$dry, case$dry, info = paste(case$nm, collapse = ","))
  }
})

test_that("a specific grass percent column beats a bare grass column", {
  g <- guess_au_columns(c("grass", "grass_percent", "dry_weight"))
  expect_equal(g$grass, "grass_percent")
})

test_that("prairie_unit is never picked", {
  g <- guess_au_columns(c("prairie_unit", "foo", "bar"))
  expect_equal(g$grass, "foo")
  expect_equal(g$dry, "bar")
})

test_that("grass and dry guesses differ when possible", {
  g <- guess_au_columns(c("grass_dry_weight", "other"))
  expect_false(identical(g$grass, g$dry))
})

test_that("degenerate inputs do not error", {
  expect_equal(guess_au_columns(character(0)), list(grass = NULL, dry = NULL))
  g <- guess_au_columns("prairie_unit")
  expect_equal(g$grass, "prairie_unit")
  expect_equal(g$dry, "prairie_unit")
})
