test_that("dataInputServer lists sheets after an upload", {
  shiny::testServer(dataInputServer, {
    expect_equal(sheet_choices(), character(0))
    session$setInputs(file = fake_upload())
    expect_equal(sheet_choices(), c("percent", "proportion", "empty"))
    expect_equal(session$returned$sheets(), c("percent", "proportion", "empty"))
  })
})

test_that("dataInputServer reads the chosen sheet with clean names", {
  shiny::testServer(dataInputServer, {
    session$setInputs(file = fake_upload(), sheet = "percent")
    expect_equal(
      names(dat()),
      c("plot", "prairie_unit", "grass_percent", "dry_weight_g")
    )
    expect_equal(nrow(dat()), 4)
  })
})

test_that("calc_df builds numeric grass_pct and dry_weight columns", {
  shiny::testServer(dataInputServer, {
    session$setInputs(
      file = fake_upload(), sheet = "percent",
      grass_col = "grass_percent", dry_col = "dry_weight_g"
    )
    df <- calc_df()
    expect_type(df$dry_weight, "double")       # stored as text in the sheet
    expect_equal(df$dry_weight, c(10, 20, 30, NA))
    expect_equal(df$grass_pct, c(50, 100, 0, 80))

    usable <- usable_df()
    expect_equal(nrow(usable), 3)
    expect_equal(usable$plot, c("P1", "P2", "P3"))
  })
})

test_that("calc_df converts proportions to percents", {
  shiny::testServer(dataInputServer, {
    session$setInputs(
      file = fake_upload(), sheet = "proportion",
      grass_col = "grass_prop", dry_col = "dry_weight_g"
    )
    expect_equal(calc_df()$grass_pct, c(50, 100, 0, 80))
  })
})

test_that("an empty sheet fails validation", {
  shiny::testServer(dataInputServer, {
    session$setInputs(file = fake_upload(), sheet = "empty")
    expect_error(dat(), "no rows", class = "shiny.silent.error")
  })
})

test_that("an unknown sheet fails validation", {
  shiny::testServer(dataInputServer, {
    session$setInputs(file = fake_upload(), sheet = "nope")
    expect_error(dat(), "not found", class = "shiny.silent.error")
  })
})

test_that("a missing column selection fails validation", {
  shiny::testServer(dataInputServer, {
    session$setInputs(
      file = fake_upload(), sheet = "percent",
      grass_col = "not_a_column", dry_col = "dry_weight_g"
    )
    expect_error(calc_df(), "grass column missing", class = "shiny.silent.error")
  })
})

test_that("a file that is not a spreadsheet gives no sheets", {
  bad <- withr::local_tempfile(fileext = ".xlsx")
  writeLines("not a spreadsheet", bad)
  shiny::testServer(dataInputServer, {
    session$setInputs(file = fake_upload(bad))
    expect_equal(sheet_choices(), character(0))
  })
})
