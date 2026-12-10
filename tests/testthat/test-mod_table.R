# DT sends rows to the browser separately, so these tests check table_data(),
# the data frame the module renders, and only the headers in output$tbl.

test_that("the table prompts for an upload", {
  data <- mock_data_inputs(file = NULL)
  shiny::testServer(tableServer, args = list(data_inputs = data), {
    expect_equal(table_data(), data.frame(Message = "Upload a spreadsheet to begin."))
    expect_match(output$tbl, "Message", fixed = TRUE)
  })
})

test_that("the table shows usable rows with friendly headers", {
  data <- mock_data_inputs()
  shiny::testServer(tableServer, args = list(data_inputs = data), {
    df <- table_data()
    expect_equal(names(df), c("plot", "prairie_unit", "Grass %", "Dry weight (g/ft^2)"))
    expect_equal(df$plot, c("P1", "P2", "P3")) # P4 has no dry weight
    expect_equal(df$`Grass %`, c(50, 100, 0))
    expect_match(output$tbl, "Dry weight (g/ft^2)", fixed = TRUE)
  })
})

test_that("the table explains when the sheet has no rows", {
  data <- mock_data_inputs(calc_df = fixture_calc_df()[0, ])
  shiny::testServer(tableServer, args = list(data_inputs = data), {
    expect_match(table_data()$Message, "No records available")
  })
})

test_that("the table explains when no rows are usable", {
  df <- fixture_calc_df()
  df$dry_weight <- NA_real_
  data <- mock_data_inputs(calc_df = df)
  shiny::testServer(tableServer, args = list(data_inputs = data), {
    expect_match(table_data()$Message, "No usable rows")
  })
})
