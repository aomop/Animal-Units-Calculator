# Expected AUs for the fixture with 100 acres, 40% limit factor, 10,950 lb/yr:
# 100 * 0.40 * 2400.825 / (10950 * 3) = 2.923
expected_aus <- function(acreage = 100, intake = 10950, limit = 40) {
  calc_aus(acreage, fixture_sum_component, fixture_n_usable, intake, limit)
}

test_that("results wait for an upload, then for Calculate", {
  data <- mock_data_inputs(file = NULL)
  params <- mock_parameter_inputs()
  shiny::testServer(resultsServer, args = list(
    data_inputs = data, parameter_inputs = params, k_const = K_CONST
  ), {
    expect_equal(output$au_value, "Upload a spreadsheet to begin.")
    data$file(fake_upload())
    session$flushReact()
    expect_equal(output$au_value, "Click Calculate to compute AUs.")
    expect_equal(output$unit_summary, "Click Calculate to view unit summary.")
  })
})

test_that("Calculate shows the AUs from the formula", {
  data <- mock_data_inputs(unit_label = "North pasture")
  params <- mock_parameter_inputs()
  shiny::testServer(resultsServer, args = list(
    data_inputs = data, parameter_inputs = params, k_const = K_CONST
  ), {
    press_calculate(params, session)
    expect_equal(output$au_value, "2.923")
    expect_equal(output$au_value, format(round(expected_aus(), 3), big.mark = ","))

    payload <- session$returned$payload()
    expect_equal(payload$total, 4)
    expect_equal(payload$usable, 3)
    expect_equal(payload$sum_component, fixture_sum_component)
    expect_equal(
      output$unit_summary,
      "Unit name: North pasture | total records: 4 | usable for AU calc: 3"
    )
  })
})

test_that("intake and limit factor apply without pressing Calculate again", {
  data <- mock_data_inputs()
  params <- mock_parameter_inputs()
  shiny::testServer(resultsServer, args = list(
    data_inputs = data, parameter_inputs = params, k_const = K_CONST
  ), {
    press_calculate(params, session)
    params$intake(9490)
    params$limit_factor(100)
    session$flushReact()
    expected <- expected_aus(intake = 9490, limit = 100)
    expect_equal(output$au_value, format(round(expected, 3), big.mark = ","))
    expect_equal(output$c_show, "9,490")
    expect_equal(output$limit_show, "100%")
  })
})

test_that("changing acreage or sheet asks for a new calculation", {
  data <- mock_data_inputs()
  params <- mock_parameter_inputs()
  shiny::testServer(resultsServer, args = list(
    data_inputs = data, parameter_inputs = params, k_const = K_CONST
  ), {
    press_calculate(params, session)
    params$acreage(250)
    session$flushReact()
    expect_equal(output$au_value, "Inputs changed. Click Calculate to update results.")

    press_calculate(params, session)
    expect_equal(output$au_value, format(round(expected_aus(acreage = 250), 3), big.mark = ","))

    data$sheet("proportion")
    session$flushReact()
    expect_equal(output$au_value, "Inputs changed. Click Calculate to update results.")
  })
})

test_that("Calculate without acreage does nothing", {
  data <- mock_data_inputs()
  params <- mock_parameter_inputs(acreage = NA)
  shiny::testServer(resultsServer, args = list(
    data_inputs = data, parameter_inputs = params, k_const = K_CONST
  ), {
    press_calculate(params, session)
    expect_null(session$returned$payload())
    expect_equal(output$au_value, "Click Calculate to compute AUs.")
  })
})

test_that("an unknown sheet is reported", {
  data <- mock_data_inputs(sheet = "gone")
  params <- mock_parameter_inputs()
  shiny::testServer(resultsServer, args = list(
    data_inputs = data, parameter_inputs = params, k_const = K_CONST
  ), {
    expect_match(output$au_value, "Selected sheet not found")
  })
})

test_that("formula help shows K, C and L", {
  shiny::testServer(resultsServer, args = list(
    data_inputs = mock_data_inputs(),
    parameter_inputs = mock_parameter_inputs(),
    k_const = K_CONST
  ), {
    expect_equal(output$k_show, "96.033")
    expect_equal(output$c_show, "10,950")
    expect_equal(output$limit_show, "40%")
  })
})

test_that("the clean CSV has a metadata line and one row per sample", {
  data <- mock_data_inputs(unit_label = "North pasture")
  params <- mock_parameter_inputs()
  shiny::testServer(resultsServer, args = list(
    data_inputs = data, parameter_inputs = params, k_const = K_CONST
  ), {
    press_calculate(params, session)
    path <- output$download_clean
    lines <- readLines(path)
    expect_equal(
      lines[1],
      paste(
        "Unit: North pasture", "Acreage: 100", "Usable samples: 3",
        "Limit factor: 40%", "Intake (lbs/AU): 10950",
        "Conversion constant (K): 96.033",
        sep = "|"
      )
    )

    csv <- utils::read.csv(path, skip = 1)
    expect_equal(
      names(csv),
      c("plot", "grass_pct", "dry_weight", "usable_for_au", "au_component", "au_estimate")
    )
    expect_equal(csv$plot, c("P1", "P2", "P3", "P4"))
    expect_equal(csv$usable_for_au, c(TRUE, TRUE, TRUE, FALSE))
    expect_equal(csv$au_component, c(5, 20, 0, NA) * K_CONST, tolerance = 1e-6)
    expect_equal(unique(csv$au_estimate), expected_aus(), tolerance = 1e-6)
  })
})
