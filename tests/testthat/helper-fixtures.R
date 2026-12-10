# Helpers loaded automatically before the tests run.

# Path to the sample spreadsheet. See fixtures/make-fixtures.R for its contents.
fixture_path <- function(name = "sample_vegetation.xlsx") {
  testthat::test_path("fixtures", name)
}

# Mimics the value of a shiny::fileInput() after an upload.
fake_upload <- function(path = fixture_path()) {
  data.frame(
    name = basename(path),
    size = file.size(path),
    type = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    datapath = path,
    stringsAsFactors = FALSE
  )
}

# Expected AUs for the "percent" and "proportion" fixture sheets.
# Usable samples (P4 has no dry weight): 10 g at 50%, 20 g at 100%, 30 g at 0%.
# Sum of w * g * K = (5 + 20 + 0) * 96.033 = 2400.825
fixture_sum_component <- 25 * 96.033
fixture_n_usable <- 3

# The cleaned data that dataInputServer() produces for the "percent" sheet.
fixture_calc_df <- function() {
  data.frame(
    plot = c("P1", "P2", "P3", "P4"),
    prairie_unit = "North",
    grass_percent = c(50, 100, 0, 80),
    dry_weight_g = c("10", "20", "30", NA),
    grass_pct = c(50, 100, 0, 80),
    dry_weight = c(10, 20, 30, NA),
    stringsAsFactors = FALSE
  )
}

# Stand-ins for the lists returned by dataInputServer() and parameterServer().
# Each value is a shiny::reactiveVal, so a test can change it and check how
# the module under test reacts.
mock_data_inputs <- function(calc_df = fixture_calc_df(),
                             file = fake_upload(),
                             sheet = "percent",
                             sheets = c("percent", "proportion", "empty"),
                             unit_label = "") {
  vals <- list(
    file = shiny::reactiveVal(file),
    sheet = shiny::reactiveVal(sheet),
    sheets = shiny::reactiveVal(sheets),
    unit_label = shiny::reactiveVal(unit_label),
    grass_col = shiny::reactiveVal("grass_percent"),
    dry_col = shiny::reactiveVal("dry_weight_g"),
    calc_df = shiny::reactiveVal(calc_df)
  )
  vals$usable_df <- shiny::reactive({
    df <- vals$calc_df()
    df[!is.na(df$grass_pct) & !is.na(df$dry_weight), , drop = FALSE]
  })
  vals
}

mock_parameter_inputs <- function(acreage = 100, intake = 10950, limit_factor = 40) {
  list(
    acreage = shiny::reactiveVal(acreage),
    intake = shiny::reactiveVal(intake),
    limit_factor = shiny::reactiveVal(limit_factor),
    calculate = shiny::reactiveVal(NULL)
  )
}

# Simulates a press of the Calculate button.
press_calculate <- function(params, session) {
  current <- shiny::isolate(params$calculate())
  params$calculate(if (is.null(current)) 1 else current + 1)
  session$flushReact()
}
