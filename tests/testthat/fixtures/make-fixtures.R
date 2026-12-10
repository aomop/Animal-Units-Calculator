# Regenerates sample_vegetation.xlsx, the spreadsheet fixture used by the
# module tests. Run from the repository root:
#
#   Rscript tests/testthat/fixtures/make-fixtures.R
#
# Needs the writexl package. The values are chosen so the expected AUs can be
# worked out by hand (see the comments in test-mod_results.R).

sheets <- list(
  # Grass recorded as percents, one row missing dry weight, one text number.
  percent = data.frame(
    Plot = c("P1", "P2", "P3", "P4"),
    `Prairie Unit` = "North",
    `Grass Percent` = c(50, 100, 0, 80),
    `Dry Weight (g)` = c("10", "20", "30", NA),
    check.names = FALSE
  ),
  # Same samples with grass recorded as proportions (0-1).
  proportion = data.frame(
    Plot = c("P1", "P2", "P3", "P4"),
    `Prairie Unit` = "North",
    `Grass Prop` = c(0.5, 1, 0, 0.8),
    `Dry Weight (g)` = c(10, 20, 30, NA),
    check.names = FALSE
  ),
  # Header row only.
  empty = data.frame(
    Plot = character(0),
    `Grass Percent` = numeric(0),
    `Dry Weight (g)` = numeric(0),
    check.names = FALSE
  )
)

writexl::write_xlsx(sheets, "tests/testthat/fixtures/sample_vegetation.xlsx")
