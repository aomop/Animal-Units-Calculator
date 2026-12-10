test_that("parameterServer coerces inputs to numbers", {
  shiny::testServer(parameterServer, {
    session$setInputs(acreage = 120, intake = "9490", limit_factor = "40", calculate = 0)
    res <- session$returned
    expect_identical(res$acreage(), 120)
    expect_identical(res$intake(), 9490)
    expect_identical(res$limit_factor(), 40)
    expect_equal(res$calculate(), 0)

    session$setInputs(calculate = 1)
    expect_equal(res$calculate(), 1)
  })
})

test_that("parameterServer turns a blank acreage into NA", {
  shiny::testServer(parameterServer, {
    session$setInputs(acreage = NA)
    expect_true(is.na(session$returned$acreage()))
  })
})

test_that("parameterUI offers both intake bases and 10-100% limit factors", {
  html <- as.character(parameterUI("p"))
  expect_match(html, 'value="10950"', fixed = TRUE)
  expect_match(html, 'value="9490"', fixed = TRUE)
  expect_match(html, 'id="p-limit_factor"', fixed = TRUE)
  for (pct in seq(10, 100, by = 10)) {
    expect_match(html, paste0(pct, "%"), fixed = TRUE)
  }
})
