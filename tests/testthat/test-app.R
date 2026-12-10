test_that("app_ui builds and wires up every module", {
  html <- as.character(app_ui())
  expect_match(html, "Pteoptaye Grazing Calculator", fixed = TRUE)
  for (id in c("data-file", "params-acreage", "params-limit_factor",
               "params-calculate", "results-au_value", "table-tbl")) {
    expect_match(html, paste0('id="', id, '"'), fixed = TRUE, info = id)
  }
})

test_that("app_server starts and calculates end to end", {
  shiny::testServer(app_server, {
    session$setInputs(
      `data-file` = fake_upload(),
      `data-sheet` = "percent",
      `data-grass_col` = "grass_percent",
      `data-dry_col` = "dry_weight_g",
      `params-acreage` = 100,
      `params-intake` = "10950",
      `params-limit_factor` = "40"
    )
    session$setInputs(`params-calculate` = 1)
    expect_equal(output$`results-au_value`, "2.923")
  })
})

test_that("run_app returns a Shiny app object", {
  expect_s3_class(run_app(), "shiny.appobj")
})
