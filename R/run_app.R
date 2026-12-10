#' Launch the Grazing Calculator app
#'
#' Starts the Shiny app for estimating grazing animal units.
#'
#' @return A [shiny::shinyApp()] object.
#' @export
#' @importFrom magrittr "%>%"
#' @importFrom utils "globalVariables"
#' @importFrom rlang .data

run_app <- function() {
  shiny::shinyApp(app_ui, app_server)
}
