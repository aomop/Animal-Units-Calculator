# table_module.R
#
# This module renders the data table that lets users review the cleaned grazing
# records. Isolating the table logic keeps the main server function tidy.

# --- User interface -------------------------------------------------------
#' Data table UI
#'
#' @name tableUI
#' @param id Module namespace identifier.
#' @return A DT output widget.
tableUI <- function(id) {
  ns <- shiny::NS(id)
  DT::DTOutput(ns("tbl"))
}

# --- Server logic ---------------------------------------------------------
#' Data table server logic
#'
#' @name tableServer
#' @param id Module namespace identifier.
#' @param data_inputs Reactive list returned from `dataInputServer()`.
tableServer <- function(id, data_inputs) {
  shiny::moduleServer(id, function(input, output, session) {
    # Builds the data frame to show. When there is nothing to show it returns a
    # one-column "Message" data frame instead, so the table explains why.
    table_data <- shiny::reactive({
      message_df <- function(msg) data.frame(Message = msg)

      file_info <- data_inputs$file()
      if (is.null(file_info)) {
        return(message_df("Upload a spreadsheet to begin."))
      }

      calc_df <- data_inputs$calc_df()
      if (is.null(calc_df) || nrow(calc_df) == 0) {
        # Inform the user that the sheet itself did not produce any rows.
        return(message_df("No records available from the selected sheet."))
      }

      usable_df <- data_inputs$usable_df()
      if (nrow(usable_df) == 0) {
        # Acknowledge when all rows were filtered because of missing values.
        return(message_df("No usable rows (missing values in selected grass % or dry weight columns)."))
      }

      display_df <- usable_df %>%
        dplyr::mutate(
          # Rename columns into friendly labels without changing the raw data.
          `Grass %` = .data$grass_pct,
          `Dry weight (g/ft^2)` = .data$dry_weight
        )

      preferred <- intersect("plot", names(display_df))
      display_cols <- c(preferred, "prairie_unit", "Grass %", "Dry weight (g/ft^2)")
      # Keep only the columns that actually exist, preserving the column order.
      display_cols <- display_cols[display_cols %in% names(display_df)]

      dplyr::select(display_df, dplyr::all_of(display_cols))
    })

    output$tbl <- DT::renderDT({
      df <- table_data()
      if (identical(names(df), "Message")) {
        return(DT::datatable(df, options = list(dom = 't'), rownames = FALSE))
      }
      DT::datatable(df, options = list(pageLength = 10, autoWidth = TRUE), rownames = FALSE)
    })
  })
}
