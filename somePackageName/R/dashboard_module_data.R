# Data-tab module — server side.
#
# Registers the outputs that live on the Data tab:
#   * data_n_chip   — small "X rows" badge in the card header
#   * company_table — DT::datatable view of the simulated dataset
#
# Pin #3 (S6) refactor — see roles/training/04_shiny_modules.md.

#' @noRd
.data_tab_server <- function(id, shared) {
  shiny::moduleServer(id, function(input, output, session) {

    data <- shared$data

    output$data_n_chip <- shiny::renderText(
      sprintf("%s rows", scales::comma(nrow(data)))
    )

    output$company_table <- DT::renderDT({
      num_cols <- names(data)[vapply(data, is.numeric, logical(1))]
      is_int_like <- function(v) {
        is.integer(v) ||
          (is.numeric(v) && all(is.na(v) | abs(v - round(v)) < 1e-8))
      }
      int_cols   <- num_cols[vapply(data[num_cols], is_int_like, logical(1))]
      float_cols <- setdiff(num_cols, int_cols)
      dt <- DT::datatable(data,
        rownames = FALSE, filter = "top",
        options = list(pageLength = 15, scrollX = TRUE, dom = "ftip"),
        class = "compact stripe hover gridlines")
      if (length(int_cols) > 0L) {
        dt <- DT::formatCurrency(dt, columns = int_cols, currency = "",
                                 interval = 3, mark = ",", digits = 0)
      }
      if (length(float_cols) > 0L) {
        dt <- DT::formatRound(dt, columns = float_cols, digits = 4,
                              mark = ",")
      }
      dt
    })

  })
}
