#' Launch the company-health Shiny dashboard
#'
#' Validates a simulated-company tibble and assembles a `bslib`-themed Shiny
#' app with three tabs (Overview, Industry view, Data). When `launch = TRUE`
#' the app is started via [shiny::runApp()]; otherwise the assembled
#' `shinyApp` object is returned for the caller to deploy.
#'
#' @param data A `data.frame` or `tibble` produced by [simulate_companies()]
#'   (or any frame containing the required columns). Must have at least
#'   two rows and the columns documented in [simulate_companies()].
#' @param app_title Character scalar. Window title and top-left brand label.
#'   Defaults to `"Company Health Dashboard"`.
#' @param launch Logical. If `TRUE` (default), the dashboard is launched via
#'   [shiny::runApp()]. If `FALSE`, the assembled `shinyApp` object is
#'   returned so callers can deploy it themselves.
#' @param use_rcpp Logical. If `TRUE`, the running dashboard uses the
#'   compiled Rcpp helpers (notably [percentile_rank()] inside the
#'   percentile-summary table) for the duration of each Shiny session.
#'   If `FALSE` (default), the pure-R reference is used. The setting is
#'   scoped to the session and restored on session end. Passing `TRUE`
#'   when the package was not built with a C++ toolchain emits a warning
#'   and silently falls back to the R reference.
#' @param ... Additional arguments forwarded to [shiny::runApp()] when
#'   `launch = TRUE` (e.g., `port`, `host`, `launch.browser`).
#'
#' @return When `launch = TRUE` the dashboard is launched and control does
#'   not return to the caller until the app is closed. When `launch = FALSE`,
#'   a `shinyApp` object suitable for `shiny::runApp()` or
#'   `shinyapps.io`-style deployment.
#'
#' @examples
#' \dontrun{
#'   k <- 3
#'   d <- simulate_companies(
#'     n_companies    = 200,
#'     n_industries   = k,
#'     industry_means = rep(0, k),
#'     industry_cov   = as.numeric(diag(k)),
#'     seed           = 1
#'   )
#'   create_dashboard(d, launch = FALSE)
#' }
#'
#' @export
create_dashboard <- function(data,
                             app_title = "Company Health Dashboard",
                             launch    = TRUE,
                             use_rcpp  = FALSE,
                             ...) {

  needed <- c("shiny", "bslib", "bsicons", "plotly", "DT",
              "scales", "tibble", "htmltools")
  missing_pkgs <- needed[!vapply(needed, requireNamespace,
                                 logical(1), quietly = TRUE)]

  if (length(missing_pkgs) > 0L) {
    stop(
      "The following package(s) are required by create_dashboard() but not installed: ",
      paste(missing_pkgs, collapse = ", "), ". ",
      "Install them with install.packages(c(",
      paste(sprintf('\"%s\"', missing_pkgs), collapse = ", "),
      ")).",
      call. = FALSE
    )
  }

  .validate_company_data(data)

  ui     <- .dashboard_ui(data, app_title = app_title)
  # The server closure remembers the requested Rcpp/R-fallback mode and
  # applies it for the duration of each Shiny session (restored on session
  # end). See .dashboard_server() for the session-tied scoping.
  server <- .dashboard_server(data, use_rcpp_default = use_rcpp)

  app <- shiny::shinyApp(ui = ui, server = server)

  if (isTRUE(launch)) {
    shiny::runApp(app, ...)
  } else {
    app
  }
}
