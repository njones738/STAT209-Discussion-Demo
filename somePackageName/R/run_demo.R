#' Run the package demo
#'
#' Reproduces the canonical example from the package README: simulates a
#' population of 5,000 companies with the documented seed, then launches
#' the Shiny dashboard against it.
#'
#' Equivalent to the historical `inst/examples/Demo_script.R` (which has
#' been migrated into this exported function so the call is one line and
#' nothing executes at package-load time).
#'
#' @param launch Logical. If `TRUE` (default), `create_dashboard()` is
#'   called with `launch = TRUE` and the dashboard opens in the user's
#'   browser. If `FALSE`, the assembled `shinyApp` object is returned so
#'   the caller can deploy it elsewhere.
#' @param use_rcpp Logical. Forwarded to both `simulate_companies()` and
#'   `create_dashboard()`. Default `FALSE` (pure-R fallback). Set `TRUE`
#'   to use the compiled Rcpp helpers when the package was built with a
#'   C++ toolchain.
#' @return When `launch = TRUE`, no return value (the dashboard runs
#'   until the user closes it). When `launch = FALSE`, a `shinyApp`
#'   object.
#' @examples
#' \dontrun{
#'   run_demo()                                       # launches the dashboard
#'   app <- run_demo(launch = FALSE, use_rcpp = TRUE) # for deployment
#' }
#' @export
run_demo <- function(launch = TRUE, use_rcpp = FALSE) {
  set.seed(59910214)

  n_industries   <- 5
  industry_means <- stats::rnorm(n_industries, mean = 0, sd = 1)
  industry_cov   <- stats::rnorm(n_industries ^ 2, mean = 0, sd = 1)

  companies <- simulate_companies(
    n_companies    = 5000,
    n_industries   = n_industries,
    industry_means = industry_means,
    industry_cov   = industry_cov,
    n              = 5000,      # average company headcount
    d              = 8,         # average number of departments
    r              = 1000000,   # average revenue
    opc            = 700000,    # average operating costs
    rw_prop        = 0.35,      # average proportion of remote work
    avg_sal        = 85000,     # average salary
    cr             = 0.18,      # average churn rate
    seed           = 59910214,
    use_rcpp       = use_rcpp
  )

  create_dashboard(companies, launch = launch, use_rcpp = use_rcpp)
}
