#' Simulate a synthetic population of companies
#'
#' Generates a tibble of synthetic companies via a 3-stage hierarchical model:
#' (1) industry-level latent effects drawn from a multivariate normal, (2)
#' company-level variables sampled around `mu * exp(sum_j effect_j * z_j)`
#' with user-tunable elasticities, and (3) deterministic derived KPIs
#' clamped to sensible ranges. Reproducible under `seed=`.
#'
#' @param n_companies Integer. Number of companies to simulate. Default `1000`.
#' @param n_industries Integer. Number of industries.
#' @param industry_means Numeric vector of length `n_industries`. Mean of the
#'   latent industry effect drawn from `MASS::mvrnorm()`.
#' @param industry_cov Numeric vector of length `n_industries^2`. Reshaped
#'   internally via [random_correlation_matrix()] into a valid `k x k`
#'   correlation matrix used as `Sigma` for the industry layer.
#' @param industry_probs Optional numeric vector of length `n_industries`
#'   giving the assignment probability for each industry. `NULL` (default)
#'   means uniform.
#' @param n,d,r,opc,rw_prop,avg_sal,cr Scalar tuning parameters: average
#'   company headcount, departments, revenue, operating costs, remote-work
#'   share, salary, and churn rate respectively.
#' @param company_size_sd,rw_prop_sd,churn_width Standard-deviation /
#'   half-width parameters for the company-level distributions.
#' @param revenue_dispersion,operating_cost_dispersion,avg_salary_dispersion
#'   Negative-binomial dispersion (size) parameters.
#' @param effects Named list of per-effect elasticities applied to the
#'   `mu * exp(sum_j effect_j * z_j)` formula at each company-level
#'   variable. See the package `README.md` for the full mapping.
#' @param seed Optional integer. When supplied, calls `set.seed(seed)` once
#'   near the top so output is bit-identical across repeated calls.
#' @param use_rcpp Logical. If `TRUE`, the simulator's hot inner loop
#'   (`make_company_ids()`) uses the compiled Rcpp implementation for a
#'   ~10x speedup at large `n_companies`. If `FALSE` (default), the
#'   pure-R reference is used. Setting `TRUE` when the package was not
#'   built with a C++ toolchain emits a warning and silently falls back
#'   to the R reference so the call still completes.
#'
#' @return A `tibble` with one row per company and the columns
#'   `company_id`, `industry_id`, `industry_ranking`,
#'   `workplace_culture_score`, `company_size`, `number_of_departments`,
#'   `revenue`, `operating_costs`, `proportion_remote_work`,
#'   `average_salary`, `churn_rate`, `revenue_growth`, `profit_margin`,
#'   `customer_retention_rate`, `customer_acquisition_cost`, plus the
#'   helper columns `industry_mean`, `industry_effect`,
#'   `industry_rank_score`.
#'
#' @examples
#' set.seed(1)
#' k <- 3
#' companies <- simulate_companies(
#'   n_companies    = 100,
#'   n_industries   = k,
#'   industry_means = rep(0, k),
#'   industry_cov   = as.numeric(diag(k)),
#'   seed           = 1
#' )
#' head(companies)
#'
#' @export
simulate_companies <- function(
  n_companies = 1000,

  n_industries,
  industry_means,
  industry_cov,
  industry_probs = NULL,

  use_rcpp = FALSE,

  n = 500,          # average company size
  d = 8,            # average number of departments
  r = 1e7,          # average revenue
  opc = 7e6,        # average operating costs
  rw_prop = 0.35,   # average proportion of remote work
  avg_sal = 85000,  # average salary
  cr = 0.18,        # average churn rate

  company_size_sd = 150,
  rw_prop_sd = 0.15,
  churn_width = 0.08,
  revenue_dispersion = 25,
  operating_cost_dispersion = 25,
  avg_salary_dispersion = 40,

  effects = list(
    size_industry = 0.20,
    size_rank = 0.30,

    culture_industry = 0.45,
    culture_rank = 0.35,
    culture_size = 0.15,

    departments_size = 0.65,
    departments_industry = 0.15,

    remote_industry = 0.10,
    remote_culture = 0.06,
    remote_size = -0.04,

    salary_industry = 0.20,
    salary_rank = 0.15,
    salary_size = 0.08,
    salary_culture = 0.05,

    revenue_industry = 0.35,
    revenue_rank = 0.25,
    revenue_size = 0.45,
    revenue_culture = 0.08,
    revenue_remote = 0.05,

    cost_revenue = 0.60,
    cost_salary = 0.20,
    cost_size = 0.15,
    cost_remote = -0.05,

    churn_culture = -0.05,
    churn_salary = -0.03,
    churn_remote = -0.02,
    churn_industry = 0.03,

    growth_industry = 0.05,
    growth_rank = 0.04,
    growth_culture = 0.03,
    growth_remote = 0.02,
    growth_churn = -0.08,

    cac_industry = 0.25,
    cac_rank = -0.10,
    cac_churn = 0.50,
    cac_retention = -0.30,
    cac_size = 0.10
  ),

  seed = NULL
) {

  # Scope the Rcpp / R-fallback dispatch to this single call.
  # See R/zzz.R - .set_use_rcpp() handles graceful fallback when use_rcpp
  # is TRUE but the compiled helpers aren't loaded.
  .restore_cpp_opt <- .set_use_rcpp(use_rcpp)
  on.exit(.restore_cpp_opt(), add = TRUE)

  if (!requireNamespace("MASS", quietly = TRUE)) {
    stop("Package 'MASS' is required.")
  }

  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("Package 'dplyr' is required.")
  }

  if (!requireNamespace("tibble", quietly = TRUE)) {
    stop("Package 'tibble' is required.")
  }

  if (!is.null(seed)) {
    set.seed(seed)
  }

  clamp <- function(x, lower, upper) {
    pmin(pmax(x, lower), upper)
  }

  scale01 <- function(x) {
    if (length(unique(x)) == 1) {
      return(rep(0.5, length(x)))
    }
    (x - min(x)) / (max(x) - min(x))
  }

  rnbinom_float <- function(mu, size, jitter_sd = 0.03) {
    out <- stats::rnbinom(
      n = length(mu),
      mu = pmax(mu, 1),
      size = size
    )

    out <- out * exp(stats::rnorm(length(mu), mean = 0, sd = jitter_sd))

    as.numeric(out)
  }

  # The previous inline `make_company_ids()` helper is gone - the call
  # site below resolves to the package's exported make_company_ids() via
  # lexical scoping. That wrapper dispatches Rcpp -> R-fallback as needed
  # (see R/make_company_ids.R and R/zzz.R).

  if (length(industry_means) != n_industries) {
    stop("industry_means must be a vector of length n_industries.")
  }

  if (!is.numeric(industry_cov) || !is.null(dim(industry_cov))) {
    stop("industry_cov must be a numeric vector of length n_industries^2 ",
         "(it is now a vector, not a matrix).")
  }

  if (length(industry_cov) != n_industries * n_industries) {
    stop("industry_cov must have length n_industries^2 = ",
         n_industries * n_industries, ".")
  }

  if (is.null(industry_probs)) {
    industry_probs <- rep(1 / n_industries, n_industries)
  }

  if (length(industry_probs) != n_industries) {
    stop("industry_probs must be NULL or a vector of length n_industries.")
  }

  industry_probs <- industry_probs / sum(industry_probs)

  industry_sigma <- random_correlation_matrix(n_industries, industry_cov)

  industry_effect <- as.numeric(
    MASS::mvrnorm(
      n = 1,
      mu = industry_means,
      Sigma = industry_sigma
    )
  )

  industry_ranking <- rank(-industry_effect, ties.method = "first")

  industry_tbl <- tibble::tibble(
    industry_id = seq_len(n_industries),
    industry_mean = industry_means,
    industry_effect = industry_effect,
    industry_ranking = as.integer(industry_ranking)
  ) |>
    dplyr::mutate(
      industry_rank_score = ifelse(
        n_industries == 1,
        0,
        (n_industries - industry_ranking) / (n_industries - 1)
      ),
      industry_effect_z = as.numeric(scale(industry_effect))
    )

  industry_tbl$industry_effect_z[is.na(industry_tbl$industry_effect_z)] <- 0

  company_tbl <- tibble::tibble(
    company_id = make_company_ids(n_companies),
    industry_id = sample(
      seq_len(n_industries),
      size = n_companies,
      replace = TRUE,
      prob = industry_probs
    )
  ) |>
    dplyr::left_join(
      industry_tbl,
      by = "industry_id"
    )

  size_mu <- n * exp(
    effects$size_industry * company_tbl$industry_effect_z +
      effects$size_rank * company_tbl$industry_rank_score
  )

  company_size <- round(
    stats::rnorm(
      n = n_companies,
      mean = size_mu,
      sd = company_size_sd
    )
  )

  company_size <- as.integer(pmax(company_size, 1))
  company_size_z <- as.numeric(scale(log1p(company_size)))
  company_size_z[is.na(company_size_z)] <- 0

  culture_latent <- 4 +
    effects$culture_industry * company_tbl$industry_effect_z +
    effects$culture_rank * company_tbl$industry_rank_score +
    effects$culture_size * company_size_z +
    stats::rnorm(n_companies, 0, 1)

  workplace_culture_score <- as.integer(
    clamp(round(culture_latent), 1, 7)
  )

  culture_z <- as.numeric(scale(workplace_culture_score))
  culture_z[is.na(culture_z)] <- 0

  department_lambda <- d * exp(
    effects$departments_size * company_size_z +
      effects$departments_industry * company_tbl$industry_effect_z
  )

  number_of_departments <- as.integer(
    pmax(
      stats::rpois(n_companies, lambda = department_lambda),
      1
    )
  )

  remote_mu <- rw_prop +
    effects$remote_industry * company_tbl$industry_effect_z +
    effects$remote_culture * culture_z +
    effects$remote_size * company_size_z

  proportion_remote_work <- clamp(
    stats::rnorm(
      n = n_companies,
      mean = remote_mu,
      sd = rw_prop_sd
    ),
    0,
    1
  )

  remote_z <- as.numeric(scale(proportion_remote_work))
  remote_z[is.na(remote_z)] <- 0

  salary_mu <- avg_sal * exp(
    effects$salary_industry * company_tbl$industry_effect_z +
      effects$salary_rank * company_tbl$industry_rank_score +
      effects$salary_size * company_size_z +
      effects$salary_culture * culture_z
  )

  average_salary <- rnbinom_float(
    mu = salary_mu,
    size = avg_salary_dispersion
  )

  salary_z <- as.numeric(scale(log1p(average_salary)))
  salary_z[is.na(salary_z)] <- 0

  revenue_mu <- r * exp(
    effects$revenue_industry * company_tbl$industry_effect_z +
      effects$revenue_rank * company_tbl$industry_rank_score +
      effects$revenue_size * company_size_z +
      effects$revenue_culture * culture_z +
      effects$revenue_remote * remote_z
  )

  revenue <- rnbinom_float(
    mu = revenue_mu,
    size = revenue_dispersion
  )

  revenue_z <- as.numeric(scale(log1p(revenue)))
  revenue_z[is.na(revenue_z)] <- 0

  operating_cost_mu <- opc * exp(
    effects$cost_revenue * revenue_z +
      effects$cost_salary * salary_z +
      effects$cost_size * company_size_z +
      effects$cost_remote * remote_z
  )

  operating_costs <- rnbinom_float(
    mu = operating_cost_mu,
    size = operating_cost_dispersion
  )

  churn_center <- cr +
    effects$churn_culture * culture_z +
    effects$churn_salary * salary_z +
    effects$churn_remote * remote_z +
    effects$churn_industry * company_tbl$industry_effect_z

  churn_lower <- clamp(churn_center - churn_width, 0, 1)
  churn_upper <- clamp(churn_center + churn_width, 0, 1)

  churn_rate <- stats::runif(
    n = n_companies,
    min = churn_lower,
    max = churn_upper
  )

  profit_margin <- clamp(
    (revenue - operating_costs) / revenue,
    -1,
    1
  )

  customer_retention_rate <- clamp(
    1 - churn_rate,
    0,
    1
  )

  revenue_growth <- stats::rnorm(
    n = n_companies,
    mean =
      0.04 +
      effects$growth_industry * company_tbl$industry_effect_z +
      effects$growth_rank * company_tbl$industry_rank_score +
      effects$growth_culture * culture_z +
      effects$growth_remote * remote_z +
      effects$growth_churn * churn_rate,
    sd = 0.08
  )

  customer_acquisition_cost <- rnbinom_float(
    mu = 250 * exp(
      effects$cac_industry * company_tbl$industry_effect_z +
        effects$cac_rank * company_tbl$industry_rank_score +
        effects$cac_churn * churn_rate +
        effects$cac_retention * customer_retention_rate +
        effects$cac_size * company_size_z
    ),
    size = 30
  )

  company_tbl |>
    dplyr::mutate(
      company_size = company_size,
      number_of_departments = number_of_departments,
      workplace_culture_score = workplace_culture_score,
      revenue = revenue,
      operating_costs = operating_costs,
      proportion_remote_work = proportion_remote_work,
      average_salary = average_salary,
      churn_rate = churn_rate,

      revenue_growth = revenue_growth,
      profit_margin = profit_margin,
      customer_retention_rate = customer_retention_rate,
      customer_acquisition_cost = customer_acquisition_cost
    ) |>
    dplyr::select(
      company_id,
      industry_id,
      industry_ranking,
      workplace_culture_score,
      company_size,
      number_of_departments,
      revenue,
      operating_costs,
      proportion_remote_work,
      average_salary,
      churn_rate,
      revenue_growth,
      profit_margin,
      customer_retention_rate,
      customer_acquisition_cost,
      industry_mean,
      industry_effect,
      industry_rank_score
    )
}
