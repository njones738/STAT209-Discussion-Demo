NULL

.required_company_cols <- c(
  "company_id",
  "industry_id",
  "industry_ranking",
  "workplace_culture_score",
  "company_size",
  "number_of_departments",
  "revenue",
  "operating_costs",
  "proportion_remote_work",
  "average_salary",
  "churn_rate",
  "revenue_growth",
  "profit_margin",
  "customer_retention_rate",
  "customer_acquisition_cost"
)

.validate_company_data <- function(data) {

  if (is.null(data)) {
    stop(
      "create_dashboard() requires a `data` argument. Pass a tibble produced by ",
      "simulate_companies() or any data.frame with the required columns.",
      call. = FALSE
    )
  }

  if (!is.data.frame(data)) {
    stop("`data` must be a data.frame or tibble.", call. = FALSE)
  }

  if (nrow(data) < 2L) {
    stop("`data` must contain at least two rows for comparisons.", call. = FALSE)
  }

  missing_cols <- setdiff(.required_company_cols, names(data))

  if (length(missing_cols) > 0L) {
    stop(
      "`data` is missing required column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(TRUE)
}

.percentile_rank <- function(x, value) {
  # Backed by the Rcpp implementation in src/percentile_rank.cpp via the
  # public wrapper percentile_rank() in R/percentile_rank.R. Existing
  # callers pass a scalar value; the Rcpp version handles vectors too.
  if (length(value) == 0L) return(numeric(0))
  out <- percentile_rank(x, value)
  if (length(value) == 1L) out[[1L]] else out
}

.metric_choices <- function() {
  c(
    "Revenue Growth"            = "revenue_growth",
    "Profit Margin"             = "profit_margin",
    "Customer Retention Rate"   = "customer_retention_rate",
    "Customer Acquisition Cost" = "customer_acquisition_cost",
    "Revenue"                   = "revenue",
    "Operating Costs"           = "operating_costs",
    "Average Salary"            = "average_salary",
    "Churn Rate"                = "churn_rate",
    "Proportion Remote Work"    = "proportion_remote_work",
    "Workplace Culture Score"   = "workplace_culture_score",
    "Company Size"              = "company_size"
  )
}

.metric_label <- function(metric) {
  lookup <- c(
    revenue_growth            = "Revenue Growth",
    profit_margin             = "Profit Margin",
    customer_retention_rate   = "Customer Retention Rate",
    customer_acquisition_cost = "Customer Acquisition Cost",
    revenue                   = "Revenue",
    operating_costs           = "Operating Costs",
    average_salary            = "Average Salary",
    churn_rate                = "Churn Rate",
    proportion_remote_work    = "Proportion Remote Work",
    workplace_culture_score   = "Workplace Culture Score",
    company_size              = "Company Size",
    number_of_departments     = "Number of Departments",
    industry_ranking          = "Industry Ranking",
    industry_mean             = "Industry Mean",
    industry_effect           = "Industry Effect",
    industry_rank_score       = "Industry Rank Score"
  )
  out <- unname(lookup[metric])
  ifelse(is.na(out),
         tools::toTitleCase(gsub("_", " ", metric, fixed = TRUE)),
         out)
}

.numeric_metric_choices <- function(data) {
  is_num <- vapply(data, is.numeric, logical(1))
  num_cols <- names(data)[is_num]

  num_cols <- setdiff(num_cols, c("industry_id"))

  kpis <- c("revenue_growth", "profit_margin",
            "customer_retention_rate", "customer_acquisition_cost")
  kpis <- intersect(kpis, num_cols)
  others <- setdiff(num_cols, kpis)
  ordered <- c(kpis, others)

  setNames(ordered, vapply(ordered, .metric_label, character(1)))
}

.format_metric <- function(x, metric) {

  if (length(x) == 0L || is.na(x)) return("-")

  pct_metrics <- c(
    "revenue_growth", "profit_margin", "customer_retention_rate",
    "churn_rate", "proportion_remote_work"
  )

  dollar_metrics <- c(
    "revenue", "operating_costs", "average_salary",
    "customer_acquisition_cost"
  )

  if (metric %in% pct_metrics) {
    scales::percent(x, accuracy = 0.1)
  } else if (metric %in% dollar_metrics) {
    scales::dollar(x, accuracy = 1, big.mark = ",")
  } else if (is.integer(x) || (is.numeric(x) && abs(x - round(x)) < 1e-8)) {
    scales::comma(x, accuracy = 1)
  } else {
    # Plain numeric fallback: comma-separated, never scientific notation.
    scales::comma(x, accuracy = 0.001, big.mark = ",")
  }
}

# Dark-to-light pink palette generator. Returns `n` colors interpolated from
# a dark rose to a light cream-pink so the half-violin / half-boxplot fill
# matches the dashboard's rose/cream theme.
.dark2light_pink <- function(n) {
  if (n <= 0) return(character(0))
  pal_anchors <- c("#7f4f4f", "#b56b6b", "#c08585", "#d8a7a7",
                   "#e8b4b0", "#f5d4d0", "#fbeeec")
  if (n == 1) return(pal_anchors[2])
  grDevices::colorRampPalette(pal_anchors)(n)
}

# Minimal ggplot2 add-on theme used by the half-violin chart. Layers on top
# of `ggplot2::theme_bw()` to make the plot blend with the dashboard's
# transparent rose/cream surface, bolds the industry tick labels and hides
# the redundant fill legend (industries are already on the x-axis).
.dashboard_custom_theme <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
  ggplot2::theme(
    plot.background   = ggplot2::element_rect(fill = "transparent", color = NA),
    panel.background  = ggplot2::element_rect(fill = "transparent", color = NA),
    legend.background = ggplot2::element_rect(fill = "transparent", color = NA),
    legend.key        = ggplot2::element_rect(fill = "transparent", color = NA),
    panel.grid.major  = ggplot2::element_line(color = "#7F4F4F1A"),
    panel.grid.minor  = ggplot2::element_blank(),
    panel.border      = ggplot2::element_rect(color = "#7F4F4F2E", fill = NA),
    axis.text         = ggplot2::element_text(color = "#3a1f1f"),
    axis.text.x       = ggplot2::element_text(face = "bold"),
    axis.title        = ggplot2::element_text(color = "#3a1f1f", face = "bold"),
    plot.title        = ggplot2::element_text(color = "#3a1f1f", face = "bold",
                                              size = 12),
    legend.position   = "none"
  )
}

.percentile_badge <- function(p) {
  if (is.na(p)) return("Unknown")
  if (p >= 0.90) return("Top 10%")
  if (p >= 0.75) return("Top 25%")
  if (p >= 0.50) return("Above Median")
  if (p >= 0.25) return("Below Median")
  return("Bottom 25%")
}

.random_company_name <- function() {
  prefixes <- c(
    "Acme", "Globex", "Initech", "Hooli", "Stark", "Wayne",
    "Umbrella", "Cyberdyne", "Soylent", "Tyrell", "Vandelay",
    "Aperture", "Oscorp", "LexCorp", "Roxxon",
    "Crimson", "Azure", "Quantum", "Nova", "Vertex", "Apex",
    "Solstice", "Polaris", "Helix", "Aether", "Cobalt", "Onyx",
    "Lumen", "Pivot", "Atlas", "Magnolia", "Cascade", "Beacon",
    "Sable", "Veridian", "Halcyon", "Northwind", "Silverbrook",
    "Ironwood", "Riverstone", "Brightwave", "Stormpeak"
  )
  middles <- c(
    "", "", "",
    "Industries", "Solutions", "Systems", "Group", "Holdings",
    "Labs", "Tech", "Logistics", "Dynamics", "Networks",
    "Ventures", "Analytics", "Robotics", "Capital", "Partners"
  )
  suffixes <- c("Inc", "Corp", "Co", "LLC", "Ltd", "PLC")
  parts <- c(sample(prefixes, 1), sample(middles, 1), sample(suffixes, 1))
  parts <- parts[nzchar(parts)]
  paste(parts, collapse = " ")
}
