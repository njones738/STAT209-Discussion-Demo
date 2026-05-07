# somePackageName

`somePackageName` is a small, self-contained R package that pairs a **synthetic-company data simulator** with an **interactive Shiny dashboard**. It is intended as a teaching / demo tool: you simulate a population of companies with a tunable hierarchical model, then explore where any one (real or hypothetical) company sits relative to that population.

The entire package lives inside the `somePackageName/` folder. There is no companion script, demo folder, or external resource outside this directory — the canonical example workflow is now an exported function, `run_demo()`.

## What is in the package

Nine exported functions:

- `simulate_companies()` — generate a tibble of synthetic companies with industry-level latent effects and configurable elasticities.
- `create_dashboard()` — assemble and (optionally) launch a `bslib`-themed Shiny app against any simulated dataset.
- `run_demo()` — one-liner that simulates 5,000 companies under the canonical seed and launches the dashboard. Replaces the historical `inst/examples/Demo_script.R`.
- `run_benchmark()` — sweep `n_companies` across a grid and time the simulator + dashboard-init paths in both Rcpp and R-fallback modes.
- `percentile_rank()` — fast Rcpp-backed percentile rank (one population, one or many query values), with an R-reference fallback.
- `bulk_percentile_rank()` — bulk variant: one query per population.
- `make_company_ids()` — fast Rcpp-backed random fixed-length numeric ID generator (R-reference fallback included). Honours `set.seed()`.
- `random_correlation_matrix()` — reshape a flat numeric vector into a valid `k x k` correlation matrix; used internally by `simulate_companies()`.
- `some_function()` — small `"Hello World"` smoke-test helper.

Internal helpers (`.dashboard_ui`, `.dashboard_server`, `.dashboard_bs_theme`, `.dashboard_css`, `.validate_company_data`, `.metric_label`, `.format_metric`, `.percentile_rank`, `.dark2light_pink`, `.dashboard_custom_theme`, `.cpp_available`, `.set_use_rcpp`, …) live in `R/dashboard_*.R` and `R/zzz.R` and are package-private.

## Installation

The package is not on CRAN. From the parent directory of `somePackageName/`, run either:

```r
# devtools
devtools::install("somePackageName")

# or remotes
remotes::install_local("somePackageName")
```

If you have a working C++ toolchain (Rtools on Windows, Xcode Command Line Tools on macOS, `build-essential` on Linux), `install()` will compile the Rcpp helpers automatically and the fast path is wired up. **Without a toolchain** the package still installs and runs — every Rcpp-backed function ships an R-reference fallback that is selected transparently. See *Rcpp fast path vs. R fallback* below.

### Dependencies

- Required: `MASS`, `dplyr`, `tibble`, `Rcpp`.
- Dashboard (`Suggests`): `shiny`, `bslib`, `bsicons`, `plotly`, `DT`, `scales`, `htmltools`. The half-violin and small-multiples views additionally need `ggplot2` and `gghalves`.
- Optional, for `run_benchmark()` timing resolution: `microbenchmark` or `bench`. Falls back to `Sys.time()` if neither is installed.

```r
install.packages(c(
  "MASS", "dplyr", "tibble", "Rcpp",
  "shiny", "bslib", "bsicons", "plotly", "DT", "scales", "htmltools",
  "ggplot2", "gghalves",
  "microbenchmark"   # optional but recommended for run_benchmark()
))
```

Each function checks for its dependencies at call time and raises an informative error listing whichever ones are missing.

## Quick start

```r
library(somePackageName)

# One-liner: simulates 5,000 companies and launches the dashboard
run_demo()

# For deployment (returns the assembled shinyApp without launching),
# optionally with the compiled fast path:
app <- run_demo(launch = FALSE, use_rcpp = TRUE)
```

Equivalent hand-rolled call (same canonical seed):

```r
library(somePackageName)

set.seed(59910214)
n_industries   <- 5
industry_means <- rnorm(n_industries, mean = 0, sd = 1)
industry_cov   <- rnorm(n_industries^2, mean = 0, sd = 1)

companies <- simulate_companies(
  n_companies    = 5000,
  n_industries   = n_industries,
  industry_means = industry_means,
  industry_cov   = industry_cov,
  seed           = 59910214
)

create_dashboard(companies)
```

## Rcpp fast path vs. R fallback

Two helpers ship in compiled and pure-R flavours:

- ID generation in `simulate_companies()` (`make_company_ids()`).
- Percentile-rank computation in the dashboard's percentile summary (`percentile_rank()` / `bulk_percentile_rank()`).

Both `use_rcpp` arguments default to `FALSE` so the package "just works" on machines without a C++ toolchain. To opt in:

```r
run_demo(use_rcpp = TRUE)
simulate_companies(..., use_rcpp = TRUE)
create_dashboard(d, use_rcpp = TRUE)
```

The setting is **scope-restored**: per call for `simulate_companies()` (via `on.exit`), per Shiny session for `create_dashboard()` (via `session$onSessionEnded`).

To check which path is live in your session:

```r
getOption("somePackageName.cpp_available")
# TRUE  -> compiled fast path is loaded
# FALSE -> R fallback in use
```

When you load the package without compiled symbols available, you'll see a startup message saying so. To flip it to `TRUE`, build with the toolchain on the path:

```r
setwd("path/to/somePackageName")
Rcpp::compileAttributes()
devtools::document()
devtools::install()
# RESTART R, then library(somePackageName) again
```

You can also force one mode for testing without rebuilding:

```r
options(somePackageName.cpp_available = TRUE)   # require compiled (errors if symbols are not loaded)
options(somePackageName.cpp_available = FALSE)  # force R fallback even when compiled is available
```

If `use_rcpp = TRUE` is requested but the compiled helpers aren't loaded, the wrapper emits a warning and silently degrades to the R fallback — the call still completes.

## Benchmarking

`run_benchmark()` sweeps `n_companies` across a user-supplied grid and times three operations per cell: `simulate` (the simulator itself), `init_dash` (`create_dashboard(launch = FALSE)`), and `load_example` (server-side cost of the dashboard's "Load example" button). Each cell runs in both `rcpp` and `r-fallback` modes when the compiled symbols are loaded; otherwise only `r-fallback`.

```r
# Default sweep: 500 / 5,000 / 50,000 / 500,000 / 1,000,000 companies
run_benchmark()

# Quick exploratory pass
run_benchmark(sizes = c(500, 5000, 50000), iter = 5)

# Custom output directory + skip the comparison plot
run_benchmark(sizes = c(500, 5000), iter = 10,
              output_dir = "bench_out", skip_plot = TRUE)
```

Returns the per-cell timing `data.frame` invisibly, prints a wide summary with `speedup_x = r-fallback / rcpp`, writes a timestamped CSV to `output_dir`, and (when `ggplot2` is installed) prints a faceted plot. The wall-clock timer is the highest-resolution one available (`microbenchmark::get_nanotime` → `bench::hires_time` → `Sys.time`).

## How the simulator works

`simulate_companies()` builds a hierarchical model in three stages:

1. **Industry layer.** A latent industry effect is drawn from
   `MASS::mvrnorm(mu = industry_means, Sigma = random_correlation_matrix(n_industries, industry_cov))`.
   Industries are then ranked by that effect; both the raw effect (`industry_effect`, standardised to `industry_effect_z`) and a normalised rank score (`industry_rank_score`) are propagated downstream.
2. **Company layer.** Each company is assigned to an industry (with optional non-uniform `industry_probs`) and given a stochastic size, culture score, department count, salary, remote-work share, revenue, operating costs, churn rate and customer-acquisition cost. Each variable is generated as `mu * exp(sum_j effect_j * z_j)` with user-tunable elasticities in the `effects` list, then sampled from a distribution appropriate to its scale (negative binomial for counts and dollars, normal for sizes and growth, uniform for churn).
3. **Derived KPIs.** `profit_margin` and `customer_retention_rate` are computed deterministically from the sampled values and clamped to sensible ranges; `revenue_growth` is drawn around a mean that depends on industry effect, rank, culture, remote-work share and churn.

The output is a tibble with one row per company and the columns `company_id`, `industry_id`, `industry_ranking`, `workplace_culture_score`, `company_size`, `number_of_departments`, `revenue`, `operating_costs`, `proportion_remote_work`, `average_salary`, `churn_rate`, `revenue_growth`, `profit_margin`, `customer_retention_rate`, `customer_acquisition_cost`, plus the helper columns `industry_mean`, `industry_effect`, `industry_rank_score`.

In addition to `n_companies`, `n_industries`, `industry_means` and `industry_cov`, the simulator exposes the following short-named scalar tuning parameters: `n` (average company size), `d` (average department count), `r` (average revenue), `opc` (average operating costs), `rw_prop` (average remote-work share), `avg_sal` (average salary) and `cr` (average churn rate). Standard deviations and dispersion knobs (e.g. `company_size_sd`, `revenue_dispersion`) and the per-effect elasticities in `effects` are tuneable too — see `?simulate_companies` for the full list.

## What the dashboard does

`create_dashboard(data)` validates that `data` contains the required columns and at least two rows, then assembles a `bslib::page_sidebar()` Shiny app with three tabs:

- **Overview.** Editable company-name header, a profile card summarising every input, a distribution plot of any chosen metric with the user's company overlaid as a star, and a percentile summary table colour-coded by quartile. The top-right plot card supports nine views: histogram, box, density, frequency polygon, scatter, ECDF, lollipop (you vs. typical vs. mean), strip, and quartile dot.
- **Industry view.** Box plot of any metric across industries plus a configurable two-metric view that can be rendered as a coloured-by-industry scatter, bubble (size = headcount), hexbin, or 2D-density contour.
- **Data.** A `DT::datatable` view of the underlying simulated dataset.

The bottom-left card on **Overview** shows an industry breakdown that can be rendered as a Bar (industry means), Box-by-industry, Violin-by-industry, Half-violin / box (built with `ggplot2` + `gghalves`), Scatter, Strip-by-industry, Dot-by-industry (mean + IQR whiskers), Lollipop-by-industry (industry means as stems), or Small multiples (one histogram per industry).

The sidebar exposes demographic, financial, customer and KPI inputs. All sidebar accordion sections are **collapsed by default** so the controls feel uncluttered. The "Load example" (samples a real row from `data` and gives it a randomly generated company name) and "Reset" buttons live in the **top tab strip, to the right of the Data tab**, not in the sidebar. The app/company name is rendered in the **top-left of the page in bold**. Industry rank for the user's company is **OLS-predicted** from the four headline KPIs whenever any of them is filled in.

Other small UX details: data tables (DT, profile, percentile) carry soft, subtle gridlines; numeric axes and DT cells use thousand-separated formatting and **never** fall back to scientific notation; industry tick labels and legend titles are bolded.

`create_dashboard()` returns the assembled `shinyApp` object when `launch = FALSE` so callers can deploy it themselves; with `launch = TRUE` (the default) it forwards `...` to `shiny::runApp()`.

## Reproducibility

Both `simulate_companies()` and `random_correlation_matrix()` accept a `seed` argument. Passing the same `seed` twice with the same inputs reproduces the same companies bit-for-bit. The Rcpp `make_company_ids()` uses R's RNG via `GetRNGstate()` / `PutRNGstate()`, so `set.seed()` controls its output identically to the R fallback.

## License

See `DESCRIPTION` for license information. The package is provided as-is for course work in STAT 209.
