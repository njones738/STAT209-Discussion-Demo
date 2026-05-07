#' Run the time-tracking benchmark
#'
#' Sweeps `n_companies` across a user-supplied grid and measures three
#' operations:
#' \itemize{
#'   \item `simulate` - `simulate_companies()` synthesizing the population.
#'   \item `init_dash` - `create_dashboard(data, launch = FALSE)` assembling
#'     the Shiny app.
#'   \item `load_example` - sample a row + generate a random company name
#'     (the server-side cost of the dashboard's "Load example" button; no
#'     live Shiny session is required).
#' }
#'
#' Each cell in the (size x mode x op) grid runs `iter` measurement
#' iterations preceded by one warm-up call, with `gc()` between calls.
#' Wall-clock elapsed time is captured by the highest-resolution timer
#' available (`microbenchmark::get_nanotime` >> `bench::hires_time` >>
#' `Sys.time`) so sub-millisecond operations are measured cleanly.
#'
#' Migrated from the historical `inst/examples/benchmark_simulate_dashboard.R`
#' so nothing executes at package-load time and the call is one line.
#'
#' @param sizes Numeric vector of `n_companies` values to sweep. Default
#'   `c(500, 5000, 50000, 500000, 1000000)`. Sizes below 2 skip `init_dash`
#'   and `load_example` (the dashboard validator requires
#'   `nrow(data) >= 2`); the simulator timing for that size is still
#'   recorded.
#' @param iter Iterations per (size x mode x op) cell. Either `NULL`
#'   (use adaptive defaults: `20, 10, 5, 3, 2` for the default `sizes`,
#'   `5` for any size outside the default grid), a single integer
#'   (recycled across all sizes), or a numeric vector with
#'   `length(iter) == length(sizes)`.
#' @param max_fallback_n Numeric. Skip R-fallback runs for sizes above
#'   this threshold. Default `500000`. Below this both modes run; above
#'   it only `rcpp` runs. R fallback can be ~10-30x slower at 1M rows.
#' @param output_dir Character. Where the timing CSV is written. Default
#'   `tempdir()`.
#' @param skip_plot Logical. If `TRUE`, do not render the comparison
#'   plot. Default `FALSE`.
#' @return Invisibly returns the full per-cell results data.frame. Side
#'   effects: prints a summary table, writes a timestamped CSV, and (if
#'   `ggplot2` is installed and `skip_plot = FALSE`) prints a faceted
#'   plot.
#' @examples
#' \dontrun{
#'   # Default sweep
#'   run_benchmark()
#'
#'   # Quick exploratory pass
#'   run_benchmark(sizes = c(500, 5000, 50000), iter = 5)
#'
#'   # Fine-grained sweep with one iteration count for all sizes
#'   run_benchmark(sizes = seq(100, 50000, 1000), iter = 5)
#' }
#' @export
run_benchmark <- function(sizes          = c(500, 5000, 50000, 500000, 1000000),
                          iter           = NULL,
                          max_fallback_n = 500000,
                          output_dir     = tempdir(),
                          skip_plot      = FALSE) {

  # ---- 1. Argument validation + adaptive iteration counts ---------------
  sizes <- as.numeric(sizes)
  sizes <- sizes[is.finite(sizes) & sizes >= 0]
  if (length(sizes) == 0L) {
    stop("`sizes` must be a numeric vector of non-negative values.",
         call. = FALSE)
  }

  iter_resolved <- if (is.null(iter)) {
    default_iter <- c("500" = 20L, "5000" = 10L, "50000" = 5L,
                      "500000" = 3L, "1000000" = 2L)
    out <- default_iter[as.character(sizes)]
    out[is.na(out)] <- 5L
    unname(out)
  } else if (length(iter) == 1L) {
    rep(as.integer(iter), length(sizes))
  } else if (length(iter) == length(sizes)) {
    as.integer(iter)
  } else {
    stop(sprintf(
      "`iter` must be NULL, a single integer, or have length(sizes) = %d.",
      length(sizes)), call. = FALSE)
  }
  stopifnot(length(iter_resolved) == length(sizes))

  # ---- 2. Capture environment metadata ----------------------------------
  bench_env <- list(
    R_version    = R.version.string,
    platform     = R.version$platform,
    os           = Sys.info()[["sysname"]],
    os_release   = Sys.info()[["release"]],
    machine      = Sys.info()[["machine"]],
    n_cores      = parallel::detectCores(logical = TRUE),
    pkg_version  = tryCatch(as.character(utils::packageVersion("somePackageName")),
                            error = function(e) "unknown"),
    rcpp_version = tryCatch(as.character(utils::packageVersion("Rcpp")),
                            error = function(e) "not installed"),
    timestamp    = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  )

  cat("\n== somePackageName benchmark ==\n")
  for (k in names(bench_env)) {
    cat(sprintf("  %-13s %s\n", paste0(k, ":"), bench_env[[k]]))
  }

  # ---- 3. Detect compiled symbols + pick a hi-res timer -----------------
  cpp_present <- tryCatch({
    getNativeSymbolInfo("_somePackageName_percentile_rank_cpp",
                        PACKAGE = "somePackageName")
    TRUE
  }, error = function(e) FALSE)

  hires_now <- if (requireNamespace("microbenchmark", quietly = TRUE)) {
    function() microbenchmark::get_nanotime() / 1e9
  } else if (requireNamespace("bench", quietly = TRUE)) {
    function() as.numeric(bench::hires_time())
  } else {
    function() as.numeric(Sys.time())
  }
  timer_source <- if (requireNamespace("microbenchmark", quietly = TRUE)) {
    "microbenchmark::get_nanotime (nanosecond resolution)"
  } else if (requireNamespace("bench", quietly = TRUE)) {
    "bench::hires_time (sub-microsecond)"
  } else {
    "Sys.time (platform-dependent; coarse on Windows)"
  }

  cat(sprintf("\n  rcpp helpers loaded: %s\n",
              if (cpp_present) "YES (will run both modes)"
              else             "NO  (will run R-fallback only)"))
  cat(sprintf("  wall-clock timer:    %s\n", timer_source))

  # ---- 4. Helpers -------------------------------------------------------
  use_rcpp_for_mode <- function(mode) {
    if (identical(mode, "rcpp")) {
      if (!cpp_present) {
        stop("Cannot select 'rcpp' mode: compiled helpers are not loaded.",
             call. = FALSE)
      }
      return(TRUE)
    }
    if (identical(mode, "r-fallback")) return(FALSE)
    stop("Unknown mode: ", mode, call. = FALSE)
  }

  time_one <- function(fn) {
    invisible(gc(verbose = FALSE, full = TRUE))
    mem_before <- sum(gc(verbose = FALSE)[, 2])  # "used Mb" column
    pt0 <- proc.time()
    t0  <- hires_now()
    res <- fn()
    t1  <- hires_now()
    pt1 <- proc.time()
    mem_after <- sum(gc(verbose = FALSE)[, 2])
    list(
      elapsed_s    = t1 - t0,
      user_s       = unname(pt1["user.self"] - pt0["user.self"]),
      sys_s        = unname(pt1["sys.self"]  - pt0["sys.self"]),
      mem_delta_mb = mem_after - mem_before,
      result       = res
    )
  }

  bench_call <- function(label, fn, n_iter) {
    invisible(time_one(fn))   # warm-up

    elapsed <- numeric(n_iter)
    user_s  <- numeric(n_iter)
    sys_s   <- numeric(n_iter)
    mem_mb  <- numeric(n_iter)
    for (i in seq_len(n_iter)) {
      one <- time_one(fn)
      elapsed[i] <- one$elapsed_s
      user_s[i]  <- one$user_s
      sys_s[i]   <- one$sys_s
      mem_mb[i]  <- one$mem_delta_mb
    }
    data.frame(
      label        = label,
      n_iter       = n_iter,
      median_s     = stats::median(elapsed),
      min_s        = min(elapsed),
      mean_s       = mean(elapsed),
      max_s        = max(elapsed),
      sd_s         = if (n_iter >= 2) stats::sd(elapsed) else NA_real_,
      cpu_user_s   = stats::median(user_s),
      cpu_sys_s    = stats::median(sys_s),
      mem_delta_mb = stats::median(mem_mb),
      stringsAsFactors = FALSE
    )
  }

  print_row <- function(row, mode, n) {
    cat(sprintf(
      "  [%-10s n=%-7d %-13s] median=%7.4fs  min=%7.4fs  max=%7.4fs  cpu_u=%6.3fs  mem=%+7.1f MB  (n_iter=%d)\n",
      mode, n, row$label,
      row$median_s, row$min_s, row$max_s,
      row$cpu_user_s, row$mem_delta_mb, row$n_iter))
  }

  sim_args <- list(
    n_industries   = 5L,
    industry_means = c(0.5, 0.2, -0.1, -0.3, -0.5),
    industry_cov   = as.numeric(diag(5)),
    seed           = 1L
  )

  # ---- 5. Main benchmark grid ------------------------------------------
  modes_to_run <- if (cpp_present) c("rcpp", "r-fallback") else "r-fallback"
  results <- list()

  for (mode in modes_to_run) {
    use_rcpp_flag <- use_rcpp_for_mode(mode)
    cat(sprintf("\n--- mode: %s (use_rcpp = %s) ---\n", mode, use_rcpp_flag))

    for (i in seq_along(sizes)) {
      n    <- sizes[i]
      n_it <- iter_resolved[i]

      if (identical(mode, "r-fallback") && n > max_fallback_n) {
        cat(sprintf("  [skip n=%d in r-fallback - exceeds max_fallback_n=%g]\n",
                    n, max_fallback_n))
        next
      }

      sim_call <- function() {
        do.call(simulate_companies,
                c(list(n_companies = n, use_rcpp = use_rcpp_flag), sim_args))
      }
      r_sim <- bench_call("simulate", sim_call, n_iter = n_it)
      print_row(r_sim, mode, n)

      if (n >= 2) {
        companies <- sim_call()

        init_call <- function() {
          create_dashboard(companies, launch = FALSE, use_rcpp = use_rcpp_flag)
        }
        r_init <- bench_call("init_dash", init_call, n_iter = n_it)
        print_row(r_init, mode, n)

        ns <- asNamespace("somePackageName")
        rcn_fn <- get(".random_company_name", envir = ns)
        load_call <- function() {
          row <- companies[sample.int(nrow(companies), 1L), , drop = FALSE]
          nm  <- rcn_fn()
          list(row = row, name = nm)
        }
        r_load <- bench_call("load_example", load_call, n_iter = n_it)
        print_row(r_load, mode, n)

        tagged <- rbind(r_sim, r_init, r_load)
        rm(companies)
      } else {
        cat(sprintf("  [skip init_dash + load_example for n=%g; need n >= 2]\n", n))
        tagged <- r_sim
      }

      tagged$mode <- mode
      tagged$n_companies <- n
      results[[length(results) + 1L]] <- tagged

      invisible(gc(verbose = FALSE, full = TRUE))
    }
  }

  results_df <- do.call(rbind, results)
  results_df <- results_df[, c("mode", "n_companies", "label",
                               "n_iter", "median_s", "min_s", "mean_s",
                               "max_s", "sd_s", "cpu_user_s", "cpu_sys_s",
                               "mem_delta_mb"), drop = FALSE]

  # ---- 6. Save + print summary -----------------------------------------
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  csv_path <- file.path(
    output_dir,
    sprintf("somePackageName_benchmark_%s.csv",
            format(Sys.time(), "%Y%m%d_%H%M%S"))
  )
  utils::write.csv(results_df, csv_path, row.names = FALSE)

  cat("\n== Summary (median seconds, lower is better) ==\n")
  sm <- stats::reshape(
    results_df[, c("n_companies", "mode", "label", "median_s")],
    idvar     = c("n_companies", "label"),
    timevar   = "mode",
    direction = "wide"
  )
  names(sm) <- sub("median_s\\.", "", names(sm))
  sm <- sm[order(sm$label, sm$n_companies), , drop = FALSE]
  if (all(c("rcpp", "r-fallback") %in% names(sm))) {
    sm$speedup_x <- round(sm$`r-fallback` / sm$rcpp, 2)
  }
  print(sm, row.names = FALSE)

  cat(sprintf("\nFull results saved to: %s\n", csv_path))

  # ---- 7. Optional plot ------------------------------------------------
  if (!skip_plot && requireNamespace("ggplot2", quietly = TRUE)) {
    # Facet order (left -> right): Simulate Companies, Initialize Dashboard, Load Example
    op_levels <- c("simulate", "init_dash", "load_example")
    op_labels <- c(simulate     = "Simulate Companies",
                   init_dash    = "Initialize Dashboard",
                   load_example = "Load Example")
    mode_levels <- c("rcpp", "r-fallback")
    mode_labels <- c(rcpp         = "Rcpp (compiled C++)",
                     `r-fallback` = "R fallback (pure R)")
    mode_colors <- c("Rcpp (compiled C++)" = "#d83a3a",
                     "R fallback (pure R)" = "#6a4c93")

    plot_df <- results_df
    plot_df$operation <- factor(plot_df$label,
                                levels = op_levels,
                                labels = op_labels[op_levels])
    plot_df$mode_pretty <- factor(plot_df$mode,
                                  levels = mode_levels,
                                  labels = mode_labels[mode_levels])

    # Human-readable elapsed-time labels (us / ms / s)
    fmt_secs <- function(s) {
      vapply(s, function(x) {
        if (is.na(x))  return("")
        if (x >= 1)    return(sprintf("%.2g s",  x))
        if (x >= 1e-3) return(sprintf("%.0f ms", x * 1e3))
        return(sprintf("%.0f µs", x * 1e6))
      }, character(1))
    }

    # Human-readable company-count labels (500, 5K, 50K, 500K, 1M)
    fmt_n <- function(x) {
      vapply(x, function(v) {
        if (is.na(v))   return("")
        if (v >= 1e6)   return(sprintf("%gM", v / 1e6))
        if (v >= 1e3)   return(sprintf("%gK", v / 1e3))
        return(format(v, big.mark = ",", scientific = FALSE))
      }, character(1))
    }

    p <- ggplot2::ggplot(plot_df,
           ggplot2::aes(x = .data$n_companies, y = .data$median_s,
                        color = .data$mode_pretty,
                        group = .data$mode_pretty)) +
      ggplot2::geom_line(linewidth = 1.2) +
      ggplot2::geom_point(size = 4) +
      ggplot2::scale_color_manual(values = mode_colors, drop = FALSE) +
      ggplot2::scale_x_log10(labels = fmt_n) +
      ggplot2::scale_y_log10(labels = fmt_secs) +
      ggplot2::facet_wrap(~ operation, nrow = 1, scales = "free_y") +
      ggplot2::labs(
        title    = "somePackageName benchmark — elapsed time vs. company count",
        subtitle = sprintf("R %s on %s • both axes log₁₀ • lower is better",
                           R.version$major, bench_env$platform),
        x        = "Number of companies (log scale)",
        y        = "Median elapsed time (log scale)",
        color    = "Mode"
      ) +
      ggplot2::theme_bw(base_size = 16) +
      ggplot2::theme(
        legend.position  = "bottom",
        legend.title     = ggplot2::element_text(size = 15, face = "bold"),
        legend.text      = ggplot2::element_text(size = 14),
        legend.key.width = grid::unit(1.4, "cm"),
        panel.grid.minor = ggplot2::element_blank(),
        panel.spacing.x  = grid::unit(1.2, "lines"),
        strip.background = ggplot2::element_rect(fill = "#f5d4d0", color = NA),
        strip.text       = ggplot2::element_text(face = "bold", size = 16),
        plot.title       = ggplot2::element_text(face = "bold", size = 20,
                                                 margin = ggplot2::margin(b = 4)),
        plot.subtitle    = ggplot2::element_text(size = 13, color = "grey30",
                                                 margin = ggplot2::margin(b = 10)),
        axis.title.x     = ggplot2::element_text(size = 15, face = "bold",
                                                 margin = ggplot2::margin(t = 8)),
        axis.title.y     = ggplot2::element_text(size = 15, face = "bold",
                                                 margin = ggplot2::margin(r = 8)),
        axis.text        = ggplot2::element_text(size = 13)
      )
    print(p)
  } else if (!skip_plot) {
    with(results_df, {
      plot(n_companies, median_s, log = "xy", type = "n",
           xlab = "n_companies (log)", ylab = "elapsed seconds (log)",
           main = "somePackageName benchmark")
      cols <- ifelse(mode == "rcpp", "tomato", "steelblue")
      pchs <- as.integer(factor(label))
      points(n_companies, median_s, col = cols, pch = pchs)
      legend("topleft",
             legend = c("rcpp", "r-fallback"),
             col = c("tomato", "steelblue"), pch = 19, bty = "n")
    })
  }

  invisible(results_df)
}
