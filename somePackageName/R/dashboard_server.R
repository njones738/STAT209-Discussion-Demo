.dashboard_server <- function(data, use_rcpp_default = FALSE) {

  # Disable R's scientific notation entirely (penalty so high it never wins).
  options(scipen = 999)

  data$industry_id <- as.factor(data$industry_id)
  industries_avail <- levels(data$industry_id)
  numeric_choices_full <- .numeric_metric_choices(data)

  # ---- Tier-2 perf: precompute strings + per-metric stats cache --------
  data_industry_chr <- as.character(data$industry_id)

  # Per-metric stats memoised lazily on first request.
  .metric_stats_cache <- new.env(hash = TRUE, parent = emptyenv())
  get_metric_stats <- function(m) {
    if (!exists(m, envir = .metric_stats_cache, inherits = FALSE)) {
      vec <- data[[m]]
      spl <- split(vec, data$industry_id)
      ind_means <- vapply(spl, function(v) mean(v, na.rm = TRUE), numeric(1))
      ind_q1 <- vapply(spl, function(v)
        stats::quantile(v, 0.25, na.rm = TRUE, names = FALSE), numeric(1))
      ind_q3 <- vapply(spl, function(v)
        stats::quantile(v, 0.75, na.rm = TRUE, names = FALSE), numeric(1))
      overall <- mean(vec, na.rm = TRUE)
      assign(m, list(
        split     = spl,
        ind_means = ind_means,
        ind_q1    = ind_q1,
        ind_q3    = ind_q3,
        overall   = overall
      ), envir = .metric_stats_cache)
    }
    get(m, envir = .metric_stats_cache, inherits = FALSE)
  }

  rank_predictors <- c("revenue_growth", "profit_margin",
                       "customer_retention_rate", "customer_acquisition_cost")
  rank_min <- suppressWarnings(min(data$industry_ranking, na.rm = TRUE))
  rank_max <- suppressWarnings(max(data$industry_ranking, na.rm = TRUE))
  rank_median <- suppressWarnings(as.integer(stats::median(data$industry_ranking, na.rm = TRUE)))
  predictor_means <- vapply(rank_predictors, function(col) {
    suppressWarnings(mean(data[[col]], na.rm = TRUE))
  }, numeric(1))
  names(predictor_means) <- rank_predictors

  rank_model <- tryCatch(
    stats::lm(stats::as.formula(paste(
      "industry_ranking ~",
      paste(rank_predictors, collapse = " + ")
    )), data = data, na.action = stats::na.exclude),
    error = function(e) NULL
  )

  predict_rank <- function(values) {
    if (is.null(rank_model)) return(rank_median)
    nd <- as.data.frame(as.list(values), stringsAsFactors = FALSE)
    p <- tryCatch(stats::predict(rank_model, newdata = nd), error = function(e) NA_real_)
    if (length(p) == 0L || !is.finite(p)) return(rank_median)
    as.integer(round(max(rank_min, min(rank_max, p))))
  }

  # Default per-industry color palette. Stable identity per industry so
  # that color overrides set in the dbl-click popup substitute cleanly.
  industry_shades <- function(n) {
    if (n <= 0) return(character(0))
    if (n == 1) return("rgba(206, 143, 139, 0.85)")
    vapply(seq_len(n), function(i) {
      t <- (i - 1) / (n - 1)
      r <- round(232 + (181 - 232) * t)
      g <- round(180 + (107 - 180) * t)
      b <- round(176 + (107 - 176) * t)
      sprintf("rgba(%d, %d, %d, 0.85)", r, g, b)
    }, character(1))
  }
  default_industry_colors <- industry_shades(length(industries_avail))
  names(default_industry_colors) <- industries_avail

  defaults <- list(
    industry_id              = "(none)",
    industry_ranking         = rank_median,
    company_size             = NA_integer_,
    number_of_departments    = NA_integer_,
    workplace_culture_score  = 1L,
    proportion_remote_work   = 0,
    revenue                  = NA_real_,
    operating_costs          = NA_real_,
    average_salary           = NA_real_,
    revenue_growth           = NA_real_,
    profit_margin            = NA_real_,
    churn_rate               = 0,
    customer_acquisition_cost = NA_real_
  )

  # ---- Pin #3 (S6) hoists -----------------------------------------------
  pal_fill   <- "rgba(216, 167, 167, 0.55)"
  pal_line   <- "rgba(127, 79, 79, 0.95)"
  pal_accent <- "rgba(58, 31, 31, 1)"
  pal_mean   <- "rgba(154, 169, 201, 0.95)"
  plot_bg    <- "rgba(255, 255, 255, 0.78)"
  plot_font  <- list(family = "Inter, system-ui, sans-serif", color = "#3a1f1f", size = 11)
  bold       <- function(text) paste0("<b>", text, "</b>")
  fmt_or_dash <- function(x, m) if (length(x) == 0L || !is.finite(x)) "-" else .format_metric(x, m)
  base_layout <- function(fig, m_x, m_y = NULL, top_margin = 28) {
    plotly::layout(fig,
      xaxis = list(title = if (is.null(m_x) || identical(m_x, "")) "" else bold(m_x),
                   gridcolor = "rgba(127, 79, 79, 0.10)",
                   zerolinecolor = "rgba(127, 79, 79, 0.18)",
                   tickformat = ",",
                   exponentformat = "none",
                   separatethousands = TRUE),
      yaxis = list(title = if (is.null(m_y) || identical(m_y, "")) "" else bold(m_y),
                   gridcolor = "rgba(127, 79, 79, 0.10)",
                   zerolinecolor = "rgba(127, 79, 79, 0.18)",
                   tickformat = ",",
                   exponentformat = "none",
                   separatethousands = TRUE),
      paper_bgcolor = plot_bg, plot_bgcolor = plot_bg,
      font = plot_font,
      margin = list(l = 55, r = 18, t = top_margin, b = 50))
  }

  # rgba(...) -> "#RRGGBB"; passes #-prefixed hex through. Used to seed
  # the <input type="color"> value when the popup opens.
  rgba_to_hex <- function(rgba) {
    if (is.null(rgba) || length(rgba) == 0L || is.na(rgba)) return("#888888")
    s <- as.character(rgba)
    if (grepl("^#", s) && (nchar(s) == 7 || nchar(s) == 4)) return(s)
    m <- regmatches(s, regexec("rgba?\\(\\s*(\\d+)\\s*,\\s*(\\d+)\\s*,\\s*(\\d+)", s))[[1]]
    if (length(m) < 4) return("#888888")
    sprintf("#%02X%02X%02X", as.integer(m[2]), as.integer(m[3]), as.integer(m[4]))
  }

  function(input, output, session) {

    .restore_cpp_opt <- .set_use_rcpp(use_rcpp_default)
    session$onSessionEnded(function() .restore_cpp_opt())

    # ---- Reactives synthesized from the sidebar inputs -----------------
    company_name <- shiny::reactive({
      v <- input$company_name %||% ""
      v <- trimws(as.character(v))
      if (!nzchar(v)) "Your Company" else v
    })

    selected_company <- shiny::reactive({
      industry_in <- input$industry_id %||% "(none)"
      industry_lvl <- if (identical(industry_in, "(none)")) NA_character_ else industry_in

      revenue         <- input$revenue %||% NA_real_
      operating_costs <- input$operating_costs %||% NA_real_
      churn_rate      <- input$churn_rate %||% NA_real_

      pm_input <- input$profit_margin %||% NA_real_
      profit_margin <- if (length(pm_input) > 0L && !is.na(pm_input) && is.finite(pm_input)) {
        max(min(as.numeric(pm_input), 1), -1)
      } else if (length(revenue) > 0L && is.finite(revenue) && revenue > 0 &&
                 length(operating_costs) > 0L && is.finite(operating_costs)) {
        max(min((revenue - operating_costs) / revenue, 1), -1)
      } else {
        NA_real_
      }

      customer_retention_rate <- if (is.na(churn_rate) || !is.finite(churn_rate)) NA_real_
        else 1 - churn_rate

      revenue_growth_val <- input$revenue_growth %||% NA_real_
      cac_val            <- input$customer_acquisition_cost %||% NA_real_

      predictor_vec <- c(
        revenue_growth            = as.numeric(revenue_growth_val),
        profit_margin             = as.numeric(profit_margin),
        customer_retention_rate   = as.numeric(customer_retention_rate),
        customer_acquisition_cost = as.numeric(cac_val)
      )
      any_filled <- any(is.finite(predictor_vec))
      if (any_filled) {
        for (k in names(predictor_vec)) {
          if (!is.finite(predictor_vec[[k]])) predictor_vec[[k]] <- predictor_means[[k]]
        }
        industry_ranking_val <- predict_rank(predictor_vec)
      } else {
        industry_ranking_val <- rank_median
      }

      tibble::tibble(
        company_id                = company_name(),
        industry_id               = factor(industry_lvl, levels = industries_avail),
        industry_ranking          = as.integer(industry_ranking_val),
        workplace_culture_score   = as.integer(input$workplace_culture_score %||% NA_integer_),
        company_size              = as.integer(input$company_size %||% NA_integer_),
        number_of_departments     = as.integer(input$number_of_departments %||% NA_integer_),
        revenue                   = as.numeric(revenue),
        operating_costs           = as.numeric(operating_costs),
        proportion_remote_work    = as.numeric(input$proportion_remote_work %||% NA_real_),
        average_salary            = as.numeric(input$average_salary %||% NA_real_),
        churn_rate                = as.numeric(churn_rate),
        revenue_growth            = as.numeric(revenue_growth_val),
        profit_margin             = profit_margin,
        customer_retention_rate   = customer_retention_rate,
        customer_acquisition_cost = as.numeric(cac_val)
      )
    })

    rank_is_predicted <- shiny::reactive({
      preds <- c(input$revenue_growth, input$profit_margin,
                 input$customer_acquisition_cost)
      any_finite <- any(vapply(preds, function(x) length(x) > 0L && !is.na(x) && is.finite(x), logical(1)))
      pm_derivable <- {
        r  <- input$revenue %||% NA_real_
        oc <- input$operating_costs %||% NA_real_
        is.finite(r) && r > 0 && is.finite(oc)
      }
      churn_filled <- {
        cr <- input$churn_rate %||% NA_real_
        is.finite(cr)
      }
      any_finite || pm_derivable || churn_filled
    })

    # ---- Industry name / color overrides (dbl-click popup) -------------
    # Empty string in either map means "no override; use the default".
    industry_overrides <- shiny::reactiveValues(
      names  = setNames(rep("", length(industries_avail)), industries_avail),
      colors = setNames(rep("", length(industries_avail)), industries_avail)
    )

    ind_label_levels <- shiny::reactive({
      ovr <- industry_overrides$names
      out <- character(length(industries_avail))
      names(out) <- industries_avail
      for (lvl in industries_avail) {
        n <- ovr[[lvl]]
        out[[lvl]] <- if (!is.null(n) && !is.na(n) && nzchar(n)) n
                       else paste0("Industry ", lvl)
      }
      out
    })

    ind_color_levels <- shiny::reactive({
      ovr <- industry_overrides$colors
      out <- default_industry_colors
      for (lvl in industries_avail) {
        c0 <- ovr[[lvl]]
        if (!is.null(c0) && !is.na(c0) && nzchar(c0)) out[[lvl]] <- c0
      }
      out
    })

    # Per-row HTML-bold display labels.
    ind_disp_all_reactive <- shiny::reactive({
      lvls <- ind_label_levels()
      paste0("<b>", lvls[data_industry_chr], "</b>")
    })

    # `data` plus a dynamic `industry_label` column used by scatter renders.
    data_disp_reactive <- shiny::reactive({
      d <- data
      d$industry_label <- ind_disp_all_reactive()
      d
    })

    # Click event for the popup. Stored as a fresh list every time so
    # consecutive double-clicks on the *same* industry produce distinct
    # values (otherwise observeEvent wouldn't refire). NULL = no click.
    industry_clicked <- shiny::reactiveVal(NULL)

    # Server-side double-click detection. Plotly fires single clicks per
    # point; we treat two clicks on the same industry within 0.5s as a
    # double-click and open the popup.
    last_click <- shiny::reactiveValues(industry = NULL, time = NULL, source = NULL)
    register_industry_click <- function(industry, source) {
      if (is.null(industry) || length(industry) == 0L) return(invisible())
      industry <- as.character(industry)
      if (is.na(industry) || !nzchar(industry)) return(invisible())
      now <- Sys.time()
      is_double <- !is.null(last_click$industry) &&
        identical(last_click$industry, industry) &&
        identical(last_click$source, source) &&
        as.numeric(difftime(now, last_click$time, units = "secs")) < 0.5
      last_click$industry <- industry
      last_click$time <- now
      last_click$source <- source
      if (is_double) {
        industry_clicked(list(industry = industry, ts = as.numeric(now)))
        # Reset so the next double-click on the same industry still triggers.
        last_click$industry <- NULL
      }
    }

    # ---- Click capture (overview bl_plot, halfviolin/smallmult, industry_box)
    shiny::observeEvent(plotly::event_data("plotly_click", source = "bl_plot"),
      ignoreInit = TRUE, ignoreNULL = TRUE, {
      ed <- plotly::event_data("plotly_click", source = "bl_plot")
      if (is.null(ed) || is.null(ed$customdata)) return()
      cd <- ed$customdata
      if (length(cd) == 0L) return()
      cd <- as.character(cd[[1]])
      if (is.na(cd) || !nzchar(cd)) return()
      register_industry_click(cd, "bl_plot")
    })

    shiny::observeEvent(plotly::event_data("plotly_click", source = "industry_box"),
      ignoreInit = TRUE, ignoreNULL = TRUE, {
      ed <- plotly::event_data("plotly_click", source = "industry_box")
      if (is.null(ed) || is.null(ed$customdata)) return()
      cd <- ed$customdata
      if (length(cd) == 0L) return()
      cd <- as.character(cd[[1]])
      if (is.na(cd) || !nzchar(cd)) return()
      register_industry_click(cd, "industry_box")
    })

    # The half-violin / small-multiples panel renders via shiny::plotOutput
    # inside the overview module; its dblclick input therefore lives at
    # "overview-bl_static_dblclick".
    shiny::observeEvent(input[["overview-bl_static_dblclick"]],
      ignoreInit = TRUE, ignoreNULL = TRUE, {
      cl <- input[["overview-bl_static_dblclick"]]
      if (is.null(cl) || is.null(cl$x)) return()
      k <- length(industries_avail)
      idx <- round(cl$x)
      if (is.na(idx) || idx < 1 || idx > k) return()
      industry_clicked(list(
        industry = industries_avail[[idx]],
        ts = as.numeric(Sys.time())
      ))
    })

    # ---- Pop up the editor modal --------------------------------------
    shiny::observeEvent(industry_clicked(),
      ignoreInit = TRUE, ignoreNULL = TRUE, {
      cl <- industry_clicked()
      if (is.null(cl)) return()
      ind <- cl$industry
      if (is.null(ind) || !nzchar(ind)) return()

      m_curr <- input$bl_metric %||% "profit_margin"
      vals <- data[[m_curr]][as.character(data$industry_id) == ind]
      vals <- vals[is.finite(vals)]
      qs <- if (length(vals) == 0L) {
        rep(NA_real_, 5L)
      } else {
        c(min(vals),
          stats::quantile(vals, c(0.25, 0.5, 0.75), names = FALSE),
          max(vals))
      }

      fmt <- function(x) {
        if (length(x) == 0L || !is.finite(x)) "&mdash;"
        else .format_metric(x, m_curr)
      }
      metric_lab <- .metric_label(m_curr)

      current_name  <- ind_label_levels()[[ind]]
      current_color <- ind_color_levels()[[ind]]
      hex_color <- rgba_to_hex(current_color)

      shiny::showModal(shiny::modalDialog(
        title = paste0("Edit ", current_name),

        htmltools::tags$div(class = "mb-3",
          shiny::textInput("ovr_name",
            label = "Display name",
            value = current_name,
            placeholder = paste0("Industry ", ind))),

        htmltools::tags$div(class = "mb-3",
          htmltools::tags$label("Color"),
          htmltools::tags$br(),
          htmltools::tags$input(
            type = "color",
            id = "ovr_color_picker",
            value = hex_color,
            style = "width: 60px; height: 32px; cursor: pointer; vertical-align: middle; padding: 0; border: 1px solid #ccc; border-radius: 4px;",
            # Push the picker value into a Shiny input on every change.
            onchange = "Shiny.setInputValue('ovr_color', this.value, {priority: 'event'});"
          ),
          htmltools::tags$span(style = "margin-left: 10px; vertical-align: middle;",
            htmltools::tags$code(hex_color))
        ),

        htmltools::tags$h6(paste0("Stats for ", metric_lab),
          class = "mt-3 mb-2"),
        htmltools::tags$table(class = "table table-sm",
          htmltools::tags$tbody(
            htmltools::tags$tr(htmltools::tags$th(scope = "row", "Min"),
              htmltools::tags$td(htmltools::HTML(fmt(qs[1])))),
            htmltools::tags$tr(htmltools::tags$th(scope = "row", "Q1"),
              htmltools::tags$td(htmltools::HTML(fmt(qs[2])))),
            htmltools::tags$tr(htmltools::tags$th(scope = "row", "Median"),
              htmltools::tags$td(htmltools::HTML(fmt(qs[3])))),
            htmltools::tags$tr(htmltools::tags$th(scope = "row", "Q3"),
              htmltools::tags$td(htmltools::HTML(fmt(qs[4])))),
            htmltools::tags$tr(htmltools::tags$th(scope = "row", "Max"),
              htmltools::tags$td(htmltools::HTML(fmt(qs[5]))))
          )
        ),

        # Initialise input$ovr_color so the Save handler reads a value
        # even if the user never opens the picker.
        htmltools::tags$script(htmltools::HTML(sprintf(
          "Shiny.setInputValue('ovr_color', '%s', {priority: 'event'});", hex_color))),

        footer = htmltools::tagList(
          shiny::actionButton("ovr_reset", "Reset to defaults",
            class = "btn btn-outline-secondary"),
          shiny::modalButton("Cancel"),
          shiny::actionButton("ovr_save", "Save", class = "btn-primary")
        ),

        size = "s",
        easyClose = TRUE
      ))
    })

    shiny::observeEvent(input$ovr_save, {
      cl <- industry_clicked()
      if (is.null(cl)) return()
      ind <- cl$industry
      if (is.null(ind)) return()
      new_name  <- input$ovr_name  %||% ""
      new_color <- input$ovr_color %||% ""
      industry_overrides$names[[ind]]  <- new_name
      industry_overrides$colors[[ind]] <- new_color
      shiny::removeModal()
      industry_clicked(NULL)
    })

    shiny::observeEvent(input$ovr_reset, {
      cl <- industry_clicked()
      if (is.null(cl)) return()
      ind <- cl$industry
      if (is.null(ind)) return()
      industry_overrides$names[[ind]]  <- ""
      industry_overrides$colors[[ind]] <- ""
      shiny::removeModal()
      industry_clicked(NULL)
    })

    # ---- Generating Example targeting + load_example -------------------
    shiny::observeEvent(input$load_example, {
      pool <- data

      gi <- input$gen_industry %||% ""
      if (nzchar(gi) && gi %in% industries_avail) {
        pool <- pool[as.character(pool$industry_id) == gi, , drop = FALSE]
      }

      gm <- input$gen_metric %||% ""
      gb <- input$gen_bucket %||% "any"
      if (nzchar(gm) && gm %in% names(data) && !identical(gb, "any") && nrow(pool) > 0L) {
        vals <- pool[[gm]]
        if (any(is.finite(vals))) {
          qs <- stats::quantile(vals,
            probs = c(0.10, 0.25, 0.45, 0.55, 0.75, 0.90),
            na.rm = TRUE, names = FALSE)
          mask <- switch(gb,
            top10  = vals >= qs[6],
            top25  = vals >= qs[5],
            median = vals >= qs[3] & vals <= qs[4],
            bot25  = vals <= qs[2],
            bot10  = vals <= qs[1])
          mask[is.na(mask)] <- FALSE
          if (any(mask)) {
            filtered <- pool[mask, , drop = FALSE]
            if (nrow(filtered) > 0L) pool <- filtered
          }
        }
      }

      # Fall back to the full dataset if filters left us empty.
      if (nrow(pool) == 0L) pool <- data

      row <- pool[sample.int(nrow(pool), 1L), , drop = FALSE]
      .update_company_inputs(session, row)
      session$sendCustomMessage("set_company_name", .random_company_name())
    })

    shiny::observeEvent(input$reset_inputs, {
      .update_company_inputs(session, defaults)
      session$sendCustomMessage("set_company_name", "Your Company")
    })

    selected_industry <- shiny::reactive({
      industry_in <- input$industry_id %||% "(none)"
      if (identical(industry_in, "(none)") || !nzchar(industry_in) ||
          !(industry_in %in% industries_avail)) {
        NA_character_
      } else {
        as.character(industry_in)
      }
    })

    comparison_data <- shiny::reactive({
      shiny::req(input$comparison_group)
      ind <- selected_industry()
      if (identical(input$comparison_group, "industry") && !is.na(ind)) {
        data[data$industry_id == ind, , drop = FALSE]
      } else {
        data
      }
    })

    comparison_means <- shiny::reactive({
      cmp <- comparison_data()
      mvec <- unname(.metric_choices())
      out <- vapply(mvec, function(m) mean(cmp[[m]], na.rm = TRUE), numeric(1))
      names(out) <- mvec
      out
    })

    # ---- Sidebar KPI inline outputs -----------------------------------
    output$kpi_profit_margin_inline <- shiny::renderText({
      fmt_or_dash(selected_company()$profit_margin, "profit_margin")
    })
    output$kpi_retention_inline <- shiny::renderText({
      fmt_or_dash(selected_company()$customer_retention_rate, "customer_retention_rate")
    })
    output$kpi_predicted_rank_inline <- shiny::renderText({
      v <- selected_company()$industry_ranking
      if (length(v) == 0L || is.na(v)) "-"
      else if (rank_is_predicted()) paste0("~", v, " (predicted)")
      else paste0(v, " (median)")
    })

    # ---- Shared bundle for tab modules ---------------------------------
    shared <- list(
      data                = data,
      industries_avail    = industries_avail,
      data_industry_chr   = data_industry_chr,
      get_metric_stats    = get_metric_stats,

      base_layout         = base_layout,
      bold                = bold,

      pal_fill   = pal_fill,
      pal_line   = pal_line,
      pal_accent = pal_accent,
      pal_mean   = pal_mean,
      plot_bg    = plot_bg,
      plot_font  = plot_font,

      company_name      = company_name,
      selected_company  = selected_company,
      selected_industry = selected_industry,
      comparison_data   = comparison_data,
      comparison_means  = comparison_means,
      rank_is_predicted = rank_is_predicted,

      # Reactive accessors for override-aware industry display + colors.
      ind_disp_all     = ind_disp_all_reactive,
      data_disp        = data_disp_reactive,
      ind_label_levels = ind_label_levels,
      ind_color_levels = ind_color_levels,

      tr_metric         = shiny::reactive(input$tr_metric),
      tr_metric_y       = shiny::reactive(input$tr_metric_y),
      tr_plot_type      = shiny::reactive(input$tr_plot_type),
      bl_metric         = shiny::reactive(input$bl_metric),
      bl_metric_x       = shiny::reactive(input$bl_metric_x),
      bl_plot_type      = shiny::reactive(input$bl_plot_type),
      scatter_x         = shiny::reactive(input$scatter_x),
      scatter_y         = shiny::reactive(input$scatter_y),
      scatter_plot_type = shiny::reactive(input$scatter_plot_type)
    )

    .overview_tab_server("overview", shared)
    .industry_tab_server("industry", shared)
    .data_tab_server("data",         shared)
  }
}

plot_type_label <- function(pt) {
  switch(pt %||% "hist",
    hist        = "Histogram",
    box         = "Box plot",
    density     = "Density",
    freqpoly    = "Frequency polygon",
    scatter     = "Scatter",
    ecdf        = "ECDF",
    lollipop    = "Lollipop",
    strip       = "Strip",
    dot         = "Quartile dot",
    bar         = "Bar",
    violin      = "Violin",
    halfviolin  = "Half-violin / half-box",
    smallmult   = "Small multiples",
    stripind    = "Strip by industry",
    dotind      = "Dot by industry",
    lollipopind = "Lollipop by industry",
    bubble      = "Bubble",
    hexbin      = "Hexbin",
    density2d   = "2D density",
    "Plot")
}

.update_company_inputs <- function(session, src) {
  industry <- as.character(src$industry_id %||% "(none)")
  if (length(industry) == 0L || is.na(industry) || !nzchar(industry)) {
    industry <- "(none)"
  }
  shiny::updateSelectInput (session, "industry_id", selected = industry)
  shiny::updateSliderInput (session, "workplace_culture_score",
    value = as.integer(src$workplace_culture_score %||% 1L))
  shiny::updateNumericInput(session, "company_size",
    value = src$company_size)
  shiny::updateNumericInput(session, "number_of_departments",
    value = src$number_of_departments)
  shiny::updateSliderInput (session, "proportion_remote_work",
    value = round(as.numeric(src$proportion_remote_work %||% 0), 2))
  shiny::updateNumericInput(session, "revenue",
    value = src$revenue)
  shiny::updateNumericInput(session, "operating_costs",
    value = src$operating_costs)
  shiny::updateNumericInput(session, "average_salary",
    value = src$average_salary)
  shiny::updateNumericInput(session, "revenue_growth",
    value = src$revenue_growth)
  shiny::updateNumericInput(session, "profit_margin",
    value = src$profit_margin)
  shiny::updateSliderInput (session, "churn_rate",
    value = round(as.numeric(src$churn_rate %||% 0), 3))
  shiny::updateNumericInput(session, "customer_acquisition_cost",
    value = src$customer_acquisition_cost)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
