# Overview-tab module — server side.
# Pin #3 (S6) refactor — see roles/training/04_shiny_modules.md.
# 2026-05-05 update: industry display labels and fill colors are now read
# through reactive accessors (`shared$ind_disp_all`, `shared$ind_color_levels`,
# `shared$ind_label_levels`, `shared$data_disp`) so that user-set overrides
# from the dbl-click popup propagate into every render.
# Plotly traces carry `customdata = <industry id>` so click-events can
# identify which industry was clicked. The bl_plot_container's plotOutput
# also wires up `dblclick = ns("bl_static_dblclick")` for the
# halfviolin / smallmult ggplot views.

#' @noRd
.overview_tab_server <- function(id, shared) {
  shiny::moduleServer(id, function(input, output, session) {

    # -- Local aliases --------------------------------------------------
    data                <- shared$data
    industries_avail    <- shared$industries_avail
    data_industry_chr   <- shared$data_industry_chr
    get_metric_stats    <- shared$get_metric_stats
    base_layout         <- shared$base_layout
    bold                <- shared$bold

    pal_fill   <- shared$pal_fill
    pal_line   <- shared$pal_line
    pal_accent <- shared$pal_accent
    pal_mean   <- shared$pal_mean
    plot_bg    <- shared$plot_bg
    plot_font  <- shared$plot_font

    selected_company  <- shared$selected_company
    company_name      <- shared$company_name
    comparison_data   <- shared$comparison_data
    comparison_means  <- shared$comparison_means
    rank_is_predicted <- shared$rank_is_predicted

    # Reactive accessors for override-aware industry display + colors.
    ind_disp_all     <- shared$ind_disp_all      # reactive: per-row "<b>...</b>" labels
    data_disp        <- shared$data_disp         # reactive: data + industry_label col
    ind_label_levels <- shared$ind_label_levels  # reactive: per-level display names
    ind_color_levels <- shared$ind_color_levels  # reactive: per-level fill colors

    tr_metric    <- shared$tr_metric
    tr_metric_y  <- shared$tr_metric_y
    tr_plot_type <- shared$tr_plot_type
    bl_metric    <- shared$bl_metric
    bl_metric_x  <- shared$bl_metric_x
    bl_plot_type <- shared$bl_plot_type

    # -- Top-right card header ------------------------------------------
    output$dist_card_title <- shiny::renderText({
      paste0(plot_type_label(tr_plot_type()), " of ",
             .metric_label(tr_metric() %||% "profit_margin"),
             if (identical(tr_plot_type(), "scatter"))
               paste0(" vs ", .metric_label(tr_metric_y() %||% "revenue"))
             else "")
    })

    # -- Company profile (left card) ------------------------------------
    output$company_profile_html <- shiny::renderUI({
      co <- selected_company()
      pct <- function(x) if (length(x)==0L || !is.finite(x)) "-" else scales::percent(x, 0.1)
      dol <- function(x) if (length(x)==0L || !is.finite(x)) "-" else scales::dollar(x)
      cma <- function(x) if (length(x)==0L || !is.finite(x)) "-" else scales::comma(x)
      txt <- function(x) {
        s <- as.character(x)
        if (length(s)==0L || is.na(s) || !nzchar(s)) "-" else s
      }
      ind_label <- {
        s <- as.character(co$industry_id)
        if (length(s)==0L || is.na(s) || !nzchar(s)) {
          "-"
        } else {
          # Use override-aware label if set, else "Industry X"
          lbl <- ind_label_levels()[[s]]
          if (is.null(lbl) || !nzchar(lbl)) paste0("Industry ", s) else lbl
        }
      }
      rank_label <- if (length(co$industry_ranking)==0L || is.na(co$industry_ranking)) {
        "-"
      } else if (rank_is_predicted()) {
        paste0("~", co$industry_ranking, " (predicted)")
      } else {
        as.character(co$industry_ranking)
      }
      rows <- list(
        list("Company",         txt(co$company_id)),
        list("Industry",        ind_label),
        list("Industry rank",   rank_label),
        list("Culture score",   txt(co$workplace_culture_score)),
        list("Headcount",       cma(co$company_size)),
        list("Departments",     cma(co$number_of_departments)),
        list("Revenue",         dol(co$revenue)),
        list("Operating costs", dol(co$operating_costs)),
        list("Average salary",  dol(co$average_salary)),
        list("Remote work",     pct(co$proportion_remote_work)),
        list("Churn rate",      pct(co$churn_rate)),
        list("Revenue growth",  pct(co$revenue_growth)),
        list("Profit margin",   pct(co$profit_margin)),
        list("Retention rate",  pct(co$customer_retention_rate)),
        list("CAC",             dol(co$customer_acquisition_cost))
      )
      tr_html <- vapply(rows, function(r) {
        sprintf("<tr><td>%s</td><td>%s</td></tr>", r[[1]], r[[2]])
      }, character(1))
      htmltools::HTML(paste0(
        "<table class='profile-table'>", paste(tr_html, collapse = ""), "</table>"))
    })

    # -- Top-right distribution plot (plotly) ---------------------------
    # No industry-categorical x in this card; not part of the dbl-click
    # capture scope, so no `source` / `customdata` bindings here.
    output$top_right_plot <- plotly::renderPlotly({
      m  <- tr_metric()    %||% "profit_margin"
      pt <- tr_plot_type() %||% "hist"
      cmp <- comparison_data()
      co  <- selected_company()
      x   <- cmp[[m]]
      x   <- x[is.finite(x)]
      shiny::validate(shiny::need(length(x) >= 2, "Not enough data to plot."))
      m_lab <- .metric_label(m)
      v <- co[[m]]

      fig <- switch(pt,
        "hist" = {
          f <- plotly::plot_ly(x = x, type = "histogram",
            histnorm = "probability density",
            marker = list(color = pal_fill,
                          line = list(color = pal_line, width = 0.6)),
            nbinsx = 36,
            hovertemplate = paste0(m_lab,
              ": %{x}<br>Density: %{y:.3f}<extra></extra>"))
          base_layout(f, m_lab, "Density", top_margin = 36)
        },
        "box" = {
          f <- plotly::plot_ly(x = x, type = "box",
            boxpoints = "outliers",
            orientation = "h",
            marker = list(color = pal_line),
            fillcolor = pal_fill,
            line = list(color = pal_line),
            name = m_lab)
          if (length(v) > 0L && is.finite(v)) {
            f <- plotly::add_trace(f,
              x = v, y = m_lab,
              type = "scatter", mode = "markers",
              marker = list(color = pal_accent, size = 14, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), " - ", m_lab,
                ": %{x}<extra></extra>"))
          }
          plotly::layout(f,
            xaxis = list(title = bold(m_lab),
                         gridcolor = "rgba(127, 79, 79, 0.10)",
                         zerolinecolor = "rgba(127, 79, 79, 0.18)",
                         tickformat = ",",
                         exponentformat = "none",
                         separatethousands = TRUE),
            yaxis = list(title = "",
                         showticklabels = FALSE,
                         gridcolor = "rgba(0,0,0,0)",
                         zerolinecolor = "rgba(0,0,0,0)"),
            paper_bgcolor = plot_bg, plot_bgcolor = plot_bg,
            font = plot_font,
            margin = list(l = 30, r = 18, t = 30, b = 50),
            showlegend = FALSE)
        },
        "density" = {
          dens <- stats::density(x, n = 256)
          f <- plotly::plot_ly(x = dens$x, y = dens$y,
            type = "scatter", mode = "lines",
            fill = "tozeroy",
            fillcolor = pal_fill,
            line = list(color = pal_line, width = 1.5),
            hovertemplate = paste0(m_lab,
              ": %{x}<br>Density: %{y:.3f}<extra></extra>"))
          base_layout(f, m_lab, "Density", top_margin = 30)
        },
        "freqpoly" = {
          rng <- range(x)
          breaks <- seq(rng[1], rng[2], length.out = 31)
          h <- graphics::hist(x, breaks = breaks, plot = FALSE)
          f <- plotly::plot_ly(x = h$mids, y = h$counts,
            type = "scatter", mode = "lines+markers",
            line = list(color = pal_line, width = 1.6),
            marker = list(color = pal_accent, size = 5),
            hovertemplate = paste0(m_lab,
              ": %{x}<br>Count: %{y}<extra></extra>"))
          base_layout(f, m_lab, "Count", top_margin = 30)
        },
        "scatter" = {
          my <- tr_metric_y() %||% "revenue"
          my_lab <- .metric_label(my)
          f <- plotly::plot_ly(data = cmp,
            x = stats::as.formula(paste0("~", m)),
            y = stats::as.formula(paste0("~", my)),
            type = "scatter", mode = "markers",
            marker = list(color = pal_fill, size = 5,
                          line = list(color = pal_line, width = 0.4)),
            hovertemplate = paste0(m_lab, ": %{x}<br>",
              my_lab, ": %{y}<extra></extra>"),
            name = "Companies")
          vy <- co[[my]]
          if (length(v) > 0L && is.finite(v) && length(vy) > 0L && is.finite(vy)) {
            f <- plotly::add_markers(f, x = v, y = vy,
              marker = list(color = pal_accent, size = 14, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), "<extra></extra>"))
          }
          base_layout(f, m_lab, my_lab, top_margin = 30)
        },
        "ecdf" = {
          xs <- sort(x)
          p  <- seq_along(xs) / length(xs)
          f <- plotly::plot_ly(x = xs, y = p,
            type = "scatter", mode = "lines",
            line = list(color = pal_line, width = 1.6, shape = "hv"),
            hovertemplate = paste0(m_lab,
              ": %{x}<br>Share at or below: %{y:.1%}<extra></extra>"),
            name = "Companies")
          if (length(v) > 0L && is.finite(v)) {
            user_p <- mean(xs <= v)
            f <- plotly::add_markers(f, x = v, y = user_p,
              marker = list(color = pal_accent, size = 14, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(),
                ": top ", scales::percent(1 - user_p, accuracy = 1),
                "<extra></extra>"))
          }
          base_layout(f, m_lab, "Share of companies at or below",
                      top_margin = 30)
        },
        "lollipop" = {
          v_safe <- if (length(v) > 0L && is.finite(v)) v else NA_real_
          med_v  <- stats::median(x, na.rm = TRUE)
          mean_v <- mean(x,         na.rm = TRUE)
          labs <- character(0); vals <- numeric(0); cols <- character(0)
          if (!is.na(v_safe)) {
            labs <- c(labs, company_name()); vals <- c(vals, v_safe)
            cols <- c(cols, pal_accent)
          }
          labs <- c(labs, "Typical (median)", "Average (mean)")
          vals <- c(vals, med_v, mean_v)
          cols <- c(cols, pal_line, pal_mean)
          txts <- vapply(vals, function(vv) .format_metric(vv, m), character(1))
          stems <- list()
          for (k in seq_along(vals)) {
            stems[[length(stems) + 1L]] <- list(
              type = "line",
              x0 = 0, x1 = vals[k],
              y0 = labs[k], y1 = labs[k],
              line = list(color = cols[k], width = 2.5))
          }
          f <- plotly::plot_ly(
            x = vals, y = labs,
            type = "scatter", mode = "markers+text",
            marker = list(color = cols, size = 14,
              line = list(color = "white", width = 1.5)),
            text = txts, textposition = "right",
            textfont = list(size = 11, color = "#3a1f1f"),
            cliponaxis = FALSE,
            hovertemplate = paste0("%{y}<br>", m_lab,
              ": %{text}<extra></extra>"))
          plotly::layout(f,
            shapes = stems,
            xaxis = list(title = bold(m_lab),
                         gridcolor = "rgba(127, 79, 79, 0.10)",
                         tickformat = ",",
                         exponentformat = "none",
                         separatethousands = TRUE),
            yaxis = list(title = "", autorange = "reversed",
                         categoryorder = "array",
                         categoryarray = labs,
                         gridcolor = "rgba(0,0,0,0)"),
            paper_bgcolor = plot_bg, plot_bgcolor = plot_bg,
            font = plot_font,
            margin = list(l = 130, r = 100, t = 30, b = 50),
            showlegend = FALSE)
        },
        "strip" = {
          set.seed(7)
          y_jit <- stats::runif(length(x), -0.35, 0.35)
          f <- plotly::plot_ly(x = x, y = y_jit,
            type = "scatter", mode = "markers",
            marker = list(color = pal_fill, size = 4, opacity = 0.55,
                          line = list(color = pal_line, width = 0.3)),
            hovertemplate = paste0(m_lab, ": %{x}<extra></extra>"),
            name = "Companies")
          if (length(v) > 0L && is.finite(v)) {
            f <- plotly::add_markers(f, x = v, y = 0,
              marker = list(color = pal_accent, size = 16, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), " - ", m_lab,
                ": %{x}<extra></extra>"))
          }
          plotly::layout(f,
            xaxis = list(title = bold(m_lab),
                         gridcolor = "rgba(127, 79, 79, 0.10)",
                         tickformat = ",",
                         exponentformat = "none",
                         separatethousands = TRUE),
            yaxis = list(title = "", showticklabels = FALSE,
                         gridcolor = "rgba(0,0,0,0)",
                         zerolinecolor = "rgba(0,0,0,0)",
                         range = c(-0.7, 0.7)),
            paper_bgcolor = plot_bg, plot_bgcolor = plot_bg,
            font = plot_font,
            margin = list(l = 30, r = 18, t = 30, b = 50),
            showlegend = FALSE)
        },
        "dot" = {
          qs <- stats::quantile(x, probs = c(0.10, 0.25, 0.50, 0.75, 0.90),
                                na.rm = TRUE, names = FALSE)
          q_lbl <- c("10th", "25th", "50th", "75th", "90th")
          q_txt <- vapply(qs, function(qq) .format_metric(qq, m), character(1))
          f <- plotly::plot_ly()
          f <- plotly::add_trace(f,
            x = c(min(qs), max(qs)), y = c(0, 0),
            type = "scatter", mode = "lines",
            line = list(color = pal_line, width = 2),
            hoverinfo = "skip", name = "Range")
          f <- plotly::add_trace(f,
            x = qs, y = rep(0, length(qs)),
            type = "scatter", mode = "markers+text",
            marker = list(color = pal_line, size = 12,
              line = list(color = "white", width = 1.5)),
            text = paste(q_lbl, "pct"),
            textposition = "top center",
            textfont = list(size = 10, color = "#3a1f1f"),
            hovertemplate = paste0("%{text}<br>", m_lab,
              ": ", q_txt, "<extra></extra>"),
            name = "Population percentiles")
          if (length(v) > 0L && is.finite(v)) {
            f <- plotly::add_trace(f, x = v, y = 0,
              type = "scatter", mode = "markers",
              marker = list(color = pal_accent, size = 18, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), " - ", m_lab,
                ": %{x}<extra></extra>"))
          }
          plotly::layout(f,
            xaxis = list(title = bold(m_lab),
                         gridcolor = "rgba(127, 79, 79, 0.10)",
                         tickformat = ",",
                         exponentformat = "none",
                         separatethousands = TRUE),
            yaxis = list(title = "", showticklabels = FALSE,
                         gridcolor = "rgba(0,0,0,0)",
                         zerolinecolor = "rgba(0,0,0,0)",
                         range = c(-1, 1)),
            paper_bgcolor = plot_bg, plot_bgcolor = plot_bg,
            font = plot_font,
            margin = list(l = 30, r = 18, t = 50, b = 50),
            showlegend = FALSE)
        }
      )

      if (pt %in% c("hist", "density", "freqpoly", "ecdf", "strip") &&
          length(v) > 0L && is.finite(v)) {
        fig <- plotly::layout(fig,
          shapes = list(list(
            type = "line", x0 = v, x1 = v, y0 = 0, y1 = 1, yref = "paper",
            line = list(color = pal_accent, width = 2.2, dash = "dash"))),
          annotations = list(list(
            x = v, y = 1.02, yref = "paper",
            text = paste0(company_name(), " - ", .format_metric(v, m)),
            showarrow = FALSE,
            font = list(color = pal_accent, size = 10),
            bgcolor = "rgba(255,255,255,0.7)",
            bordercolor = "rgba(127,79,79,0.25)", borderpad = 3)))
      }

      plotly::config(fig, displaylogo = FALSE,
        modeBarButtonsToRemove = c("lasso2d", "select2d"))
    })

    # -- Bottom-left container (plotly vs. ggplot routing) --------------
    # Adds `dblclick = ns("bl_static_dblclick")` so the parent server can
    # observe input[["overview-bl_static_dblclick"]] and open the editor.
    output$bl_plot_container <- shiny::renderUI({
      ns <- session$ns
      pt <- bl_plot_type() %||% "halfviolin"
      if (pt %in% c("halfviolin", "smallmult")) {
        shiny::plotOutput(ns("bl_plot_static"),
          height = "320px",
          dblclick = ns("bl_static_dblclick"))
      } else {
        plotly::plotlyOutput(ns("bl_plot"), height = "320px")
      }
    })

    output$bl_plot_static <- shiny::renderPlot({
      m  <- bl_metric()    %||% "profit_margin"
      pt <- bl_plot_type() %||% "halfviolin"
      m_lab <- .metric_label(m)
      co  <- selected_company()

      have_ggplot   <- requireNamespace("ggplot2",  quietly = TRUE)
      have_gghalves <- requireNamespace("gghalves", quietly = TRUE)
      shiny::validate(shiny::need(have_ggplot,
        "Install 'ggplot2' to use this view."))

      # Override-aware factor levels and palette.
      labels_per_level <- ind_label_levels()
      colors_per_level <- ind_color_levels()
      ind_lvls <- unname(labels_per_level[industries_avail])
      d_hv <- data.frame(
        industry = factor(labels_per_level[data_industry_chr],
                          levels = ind_lvls),
        value    = data[[m]]
      )
      d_hv <- d_hv[is.finite(d_hv$value), , drop = FALSE]
      pink_pal <- unname(colors_per_level[industries_avail])
      names(pink_pal) <- ind_lvls

      ind <- as.character(co$industry_id); v <- co[[m]]
      have_company <- length(ind) > 0L && !is.na(ind) &&
        length(v) > 0L && is.finite(v) && ind %in% industries_avail

      if (identical(pt, "halfviolin")) {
        shiny::validate(shiny::need(have_gghalves,
          "Install 'gghalves' to use the half-violin / half-boxplot view."))
        g <- ggplot2::ggplot(d_hv,
               ggplot2::aes(x = .data$industry, y = .data$value,
                            fill = .data$industry)) +
          gghalves::geom_half_boxplot(side = "l", width = 0.4, nudge = 0.05,
                                      outlier.size = 0.5) +
          gghalves::geom_half_violin(side = "r", trim = FALSE, alpha = 0.8) +
          ggplot2::scale_fill_manual(values = pink_pal) +
          ggplot2::scale_y_continuous(labels = scales::label_comma()) +
          ggplot2::labs(
            title = paste0("Half-violin / half-boxplot of ",
                           tolower(m_lab), " by industry"),
            x = "Industry", y = m_lab, fill = "Industry") +
          ggplot2::theme_bw() +
          .dashboard_custom_theme()
        if (have_company) {
          star_df <- data.frame(
            industry = factor(labels_per_level[[ind]], levels = ind_lvls),
            value    = v
          )
          g <- g + ggplot2::geom_point(
            data = star_df,
            ggplot2::aes(x = .data$industry, y = .data$value),
            inherit.aes = FALSE,
            shape = 23, size = 5, stroke = 1,
            fill = "#3a1f1f", color = "white"
          )
        }
        return(g)
      }

      if (identical(pt, "smallmult")) {
        g <- ggplot2::ggplot(d_hv,
               ggplot2::aes(x = .data$value, fill = .data$industry)) +
          ggplot2::geom_histogram(bins = 24, color = "white",
                                  linewidth = 0.2) +
          ggplot2::scale_fill_manual(values = pink_pal) +
          ggplot2::scale_x_continuous(labels = scales::label_comma()) +
          ggplot2::scale_y_continuous(labels = scales::label_comma()) +
          ggplot2::facet_wrap(~ industry, scales = "free_y") +
          ggplot2::labs(
            title = paste0(m_lab, " by industry (small multiples)"),
            x = m_lab, y = "Companies") +
          ggplot2::theme_bw() +
          .dashboard_custom_theme() +
          ggplot2::theme(
            strip.background = ggplot2::element_rect(
              fill = "rgba(216, 167, 167, 0.30)", color = NA),
            strip.text = ggplot2::element_text(face = "bold"))
        if (have_company) {
          star_df <- data.frame(
            industry = factor(labels_per_level[[ind]], levels = ind_lvls),
            value    = v
          )
          g <- g +
            ggplot2::geom_vline(
              data = star_df,
              ggplot2::aes(xintercept = .data$value),
              inherit.aes = FALSE,
              color = "#3a1f1f", linewidth = 0.7, linetype = "dashed") +
            ggplot2::geom_point(
              data = star_df,
              ggplot2::aes(x = .data$value, y = 0),
              inherit.aes = FALSE,
              shape = 23, size = 4, stroke = 1,
              fill = "#3a1f1f", color = "white")
        }
        return(g)
      }

      ggplot2::ggplot() + ggplot2::theme_void()
    }, bg = "transparent", res = 96)

    # -- Bottom-left plotly plot ----------------------------------------
    # Each per-type case sets `source = "bl_plot"` and `customdata = ...`
    # so the parent server can identify the clicked industry on
    # `event_data("plotly_click", source = "bl_plot")`.
    output$bl_plot <- plotly::renderPlotly({
      m  <- bl_metric()    %||% "profit_margin"
      pt <- bl_plot_type() %||% "halfviolin"
      m_lab <- .metric_label(m)
      co  <- selected_company()

      labels_per_level <- ind_label_levels()
      colors_per_level <- ind_color_levels()
      # Per-row HTML-bold labels (override-aware).
      ind_disp_all_curr <- ind_disp_all()

      fig <- switch(pt,
        "bar" = {
          stats_m <- get_metric_stats(m)
          ind_means <- stats_m$ind_means
          ind_means <- ind_means[is.finite(ind_means)]
          ord <- order(unname(ind_means), decreasing = TRUE)
          ind_means <- ind_means[ord]
          ind_keys  <- names(ind_means)
          ind_display <- paste0("<b>", labels_per_level[ind_keys], "</b>")
          ind_pal <- unname(colors_per_level[ind_keys])
          overall_v <- stats_m$overall
          sv <- co[[m]]
          have_company <- length(sv) > 0L && is.finite(sv)

          labs <- character(0); vals <- numeric(0); cols <- character(0)
          cust <- character(0)
          if (have_company) {
            labs <- c(labs, company_name()); vals <- c(vals, sv); cols <- c(cols, pal_accent)
            cust <- c(cust, NA_character_)
          }
          labs <- c(labs, "Overall"); vals <- c(vals, overall_v); cols <- c(cols, pal_mean)
          cust <- c(cust, NA_character_)
          labs <- c(labs, ind_display); vals <- c(vals, unname(ind_means)); cols <- c(cols, ind_pal)
          cust <- c(cust, ind_keys)
          txts <- vapply(vals, function(v) .format_metric(v, m), character(1))

          f <- plotly::plot_ly(
            source = "bl_plot",
            x = labs, y = vals, type = "bar",
            customdata = cust,
            marker = list(color = cols,
              line = list(color = "rgba(255,255,255,0.55)", width = 1)),
            text = txts, textposition = "outside",
            cliponaxis = FALSE,
            textfont = list(size = 10, color = "#3a1f1f"),
            hovertemplate = paste0("%{x}<br>", m_lab,
              ": %{text}<extra></extra>"))
          vmin <- min(c(0, vals), na.rm = TRUE)
          vmax <- max(c(0, vals), na.rm = TRUE)
          span <- max(vmax - vmin, .Machine$double.eps)
          plotly::layout(f,
            xaxis = list(title = "", tickangle = -25,
                         gridcolor = "rgba(0,0,0,0)",
                         categoryorder = "array",
                         categoryarray = labs),
            yaxis = list(title = bold(m_lab),
                         gridcolor = "rgba(127, 79, 79, 0.10)",
                         tickformat = ",",
                         exponentformat = "none",
                         separatethousands = TRUE,
                         range = c(vmin - (if (vmin < 0) span * 0.1 else 0),
                                   vmax + span * 0.22)),
            paper_bgcolor = plot_bg, plot_bgcolor = plot_bg,
            font = plot_font,
            margin = list(l = 55, r = 18, t = 30, b = 70),
            showlegend = FALSE)
        },
        "box" = {
          f <- plotly::plot_ly(
            source = "bl_plot",
            x = ind_disp_all_curr, y = data[[m]],
            customdata = data_industry_chr,
            type = "box", boxpoints = "outliers",
            marker = list(color = pal_line),
            fillcolor = pal_fill,
            line = list(color = pal_line),
            hoverinfo = "y", name = "All companies")
          ind <- as.character(co$industry_id); v <- co[[m]]
          if (length(ind) > 0L && !is.na(ind) && length(v) > 0L && is.finite(v)) {
            f <- plotly::add_markers(f,
              x = paste0("<b>", labels_per_level[[ind]], "</b>"), y = v,
              customdata = ind,
              marker = list(color = pal_accent, size = 12, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), " - ", m_lab,
                ": %{y}<extra></extra>"))
          }
          base_layout(f, "Industry", m_lab)
        },
        "violin" = {
          f <- plotly::plot_ly(
            source = "bl_plot",
            x = ind_disp_all_curr, y = data[[m]],
            customdata = data_industry_chr,
            type = "violin",
            box = list(visible = TRUE),
            meanline = list(visible = TRUE),
            line = list(color = pal_line),
            fillcolor = pal_fill,
            points = FALSE,
            hoverinfo = "y", name = "All companies")
          ind <- as.character(co$industry_id); v <- co[[m]]
          if (length(ind) > 0L && !is.na(ind) && length(v) > 0L && is.finite(v)) {
            f <- plotly::add_markers(f,
              x = paste0("<b>", labels_per_level[[ind]], "</b>"), y = v,
              customdata = ind,
              marker = list(color = pal_accent, size = 12, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), " - ", m_lab,
                ": %{y}<extra></extra>"))
          }
          base_layout(f, "Industry", m_lab)
        },
        "scatter" = {
          # Two-metric view (industry as color). NOT in the dbl-click
          # capture scope -- omits source/customdata.
          mx <- bl_metric_x() %||% "revenue"
          mx_lab <- .metric_label(mx)
          d_disp <- data_disp()
          f <- plotly::plot_ly()
          f <- plotly::add_markers(f, data = d_disp,
            x = stats::as.formula(paste0("~", mx)),
            y = stats::as.formula(paste0("~", m)),
            color = ~industry_label,
            marker = list(opacity = 0.55, size = 5,
              line = list(color = "rgba(255,255,255,0.4)", width = 0.4)),
            hovertemplate = paste0(mx_lab, ": %{x}<br>",
              m_lab, ": %{y}<extra></extra>"))
          xv <- co[[mx]]; yv <- co[[m]]
          if (length(xv) > 0L && is.finite(xv) && length(yv) > 0L && is.finite(yv)) {
            f <- plotly::add_markers(f,
              x = xv, y = yv,
              marker = list(color = pal_accent, size = 14, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), "<extra></extra>"))
          }
          plotly::layout(f,
            xaxis = list(title = bold(mx_lab),
                         gridcolor = "rgba(127, 79, 79, 0.10)",
                         tickformat = ",",
                         exponentformat = "none",
                         separatethousands = TRUE),
            yaxis = list(title = bold(m_lab),
                         gridcolor = "rgba(127, 79, 79, 0.10)",
                         tickformat = ",",
                         exponentformat = "none",
                         separatethousands = TRUE),
            paper_bgcolor = plot_bg, plot_bgcolor = plot_bg,
            font = plot_font,
            margin = list(l = 55, r = 18, t = 30, b = 50),
            legend = list(title = list(text = "<b>Industry</b>"),
                          bgcolor = "rgba(255,255,255,0.5)",
                          orientation = "v", x = 1.02, y = 1))
        },
        "stripind" = {
          f <- plotly::plot_ly(
            source = "bl_plot",
            x = ind_disp_all_curr, y = data[[m]],
            customdata = data_industry_chr,
            type = "scatter", mode = "markers",
            marker = list(color = pal_fill, size = 4, opacity = 0.55,
                          line = list(color = pal_line, width = 0.3)),
            hovertemplate = paste0("%{x}<br>", m_lab,
              ": %{y}<extra></extra>"),
            name = "Companies")
          ind <- as.character(co$industry_id); v <- co[[m]]
          if (length(ind) > 0L && !is.na(ind) && length(v) > 0L && is.finite(v)) {
            f <- plotly::add_markers(f,
              x = paste0("<b>", labels_per_level[[ind]], "</b>"), y = v,
              customdata = ind,
              marker = list(color = pal_accent, size = 16, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), " - ", m_lab,
                ": %{y}<extra></extra>"))
          }
          base_layout(f, "Industry", m_lab)
        },
        "dotind" = {
          ind_levels <- industries_avail
          stats_m <- get_metric_stats(m)
          mu <- stats_m$ind_means
          q1 <- stats_m$ind_q1
          q3 <- stats_m$ind_q3
          ind_disp <- paste0("<b>", labels_per_level[ind_levels], "</b>")
          mu_txt  <- vapply(mu, function(vv) .format_metric(vv, m), character(1))
          stems <- lapply(seq_along(ind_levels), function(k) list(
            type = "line",
            x0 = ind_disp[k], x1 = ind_disp[k],
            y0 = q1[k], y1 = q3[k],
            line = list(color = pal_line, width = 2)))
          f <- plotly::plot_ly(
            source = "bl_plot",
            x = ind_disp, y = mu,
            customdata = ind_levels,
            type = "scatter", mode = "markers",
            marker = list(color = pal_line, size = 12,
              line = list(color = "white", width = 1.5)),
            text = mu_txt,
            hovertemplate = paste0("%{x}<br>Industry mean ", m_lab,
              ": %{text}<extra></extra>"),
            name = "Industry mean (whiskers = middle 50%)")
          ind <- as.character(co$industry_id); v <- co[[m]]
          if (length(ind) > 0L && !is.na(ind) && length(v) > 0L && is.finite(v)) {
            f <- plotly::add_markers(f,
              x = paste0("<b>", labels_per_level[[ind]], "</b>"), y = v,
              customdata = ind,
              marker = list(color = pal_accent, size = 16, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), " - ", m_lab,
                ": %{y}<extra></extra>"))
          }
          plotly::layout(f,
            shapes = stems,
            xaxis = list(title = "", tickangle = -25,
                         gridcolor = "rgba(0,0,0,0)",
                         categoryorder = "array",
                         categoryarray = ind_disp),
            yaxis = list(title = bold(m_lab),
                         gridcolor = "rgba(127, 79, 79, 0.10)",
                         tickformat = ",",
                         exponentformat = "none",
                         separatethousands = TRUE),
            paper_bgcolor = plot_bg, plot_bgcolor = plot_bg,
            font = plot_font,
            margin = list(l = 55, r = 18, t = 30, b = 70),
            showlegend = FALSE)
        },
        "lollipopind" = {
          stats_m <- get_metric_stats(m)
          mu <- stats_m$ind_means
          ord <- order(unname(mu), decreasing = TRUE)
          mu  <- mu[ord]
          ind_levels_ord <- industries_avail[ord]
          ind_pal <- unname(colors_per_level[ind_levels_ord])
          ind_disp <- paste0("<b>", labels_per_level[ind_levels_ord], "</b>")
          mu_txt   <- vapply(mu, function(vv) .format_metric(vv, m), character(1))
          stems <- lapply(seq_along(mu), function(k) list(
            type = "line",
            x0 = ind_disp[k], x1 = ind_disp[k],
            y0 = 0, y1 = mu[k],
            line = list(color = ind_pal[k], width = 3)))
          f <- plotly::plot_ly(
            source = "bl_plot",
            x = ind_disp, y = mu,
            customdata = ind_levels_ord,
            type = "scatter", mode = "markers+text",
            marker = list(color = ind_pal, size = 14,
              line = list(color = "white", width = 1.5)),
            text = mu_txt,
            textposition = "top center",
            textfont = list(size = 10, color = "#3a1f1f"),
            hovertemplate = paste0("%{x}<br>Industry mean ", m_lab,
              ": %{text}<extra></extra>"),
            name = "Industry mean")
          ind <- as.character(co$industry_id); v <- co[[m]]
          if (length(ind) > 0L && !is.na(ind) && length(v) > 0L && is.finite(v)) {
            f <- plotly::add_markers(f,
              x = paste0("<b>", labels_per_level[[ind]], "</b>"), y = v,
              customdata = ind,
              marker = list(color = pal_accent, size = 16, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), " - ", m_lab,
                ": %{y}<extra></extra>"))
          }
          vmin <- min(c(0, mu, if (length(v) && is.finite(v)) v), na.rm = TRUE)
          vmax <- max(c(0, mu, if (length(v) && is.finite(v)) v), na.rm = TRUE)
          span <- max(vmax - vmin, .Machine$double.eps)
          plotly::layout(f,
            shapes = stems,
            xaxis = list(title = "", tickangle = -25,
                         gridcolor = "rgba(0,0,0,0)",
                         categoryorder = "array",
                         categoryarray = ind_disp),
            yaxis = list(title = bold(m_lab),
                         gridcolor = "rgba(127, 79, 79, 0.10)",
                         tickformat = ",",
                         exponentformat = "none",
                         separatethousands = TRUE,
                         range = c(vmin - (if (vmin < 0) span * 0.1 else 0),
                                   vmax + span * 0.18)),
            paper_bgcolor = plot_bg, plot_bgcolor = plot_bg,
            font = plot_font,
            margin = list(l = 55, r = 18, t = 30, b = 70),
            showlegend = FALSE)
        }
      )

      plotly::config(fig, displaylogo = FALSE,
        modeBarButtonsToRemove = c("lasso2d", "select2d"))
    })

    # -- Percentile table (bottom-right) --------------------------------
    output$percentile_table <- shiny::renderUI({
      co <- selected_company(); cmp <- comparison_data()
      means_vec <- comparison_means()
      metrics <- unname(.metric_choices())

      pct_class <- function(p) {
        if (is.na(p)) "pcl-na"
        else if (p >= 0.75) "pcl-high"
        else if (p >= 0.50) "pcl-above"
        else if (p >= 0.25) "pcl-below"
        else                "pcl-low"
      }

      rows_html <- vapply(metrics, function(m) {
        yv <- co[[m]]
        yval_str <- if (length(yv)==0L || !is.finite(yv)) "&mdash;" else .format_metric(yv, m)
        p <- if (length(yv)==0L || !is.finite(yv)) NA_real_
             else .percentile_rank(cmp[[m]], yv)
        p_str <- if (is.na(p)) "&mdash;" else scales::percent(p, accuracy = 0.1)
        p_pct <- if (is.na(p)) 0L else as.integer(round(p * 100))
        cls <- pct_class(p)
        gmean <- means_vec[[m]]
        gmean_str <- .format_metric(gmean, m)

        sprintf(
          paste0(
            '<tr>',
              '<td class="pt-name">%s</td>',
              '<td class="pt-yval">%s</td>',
              '<td class="pt-pct %s">',
                '<div class="pt-bar"><div class="pt-bar-fill" style="width:%d%%"></div></div>',
                '<span class="pt-pct-text">%s</span>',
              '</td>',
              '<td class="pt-mean">%s</td>',
            '</tr>'
          ),
          .metric_label(m), yval_str, cls, p_pct, p_str, gmean_str
        )
      }, character(1))

      htmltools::HTML(paste0(
        '<table class="pt-table">',
          '<thead><tr>',
            '<th class="pt-name">Metric</th>',
            '<th class="pt-yval">Your value</th>',
            '<th class="pt-pct">Percentile</th>',
            '<th class="pt-mean">Group mean</th>',
          '</tr></thead>',
          '<tbody>', paste(rows_html, collapse = ''), '</tbody>',
        '</table>'
      ))
    })

  })
}
