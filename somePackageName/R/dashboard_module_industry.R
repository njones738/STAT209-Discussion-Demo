# Industry-tab module — server side.
# Pin #3 (S6) refactor — see roles/training/04_shiny_modules.md.
# 2026-05-05 update: industry display labels and the data_disp scatter
# helper are now reactive accessors so user-set name/color overrides
# from the dbl-click popup propagate. industry_box carries
# `source = "industry_box"` and `customdata = data_industry_chr` so the
# parent server can pick up dbl-click events on that plot too.

#' @noRd
.industry_tab_server <- function(id, shared) {
  shiny::moduleServer(id, function(input, output, session) {

    # -- Local aliases --------------------------------------------------
    data              <- shared$data
    data_industry_chr <- shared$data_industry_chr
    base_layout       <- shared$base_layout
    bold              <- shared$bold

    pal_fill   <- shared$pal_fill
    pal_line   <- shared$pal_line
    pal_accent <- shared$pal_accent
    plot_bg    <- shared$plot_bg
    plot_font  <- shared$plot_font

    selected_company  <- shared$selected_company
    company_name      <- shared$company_name

    # Reactive accessors (override-aware).
    ind_disp_all     <- shared$ind_disp_all
    data_disp        <- shared$data_disp
    ind_label_levels <- shared$ind_label_levels

    tr_metric         <- shared$tr_metric
    scatter_x         <- shared$scatter_x
    scatter_y         <- shared$scatter_y
    scatter_plot_type <- shared$scatter_plot_type

    # -- Industry distribution box plot ---------------------------------
    output$industry_box <- plotly::renderPlotly({
      m <- tr_metric() %||% "profit_margin"
      co <- selected_company()
      m_lab <- .metric_label(m)
      x_disp <- ind_disp_all()
      labels_per_level <- ind_label_levels()
      fig <- plotly::plot_ly(
        source = "industry_box",
        x = x_disp,
        y = data[[m]],
        customdata = data_industry_chr,
        type = "box", boxpoints = "outliers",
        marker = list(color = pal_line),
        fillcolor = pal_fill,
        line = list(color = pal_line),
        hoverinfo = "y", name = "All companies")
      ind <- as.character(co$industry_id); v <- co[[m]]
      if (length(ind) > 0L && !is.na(ind) && length(v) > 0L && is.finite(v)) {
        fig <- plotly::add_markers(fig,
          x = labels_per_level[[ind]], y = v,
          customdata = ind,
          marker = list(color = pal_accent, size = 13, symbol = "star",
            line = list(color = "white", width = 2)),
          name = company_name(),
          hovertemplate = paste0(company_name(), " - ", m_lab,
            ": %{y}<extra></extra>"))
      }
      base_layout(fig, "Industry", m_lab)
    })

    # -- Two-metric scatter / bubble / hexbin / 2d-density --------------
    # Not in the dbl-click capture scope per the user's choice, so no
    # source / customdata bindings here.
    output$scatter_plot <- plotly::renderPlotly({
      shiny::req(scatter_x(), scatter_y())
      pt <- scatter_plot_type() %||% "scatter"
      co <- selected_company()
      sx <- scatter_x(); sy <- scatter_y()
      x_lab <- .metric_label(sx)
      y_lab <- .metric_label(sy)
      xv <- co[[sx]]; yv <- co[[sy]]
      have_company <- length(xv) > 0L && is.finite(xv) &&
                      length(yv) > 0L && is.finite(yv)
      d_disp <- data_disp()

      fig <- switch(pt,
        "scatter" = {
          f <- plotly::plot_ly()
          f <- plotly::add_markers(f, data = d_disp,
            x = stats::as.formula(paste0("~", sx)),
            y = stats::as.formula(paste0("~", sy)),
            color = ~industry_label,
            marker = list(opacity = 0.55, size = 5,
              line = list(color = "rgba(255,255,255,0.4)", width = 0.4)),
            hovertemplate = paste0(x_lab, ": %{x}<br>",
              y_lab, ": %{y}<extra></extra>"))
          if (have_company) {
            f <- plotly::add_markers(f, x = xv, y = yv,
              marker = list(color = pal_accent, size = 14, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), "<extra></extra>"))
          }
          f
        },
        "bubble" = {
          d_b <- d_disp
          sz <- as.numeric(d_b$company_size)
          sz <- sz[is.finite(sz)]
          smin <- if (length(sz)) min(sz) else 1
          smax <- if (length(sz)) max(sz) else 1
          d_b$.bubble_size <- {
            v <- as.numeric(d_b$company_size)
            v <- ifelse(is.finite(v), v, smin)
            scaled <- 4 + 18 * (v - smin) / max(smax - smin, 1)
            scaled
          }
          f <- plotly::plot_ly()
          f <- plotly::add_markers(f, data = d_b,
            x = stats::as.formula(paste0("~", sx)),
            y = stats::as.formula(paste0("~", sy)),
            color = ~industry_label,
            size = ~.bubble_size, sizes = c(4, 22),
            marker = list(opacity = 0.5, sizemode = "diameter",
              line = list(color = "rgba(255,255,255,0.4)", width = 0.4)),
            hovertemplate = paste0(x_lab, ": %{x}<br>",
              y_lab, ": %{y}<br>Headcount: %{marker.size}<extra></extra>"))
          if (have_company) {
            f <- plotly::add_markers(f, x = xv, y = yv,
              marker = list(color = pal_accent, size = 18, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), "<extra></extra>"))
          }
          f
        },
        "hexbin" = {
          f <- plotly::plot_ly(data = d_disp,
            x = stats::as.formula(paste0("~", sx)),
            y = stats::as.formula(paste0("~", sy)),
            type = "histogram2d",
            colorscale = list(
              c(0,    "rgba(245, 212, 208, 0.20)"),
              c(0.25, "rgba(232, 180, 176, 0.55)"),
              c(0.50, "rgba(192, 133, 133, 0.80)"),
              c(1,    "rgba(127, 79, 79, 0.95)")),
            nbinsx = 36, nbinsy = 30,
            colorbar = list(
              title = list(text = "<b>Companies</b>", side = "right"),
              tickformat = ",",
              exponentformat = "none",
              separatethousands = TRUE),
            hovertemplate = paste0(x_lab, ": %{x}<br>",
              y_lab, ": %{y}<br>Companies: %{z}<extra></extra>"))
          if (have_company) {
            f <- plotly::add_markers(f, x = xv, y = yv,
              marker = list(color = pal_accent, size = 14, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), "<extra></extra>"))
          }
          f
        },
        "density2d" = {
          f <- plotly::plot_ly(data = d_disp,
            x = stats::as.formula(paste0("~", sx)),
            y = stats::as.formula(paste0("~", sy)),
            type = "histogram2dcontour",
            colorscale = list(
              c(0,    "rgba(245, 212, 208, 0.05)"),
              c(0.50, "rgba(216, 167, 167, 0.55)"),
              c(1,    "rgba(127, 79, 79, 0.95)")),
            ncontours = 14,
            contours = list(coloring = "heatmap", showlines = FALSE),
            colorbar = list(
              title = list(text = "<b>Density</b>", side = "right"),
              tickformat = ",",
              exponentformat = "none"),
            hovertemplate = paste0(x_lab, ": %{x}<br>",
              y_lab, ": %{y}<br>Density: %{z}<extra></extra>"))
          if (have_company) {
            f <- plotly::add_markers(f, x = xv, y = yv,
              marker = list(color = pal_accent, size = 14, symbol = "star",
                line = list(color = "white", width = 2)),
              name = company_name(),
              hovertemplate = paste0(company_name(), "<extra></extra>"))
          }
          f
        }
      )

      plotly::layout(fig,
        xaxis = list(title = bold(x_lab),
                     gridcolor = "rgba(127, 79, 79, 0.10)",
                     tickformat = ",",
                     exponentformat = "none",
                     separatethousands = TRUE),
        yaxis = list(title = bold(y_lab),
                     gridcolor = "rgba(127, 79, 79, 0.10)",
                     tickformat = ",",
                     exponentformat = "none",
                     separatethousands = TRUE),
        paper_bgcolor = plot_bg, plot_bgcolor = plot_bg,
        font = plot_font,
        margin = list(l = 55, r = 18, t = 28, b = 50),
        legend = list(title = list(text = "<b>Industry</b>"),
                      bgcolor = "rgba(255,255,255,0.5)"))
    })

  })
}
