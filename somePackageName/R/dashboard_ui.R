.dashboard_ui <- function(data, app_title = "Company Health Dashboard") {

  numeric_choices_full <- .numeric_metric_choices(data)
  industries_avail <- sort(unique(as.character(data$industry_id)))
  industry_choices <- c("(none)" = "(none)", industries_avail)

  # ---- Pin #3 (S6) namespaces -----------------------------------------
  # Output IDs that moved into Shiny modules (.overview_tab_server,
  # .industry_tab_server, .data_tab_server) must be referenced here with
  # their module's namespace so the HTML output IDs match the module's
  # auto-namespaced output$xxx registrations. Sidebar KPI text outputs
  # and all input IDs stay top-level (unchanged).
  ns_overview <- shiny::NS("overview")
  ns_industry <- shiny::NS("industry")
  ns_data     <- shiny::NS("data")

  company_name_editor <- htmltools::tagList(
    htmltools::tags$div(
      id = "company_name_editable",
      class = "company-name-edit",
      contenteditable = "true",
      spellcheck = "false",
      role = "textbox",
      tabindex = "0",
      `aria-label` = "Company name. Double-click to edit.",
      title = "Double-click to edit",
      "Your Company"
    ),
    htmltools::tags$script(htmltools::HTML("
      (function() {
        function commit(el) {
          var v = (el.innerText || '').replace(/\\s+/g,' ').trim();
          if (!v) { v = 'Your Company'; el.innerText = v; }
          if (window.Shiny && Shiny.setInputValue) {
            Shiny.setInputValue('company_name', v, {priority: 'event'});
          }
        }
        $(document).on('blur', '#company_name_editable', function(){ commit(this); });
        $(document).on('keydown', '#company_name_editable', function(e){
          if (e.keyCode === 13 || e.keyCode === 27) { e.preventDefault(); this.blur(); }
        });
        $(document).on('dblclick', '#company_name_editable', function(){
          var range = document.createRange(); range.selectNodeContents(this);
          var sel = window.getSelection(); sel.removeAllRanges(); sel.addRange(range);
          this.focus();
        });
        $(document).on('shiny:connected', function(){
          var el = document.getElementById('company_name_editable');
          if (el) Shiny.setInputValue('company_name', (el.innerText||'').trim(), {priority:'event'});
          if (Shiny.addCustomMessageHandler) {
            Shiny.addCustomMessageHandler('set_company_name', function(name) {
              var el = document.getElementById('company_name_editable');
              if (el) {
                el.innerText = name;
                Shiny.setInputValue('company_name', name, {priority: 'event'});
              }
            });
          }
        });
      })();
    "))
  )

  # Action buttons live in the top tab strip, to the right of the Data tab.
  nav_action_buttons <- htmltools::tags$div(
    class = "nav-actions",
    shiny::actionButton("load_example",
      label = "Load example", icon = shiny::icon("dice"),
      class = "btn btn-sm btn-primary nav-action-btn"),
    shiny::actionButton("reset_inputs",
      label = "Reset", icon = shiny::icon("rotate-left"),
      class = "btn btn-sm btn-outline-secondary nav-action-btn")
  )

  # ---------------------------------------------------------------------
  # S1/S2 helpers - small, additive trigger components used inside the
  # accordion panels below. Each emits a focusable, screen-reader-friendly
  # icon button next to (or inside) an existing label or KPI row. NO
  # existing label text is removed; only annotation is added.
  # ---------------------------------------------------------------------

  # Inline tooltip beside an input label. Sourced one-sentence from the
  # behaviour of simulate_companies() in R/simulate_companies.R.
  with_tip <- function(label_text, tip_text) {
    htmltools::tagList(
      label_text, " ",
      bslib::tooltip(
        htmltools::tags$span(
          class = "sidebar-info-trigger",
          role = "button",
          tabindex = "0",
          `aria-label` = paste0("More info: ", label_text),
          bsicons::bs_icon("info-circle")
        ),
        tip_text,
        placement = "right"
      )
    )
  }

  # S2 - Multi-paragraph popover replacing the previous <small> caption
  # under the OLS-predicted industry rank row.
  ols_rank_explainer <- bslib::popover(
    htmltools::tags$span(
      class = "kpi-info-trigger",
      role = "button",
      tabindex = "0",
      `aria-label` = "How is the predicted industry rank computed?",
      bsicons::bs_icon("question-circle")
    ),
    title = "How the predicted industry rank is computed",
    htmltools::tags$p(
      "We fit an ordinary-least-squares regression over the simulated ",
      "company population using ", htmltools::tags$code("industry_ranking"),
      " as the outcome and the four headline KPIs as predictors:"
    ),
    htmltools::tags$ul(
      htmltools::tags$li(htmltools::tags$code("revenue_growth")),
      htmltools::tags$li(htmltools::tags$code("profit_margin")),
      htmltools::tags$li(htmltools::tags$code("customer_retention_rate")),
      htmltools::tags$li(htmltools::tags$code("customer_acquisition_cost"))
    ),
    htmltools::tags$p(
      "The fitted coefficients are then evaluated at your inputs (above) ",
      "to produce a predicted rank. The prediction only fires when at ",
      "least one of the four KPIs is filled in - missing inputs are ",
      "treated as the simulated population median."
    ),
    placement = "right"
  )

  sidebar_content <- bslib::sidebar(
    width = 320,
    open  = "always",
    title = company_name_editor,

    bslib::accordion(
      id = "input_accordion",
      open = FALSE,
      multiple = TRUE,

      bslib::accordion_panel(
        title = "Demographics", value = "demo_panel",
        icon  = bsicons::bs_icon("buildings"),
        shiny::selectInput("industry_id",
          with_tip("Industry",
            "Industry assignment for your company. Choose '(none)' to compare against the full simulated population."),
          choices = industry_choices, selected = "(none)"),
        shiny::sliderInput("workplace_culture_score",
          with_tip("Workplace culture (1-7)",
            "Integer 1-7 score for company culture. Higher values reduce churn and lift remote work in the simulator."),
          min = 1, max = 7, value = 1, step = 1),
        shiny::numericInput("company_size",
          with_tip("Headcount",
            "Number of employees. In the simulator, larger sizes drive more departments and more revenue at fixed industry."),
          value = NA, min = 1, step = 100),
        shiny::numericInput("number_of_departments",
          with_tip("Number of departments",
            "Count of departments. Sampled in the simulator from a Poisson with rate scaled by company size."),
          value = NA, min = 1, step = 1),
        shiny::sliderInput("proportion_remote_work",
          with_tip("Proportion remote work",
            "Share of staff working remotely, in [0, 1]. Simulator clamps to that range."),
          min = 0, max = 1, value = 0, step = 0.01)
      ),

      bslib::accordion_panel(
        title = "Financials", value = "fin_panel",
        icon  = bsicons::bs_icon("currency-dollar"),
        shiny::numericInput("revenue",
          with_tip("Revenue",
            "Annual revenue in dollars. Simulator samples from a negative-binomial scaled by industry, size, culture and remote-work share."),
          value = NA, min = 0, step = 1e5),
        shiny::numericInput("operating_costs",
          with_tip("Operating costs",
            "Annual operating costs in dollars. Drives the derived profit margin (clamped to [-1, 1])."),
          value = NA, min = 0, step = 1e5),
        shiny::numericInput("average_salary",
          with_tip("Average salary",
            "Mean salary across the workforce, in dollars per year. Negative-binomial in the simulator, scaled by industry rank and culture."),
          value = NA, min = 0, step = 1000),
        htmltools::tags$small(class = "d-block text-muted",
          "Profit margin can be entered directly in the KPI panel; otherwise it is derived from revenue / operating costs.")
      ),

      bslib::accordion_panel(
        title = "Customer", value = "cust_panel",
        icon  = bsicons::bs_icon("people-fill"),
        shiny::sliderInput("churn_rate",
          with_tip("Churn rate",
            "Fraction of customers lost per year, in [0, 1]. Customer retention rate is derived as 1 - churn_rate (clamped to [0, 1])."),
          min = 0, max = 1, value = 0, step = 0.005),
        htmltools::tags$small(class = "d-block text-muted",
          "Retention rate is derived from churn rate.")
      ),

      bslib::accordion_panel(
        title = "KPI", value = "kpi_panel",
        icon  = bsicons::bs_icon("graph-up-arrow"),
        shiny::numericInput("revenue_growth",
          with_tip("Revenue growth (0.05 = 5%)",
            "Year-over-year revenue growth as a fraction. Simulator draws from a normal centred at 4% plus elasticity terms."),
          value = NA, step = 0.01),
        shiny::numericInput("profit_margin",
          with_tip("Profit margin (0.10 = 10%) - optional",
            "Profit margin as a fraction. Optional override; otherwise derived as (revenue - operating_costs) / revenue, clamped to [-1, 1]."),
          value = NA, step = 0.01),
        shiny::numericInput("customer_acquisition_cost",
          with_tip("Customer acquisition cost",
            "Average cost in dollars to acquire one customer. Simulator scales it by churn, retention, industry and size."),
          value = NA, min = 0, step = 10),
        htmltools::tags$div(
          class = "derived-kpi-block",
          htmltools::tags$div(
            class = "derived-kpi-row",
            htmltools::tags$span(class = "derived-kpi-label", "Profit margin (effective)"),
            htmltools::tags$span(class = "derived-kpi-value",
              shiny::textOutput("kpi_profit_margin_inline", inline = TRUE))),
          htmltools::tags$div(
            class = "derived-kpi-row",
            htmltools::tags$span(class = "derived-kpi-label", "Customer retention rate"),
            htmltools::tags$span(class = "derived-kpi-value",
              shiny::textOutput("kpi_retention_inline", inline = TRUE))),
          htmltools::tags$div(
            class = "derived-kpi-row",
            htmltools::tags$span(class = "derived-kpi-label",
              "Predicted industry rank ", ols_rank_explainer),
            htmltools::tags$span(class = "derived-kpi-value",
              shiny::textOutput("kpi_predicted_rank_inline", inline = TRUE)))
        )
      ),

      bslib::accordion_panel(
        title = "Example targeting", value = "gen_panel",
        icon  = bsicons::bs_icon("dice-5"),
        htmltools::tags$small(class = "d-block text-muted mb-2",
          "Restrict the 'Load example' sample. (Any) means no constraint."),
        shiny::selectInput("gen_industry",
          with_tip("Industry",
            "Sample only companies in this industry. Leave on '(any)' to draw from all industries."),
          choices = c("(any)" = "", industries_avail),
          selected = ""),
        shiny::selectInput("gen_metric",
          with_tip("Metric",
            "Pick the metric to bucket on. Combined with the bucket below."),
          choices = c("(any)" = "", numeric_choices_full),
          selected = ""),
        shiny::selectInput("gen_bucket",
          with_tip("Bucket",
            "Restrict the sample to a percentile bucket of the chosen metric within the chosen industry."),
          choices = c(
            "(any)"      = "any",
            "Top 10%"    = "top10",
            "Top 25%"    = "top25",
            "Median"     = "median",
            "Bottom 25%" = "bot25",
            "Bottom 10%" = "bot10"),
          selected = "any")
      ),

      bslib::accordion_panel(
        title = "Comparison group", value = "compare_panel",
        icon  = bsicons::bs_icon("sliders"),
        shiny::radioButtons("comparison_group", NULL,
          choices = c("All companies" = "all",
                      "Same industry" = "industry"),
          selected = "all")
      )
    )
  )

  pop_btn <- function(icon, label) {
    htmltools::tags$button(
      type = "button",
      class = "btn card-header-btn",
      bsicons::bs_icon(icon),
      htmltools::tags$span(class = "ch-btn-label", label),
      bsicons::bs_icon("chevron-down", class = "ch-btn-caret")
    )
  }

  metric_popover <- function(input_id, default_metric, header_label = "Metric") {
    bslib::popover(
      pop_btn("sliders", header_label),
      title = "Comparison metric",
      shiny::radioButtons(input_id, label = NULL,
        choices = numeric_choices_full,
        selected = default_metric),
      placement = "bottom",
      options = list(customClass = "ch-popover")
    )
  }

  plot_type_popover_top <- function(input_id, default_pt) {
    bslib::popover(
      pop_btn("bar-chart-line", "Plot"),
      title = "Plot type",
      shiny::radioButtons(input_id, label = NULL,
        choices = c(
          "Histogram"          = "hist",
          "Box plot"           = "box",
          "Density"            = "density",
          "Frequency polygon"  = "freqpoly",
          "Scatter"            = "scatter",
          # New 2026-05-03 batch:
          "ECDF (rarity)"      = "ecdf",
          "Lollipop (you vs typical)" = "lollipop",
          "Strip"              = "strip",
          "Quartile dot"       = "dot"),
        selected = default_pt),
      placement = "bottom",
      options = list(customClass = "ch-popover")
    )
  }

  plot_type_popover_bl <- function(input_id, default_pt) {
    bslib::popover(
      pop_btn("bar-chart-line", "Plot"),
      title = "Plot type",
      shiny::radioButtons(input_id, label = NULL,
        choices = c(
          "Bar"                = "bar",
          "Box by industry"    = "box",
          "Violin by industry" = "violin",
          "Half-violin / half-box"  = "halfviolin",
          "Scatter"            = "scatter",
          # New 2026-05-03 batch:
          "Strip by industry"     = "stripind",
          "Dot by industry"       = "dotind",
          "Lollipop by industry"  = "lollipopind",
          "Small multiples"       = "smallmult"),
        selected = default_pt),
      placement = "bottom",
      options = list(customClass = "ch-popover")
    )
  }

  plot_type_popover_industry <- function(input_id, default_pt) {
    bslib::popover(
      pop_btn("bar-chart-line", "Plot"),
      title = "Plot type",
      shiny::radioButtons(input_id, label = NULL,
        choices = c(
          "Scatter (coloured by industry)" = "scatter",
          "Bubble (size = headcount)"      = "bubble",
          "Hexbin (density grid)"          = "hexbin",
          "2D density (contour)"           = "density2d"),
        selected = default_pt),
      placement = "bottom",
      options = list(customClass = "ch-popover")
    )
  }

  cond_inline <- function(cond, ...) {
    htmltools::tags$div(class = "ch-cond-slot",
      shiny::conditionalPanel(condition = cond, ...)
    )
  }

  top_right_header <- bslib::card_header(
    class = "d-flex align-items-center justify-content-between gap-2 ch-row",
    htmltools::tags$span(class = "ch-title flex-grow-1 text-truncate",
      shiny::textOutput(ns_overview("dist_card_title"), inline = TRUE)),
    htmltools::tags$div(class = "ch-actions d-inline-flex align-items-center gap-1 flex-shrink-0",
      metric_popover("tr_metric", "profit_margin", "X"),
      cond_inline("input.tr_plot_type == 'scatter'",
        metric_popover("tr_metric_y", "revenue", "Y")
      ),
      plot_type_popover_top("tr_plot_type", "hist")
    )
  )

  bottom_left_header <- bslib::card_header(
    class = "d-flex align-items-center justify-content-between gap-2 ch-row",
    htmltools::tags$span(class = "ch-title flex-grow-1 text-truncate",
      "Industry breakdown"),
    htmltools::tags$div(class = "ch-actions d-inline-flex align-items-center gap-1 flex-shrink-0",
      metric_popover("bl_metric", "profit_margin", "Y"),
      cond_inline("input.bl_plot_type == 'scatter'",
        metric_popover("bl_metric_x", "revenue", "X")
      ),
      plot_type_popover_bl("bl_plot_type", "halfviolin")
    )
  )

  overview_tab <- bslib::nav_panel(
    title = "Overview",
    icon  = bsicons::bs_icon("speedometer2"),
    bslib::layout_columns(
      col_widths = c(4, 8), row_heights = "470px",
      gap = "0.4rem", fill = FALSE,
      bslib::card(full_screen = TRUE, height = "470px",
        bslib::card_header("Company Profile"),
        bslib::card_body(class = "no-scroll-body",
                         shiny::uiOutput(ns_overview("company_profile_html")))),
      bslib::card(full_screen = TRUE, height = "470px",
        top_right_header,
        bslib::card_body(class = "no-scroll-body",
                         plotly::plotlyOutput(ns_overview("top_right_plot"),
                                              height = "395px")))
    ),
    bslib::layout_columns(
      col_widths = c(6, 6), row_heights = "395px",
      gap = "0.4rem", fill = FALSE,
      bslib::card(full_screen = TRUE, height = "395px",
        bottom_left_header,
        bslib::card_body(class = "no-scroll-body",
                         shiny::uiOutput(ns_overview("bl_plot_container"),
                                         class = "bl-plot-slot"))),
      bslib::card(full_screen = TRUE, height = "395px",
        bslib::card_header("Percentile summary across all metrics"),
        bslib::card_body(class = "percentile-card-body no-scroll-body",
                         shiny::uiOutput(ns_overview("percentile_table"))))
    )
  )

  industry_tab <- bslib::nav_panel(
    title = "Industry view",
    icon  = bsicons::bs_icon("diagram-3-fill"),
    bslib::layout_columns(
      col_widths = c(6, 6), row_heights = "490px",
      gap = "0.4rem", fill = FALSE,
      bslib::card(full_screen = TRUE, height = "490px",
        bslib::card_header("Industry distribution of selected metric"),
        bslib::card_body(class = "no-scroll-body",
                         plotly::plotlyOutput(ns_industry("industry_box"),
                                              height = "418px"))),
      bslib::card(full_screen = TRUE, height = "490px",
        bslib::card_header(
          class = "d-flex align-items-center justify-content-between gap-2 ch-row",
          htmltools::tags$span(class = "ch-title flex-grow-1 text-truncate",
            "Two-metric view (your company shown as star)"),
          htmltools::tags$div(
            class = "ch-actions d-inline-flex align-items-center gap-1 flex-shrink-0",
            plot_type_popover_industry("scatter_plot_type", "scatter"))),
        bslib::card_body(class = "no-scroll-body",
          shiny::fluidRow(
            shiny::column(6, shiny::selectInput("scatter_x", "X axis",
              choices = numeric_choices_full, selected = "revenue")),
            shiny::column(6, shiny::selectInput("scatter_y", "Y axis",
              choices = numeric_choices_full, selected = "profit_margin"))
          ),
          plotly::plotlyOutput(ns_industry("scatter_plot"), height = "346px")))
    )
  )

  data_tab <- bslib::nav_panel(
    title = "Data",
    icon  = bsicons::bs_icon("table"),
    bslib::card(full_screen = TRUE, height = "600px",
      bslib::card_header("Simulated company dataset",
        htmltools::tags$span(class = "metric-chip",
          shiny::textOutput(ns_data("data_n_chip"), inline = TRUE))),
      bslib::card_body(class = "no-scroll-body",
                       DT::DTOutput(ns_data("company_table"))))
  )

  bslib::page_sidebar(
    # App / company brand rendered top-left in bold via the navbar.
    title = htmltools::tags$strong(class = "app-brand", app_title),
    theme = .dashboard_bs_theme(),
    window_title = app_title,
    fillable = FALSE,
    padding = 0,
    # Page-level CSS now lives inside bs_add_rules() in .dashboard_bs_theme()
    # (see R/dashboard_theme.R, S5). No <style> injection needed here.
    sidebar = sidebar_content,
    bslib::navset_card_underline(
      id = "main_tabs",
      overview_tab, industry_tab, data_tab,
      bslib::nav_spacer(),
      bslib::nav_item(nav_action_buttons)
    )
  )
}
