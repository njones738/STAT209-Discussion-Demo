NULL

# ---------------------------------------------------------------------------
# Theming pipeline
#
# After the 2026-05-03 modernization batch, all theme work flows through one
# bs_theme() chain:
#
#   bs_theme(...)                <-- semantic colors, fonts, font-size-base (S4)
#     |> bs_add_variables(...)   <-- rose + percentile palettes as Sass tokens (S3)
#     |> bs_add_rules(...)       <-- the page-level CSS, Sass-aware (S5)
#
# .dashboard_css() is retained as a thin shim that returns "" so any caller
# that still injects it into <head> is a no-op. The UI now picks up CSS
# directly from the theme, no <style> tag needed.
# ---------------------------------------------------------------------------

.dashboard_bs_theme <- function() {
  bslib::bs_theme(
    version    = 5,
    bootswatch = NULL,
    # S7 - bg deepened from rose-100 (#fbeeec) to rose-300 (#e8b4b0) so the
    # whole page reads as a richer rose instead of a near-cream.
    bg         = "#e8b4b0",
    fg         = "#3a1f1f",
    primary    = "#b56b6b",
    secondary  = "#7f4f4f",
    success    = "#7a9b7e",
    info       = "#9aa9c9",
    warning    = "#d9a05b",
    danger     = "#b65454",
    base_font  = bslib::font_google("Inter", local = FALSE),
    heading_font = bslib::font_google("Inter", local = FALSE),
    # S4 - font scaling lives in the theme now (was: html, body { font-size: 90%; }).
    "font-size-base"     = "0.9rem",
    "border-radius"      = "10px",
    "card-border-radius" = "14px",
    "card-spacer-y"      = "0.65rem",
    "card-spacer-x"      = "0.85rem"
  ) |>
    # S3 - promote the rose + percentile palettes into Sass.
    # bslib emits these as Sass variables ($rose-500 ...). The :root rule
    # below in bs_add_rules() re-publishes them under the legacy
    # --rose-500 / --pcl-* CSS custom property names so existing
    # var(--rose-XXX) / var(--pcl-XXX) references in the rest of the code
    # (and downstream callers) keep resolving without any change.
    bslib::bs_add_variables(
      "rose-50"   = "#fdf3f2",
      "rose-100"  = "#fbeeec",
      "rose-200"  = "#f5d4d0",
      "rose-300"  = "#e8b4b0",
      "rose-400"  = "#d8a7a7",
      "rose-500"  = "#c08585",
      "rose-600"  = "#b56b6b",
      "rose-700"  = "#7f4f4f",
      "rose-800"  = "#4a2a2a",
      "rose-900"  = "#3a1f1f",
      "pcl-high"  = "#7a9b7e",
      "pcl-above" = "#9aa9c9",
      "pcl-below" = "#d9a05b",
      "pcl-low"   = "#b65454",
      .where = "declarations"
    ) |>
    # S5 - page-level CSS now lives inside bs_add_rules() so it travels
    # with the theme. Body is interpreted as Sass; the :root block reads
    # from the Sass tokens defined above so the palette is tunable from
    # one place.
    bslib::bs_add_rules(.dashboard_css_rules())
}

# ---------------------------------------------------------------------------
# .dashboard_css_rules() - the Sass body added via bs_add_rules().
# Same content that previously lived in .dashboard_css(), with two changes:
#   * The :root rule reads from the Sass tokens defined above (S3).
#   * The "html, body { font-size: 90%; }" rule has been removed (S4).
# ---------------------------------------------------------------------------

.dashboard_css_rules <- function() {
'
:root {
  --rose-50:  #{$rose-50};
  --rose-100: #{$rose-100};
  --rose-200: #{$rose-200};
  --rose-300: #{$rose-300};
  --rose-400: #{$rose-400};
  --rose-500: #{$rose-500};
  --rose-600: #{$rose-600};
  --rose-700: #{$rose-700};
  --rose-800: #{$rose-800};
  --rose-900: #{$rose-900};

  /* S7 - plot-bg dropped from 0.82 to 0.20 so plot content is no longer
     washed out by a heavy white film. The card behind the plot still
     reads as a soft cream because of --panel-body-bg. */
  --plot-bg:        rgba(255, 255, 255, 0.20);
  --panel-body-bg:  rgba(255, 255, 255, 0.42);
  --panel-head-bg:  rgba(127, 79, 79, 0.22);

  --glass-border: rgba(255, 255, 255, 0.62);
  --glass-shadow: 0 4px 18px 0 rgba(127, 79, 79, 0.18);

  --radius-sm: 8px;
  --radius-md: 10px;
  --radius-lg: 14px;

  --pcl-high:  #{$pcl-high};
  --pcl-above: #{$pcl-above};
  --pcl-below: #{$pcl-below};
  --pcl-low:   #{$pcl-low};
}

html, body {
  /* S7 - background gradient shifted ~2 steps deeper into the rose palette
     (was rose-50/100/200 anchors; now rose-300/400/500). Same composition
     and angles - just darker tones. */
  background:
    radial-gradient(1200px 800px at 12% -10%, #d8a7a7 0%, transparent 60%),
    radial-gradient(900px 700px at 95% 110%, #c08585 0%, transparent 55%),
    linear-gradient(135deg, #e8b4b0 0%, #d8a7a7 40%, #c08585 100%);
  background-attachment: fixed;
  color: var(--rose-900);
  font-feature-settings: "ss01", "cv11";
  letter-spacing: -0.005em;
  margin: 0 !important;
  padding: 0 !important;
  overflow-x: hidden;
}

/* ---- Slim top navbar showing the app brand on the top-left ---- */
.navbar,
.bslib-page-sidebar > .navbar,
nav.navbar.navbar-static-top,
nav.navbar {
  display: flex !important;
  justify-content: flex-start !important;
  align-items: center !important;
  min-height: 0 !important;
  padding: 0.35rem 0.75rem !important;
  margin: 0 !important;
  border: 0 !important;
  background: rgba(255, 255, 255, 0.55) !important;
  backdrop-filter: blur(10px) saturate(135%);
  -webkit-backdrop-filter: blur(10px) saturate(135%);
  border-bottom: 1px solid rgba(127, 79, 79, 0.12) !important;
  box-shadow: 0 2px 10px rgba(127, 79, 79, 0.06) !important;
}
.navbar .navbar-brand,
.navbar .container-fluid > .navbar-brand,
.navbar > .container-fluid {
  margin: 0 !important;
  padding: 0 !important;
  font-weight: 700 !important;
}
.app-brand,
.navbar strong.app-brand {
  font-weight: 800 !important;
  color: var(--rose-900) !important;
  font-size: 1rem;
  letter-spacing: -0.01em;
  padding: 0;
  margin: 0;
}
.bslib-page-sidebar,
.html-fill-container.bslib-page-fill,
.html-fill-container {
  padding: 0 !important; margin: 0 !important;
}
.bslib-page-sidebar > .bslib-sidebar-layout,
.bslib-sidebar-layout {
  margin: 0 !important;
  padding: 0 !important;
  --_padding: 0 !important;
}
.bslib-sidebar-layout .main {
  padding: 0.4rem 0.5rem !important;
}
.tab-content {
  padding: 0 !important;
  margin-top: 0.25rem !important;
}
.shiny-html-output, .shiny-bound-output {
  margin: 0;
}

/* ---------- Glass cards ---------- */
.card,
.bslib-value-box,
.bslib-card {
  background: var(--panel-body-bg) !important;
  backdrop-filter: blur(10px) saturate(135%);
  -webkit-backdrop-filter: blur(10px) saturate(135%);
  border: 1px solid var(--glass-border) !important;
  border-radius: var(--radius-lg) !important;
  box-shadow: var(--glass-shadow) !important;
  transition: box-shadow 160ms ease;
}
.card:hover, .bslib-card:hover {
  box-shadow: 0 8px 26px 0 rgba(127, 79, 79, 0.14) !important;
}

/* Card body: tight padding + invisible scrollbars (content is sized to fit) */
.card-body, .bslib-card-body {
  padding: 0.55rem 0.75rem !important;
}
.no-scroll-body,
.card-body.no-scroll-body,
.bslib-card-body.no-scroll-body {
  overflow: hidden !important;
}
.no-scroll-body::-webkit-scrollbar,
.card-body::-webkit-scrollbar,
.bslib-card-body::-webkit-scrollbar { width: 0 !important; height: 0 !important; }
.no-scroll-body, .card-body, .bslib-card-body {
  scrollbar-width: none !important;
  -ms-overflow-style: none !important;
}

/* Card headers --------------------------------------------- */
.card-header,
.bslib-card-header,
.card > .card-header {
  background: var(--panel-head-bg) !important;
  border-bottom: 1px solid rgba(127, 79, 79, 0.14) !important;
  padding: 0.4rem 0.75rem !important;
  font-weight: 700;
  font-size: 0.86rem;
  color: var(--rose-900);
  letter-spacing: -0.005em;
  min-height: 0 !important;
}
/* Force ch-row card-header into single-row flex (title left, actions right) */
.ch-row {
  display: flex !important;
  flex-direction: row !important;
  align-items: center !important;
  flex-wrap: nowrap !important;
}
.ch-title {
  font-weight: 700;
  color: var(--rose-900);
  white-space: nowrap;
  overflow: hidden;
  text-overflow: ellipsis;
  min-width: 0;
}
.ch-actions { gap: 0.25rem !important; }
.ch-cond-slot { display: inline-flex; align-items: center; }
.ch-cond-slot > div[data-display-if],
.ch-cond-slot > .shiny-html-output {
  display: inline-flex;
  align-items: center;
}

/* Pill buttons inside card headers */
.card-header-btn {
  display: inline-flex;
  align-items: center;
  gap: 0.28rem;
  padding: 0.16rem 0.5rem !important;
  font-size: 0.7rem;
  font-weight: 600;
  color: var(--rose-700) !important;
  background: rgba(255, 255, 255, 0.65) !important;
  border: 1px solid rgba(127, 79, 79, 0.18) !important;
  border-radius: 999px !important;
  cursor: pointer;
  line-height: 1.05;
  letter-spacing: -0.005em;
  transition: background 120ms ease, color 120ms ease, border-color 120ms ease;
}
.card-header-btn:hover {
  background: rgba(255, 255, 255, 0.92) !important;
  color: var(--rose-900) !important;
  border-color: rgba(127, 79, 79, 0.30) !important;
}
.card-header-btn .bi { font-size: 0.78rem; color: var(--rose-700); }
.card-header-btn .ch-btn-caret { font-size: 0.62rem; opacity: 0.65; }
.card-header-btn .ch-btn-label { font-size: 0.7rem; }

/* Sidebar info-tooltip + popover triggers (S1, S2) */
.sidebar-info-trigger,
.kpi-info-trigger {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  width: 1.05em;
  height: 1.05em;
  margin-left: 0.25rem;
  padding: 0;
  border: 0;
  background: transparent;
  color: var(--rose-700);
  border-radius: 999px;
  cursor: help;
  vertical-align: -0.05em;
  line-height: 1;
  transition: color 120ms ease, background 120ms ease;
}
.sidebar-info-trigger:hover,
.sidebar-info-trigger:focus-visible,
.kpi-info-trigger:hover,
.kpi-info-trigger:focus-visible {
  color: var(--rose-900);
  background: rgba(216, 167, 167, 0.30);
  outline: none;
}
.sidebar-info-trigger .bi,
.kpi-info-trigger .bi { font-size: 0.78em; }

/* Popover styling */
.popover {
  --bs-popover-bg: rgba(255, 255, 255, 0.96);
  --bs-popover-border-color: rgba(127, 79, 79, 0.18);
  --bs-popover-header-bg: var(--panel-head-bg);
  --bs-popover-header-color: var(--rose-900);
  --bs-popover-body-color: var(--rose-900);
  border-radius: var(--radius-md) !important;
  box-shadow: 0 12px 40px rgba(127, 79, 79, 0.20) !important;
  font-size: 0.82rem;
  max-width: 320px;
}
.popover .popover-header {
  font-weight: 700;
  font-size: 0.78rem;
  letter-spacing: 0.02em;
  border-bottom: 1px solid rgba(127, 79, 79, 0.12);
}
.popover .popover-body {
  padding: 0.55rem 0.7rem;
  max-height: 320px;
  overflow-y: auto;
}
.popover .form-check {
  padding: 0.18rem 0 0.18rem 1.6rem;
  margin-bottom: 0;
}
.popover .form-check + .form-check { border-top: 1px dashed rgba(127, 79, 79, 0.10); }
.popover .form-check-label { font-size: 0.82rem; }

/* Plot canvas: lightest layer */
.plotly .main-svg { background: var(--plot-bg) !important; }
.js-plotly-plot .plotly .bg { fill: var(--plot-bg) !important; }
.js-plotly-plot .plotly .modebar { opacity: 0.45; transition: opacity 180ms ease; }
.js-plotly-plot .plotly:hover .modebar { opacity: 1; }

/* ---------- Sidebar ---------- */
.bslib-sidebar-layout > .sidebar,
.bslib-sidebar-layout > .sidebar > .sidebar-content {
  background: var(--panel-body-bg) !important;
  backdrop-filter: blur(14px) saturate(140%);
  -webkit-backdrop-filter: blur(14px) saturate(140%);
  border-right: 1px solid var(--glass-border) !important;
  padding: 0.5rem 0.75rem !important;
}
.sidebar label, .sidebar .control-label {
  font-weight: 600;
  color: var(--rose-800);
  font-size: 0.74rem;
  text-transform: uppercase;
  letter-spacing: 0.05em;
  margin-bottom: 0.2rem;
}

/* Nav action buttons (Load example + Reset) - placed to the right of the
   Data tab inside the navset_card_underline header */
.nav-actions {
  display: flex !important;
  align-items: center !important;
  gap: 0.4rem !important;
  padding: 0.15rem 0.4rem 0.15rem 0 !important;
  margin-left: auto !important;
  white-space: nowrap;
}
.nav-action-btn,
.nav-action-btn.btn,
.nav-action-btn.btn-sm {
  flex: 0 0 auto !important;
  min-width: 0 !important;
  padding: 0.25rem 0.7rem !important;
  font-size: 0.74rem !important;
  line-height: 1.15 !important;
  border-radius: var(--radius-sm) !important;
  font-weight: 600;
  letter-spacing: -0.005em;
  text-align: center;
  white-space: nowrap;
}
.nav-action-btn .fa,
.nav-action-btn .bi { font-size: 0.74rem; margin-right: 0.25rem; }
/* nav_item wrapper for the button group should not behave like a tab link */
.nav-underline > li:has(> .nav-actions),
.nav-underline > li > .nav-actions {
  border: 0 !important;
}

/* ---------- Form controls ---------- */
.form-control, .selectize-input, .form-select {
  background: rgba(255, 255, 255, 0.78) !important;
  border: 1px solid rgba(127, 79, 79, 0.16) !important;
  border-radius: var(--radius-md) !important;
  color: var(--rose-900) !important;
  box-shadow: none !important;
  font-size: 0.84rem;
  transition: border-color 120ms ease, box-shadow 120ms ease;
}
.form-control:focus, .selectize-input.focus, .form-select:focus,
.form-control:focus-visible {
  border-color: var(--rose-600) !important;
  outline: none !important;
  box-shadow: 0 0 0 3px rgba(181, 107, 107, 0.18) !important;
}
.form-control[type="number"] { font-variant-numeric: tabular-nums; }

/* ---------- Tabs ----------------------------------------- */
.nav-underline {
  gap: 0.15rem;
  flex-wrap: nowrap;
  align-items: center;
  width: 100%;
}
.nav-underline .nav-link,
.nav-underline > .nav-item > .nav-link {
  font-weight: 600;
  color: var(--rose-700) !important;
  font-size: 0.84rem;
  padding: 0.4rem 0.75rem;
  border: 0;
  border-bottom: 2px solid transparent;
  transition: color 120ms ease, border-color 120ms ease;
}
.nav-underline .nav-link:hover { color: var(--rose-900) !important; }
.nav-underline .nav-link.active,
.nav-underline > .nav-item > .nav-link.active {
  color: var(--rose-900) !important;
  border-bottom-color: var(--rose-600) !important;
}

/* ---------- Accordions ---------------------------------- */
.accordion-item {
  background: transparent !important;
  border: 1px solid rgba(127, 79, 79, 0.10) !important;
  border-radius: var(--radius-md) !important;
  margin-bottom: 0.3rem;
  overflow: hidden;
}
.accordion-button {
  font-weight: 600 !important;
  font-size: 0.86rem !important;
  color: var(--rose-900) !important;
  background: rgba(255, 255, 255, 0.55) !important;
  padding: 0.45rem 0.75rem !important;
  box-shadow: none !important;
  letter-spacing: -0.005em;
}
.accordion-button:not(.collapsed) {
  background: rgba(216, 167, 167, 0.22) !important;
  color: var(--rose-900) !important;
}
.accordion-button:focus {
  border-color: var(--rose-600) !important;
  box-shadow: 0 0 0 3px rgba(181, 107, 107, 0.18) !important;
}
.accordion-body { padding: 0.65rem 0.75rem 0.8rem !important; }

/* ---------- DataTable ---------------------------------- */
.dataTables_wrapper { color: var(--rose-900); font-size: 0.82rem; }
table.dataTable thead th {
  border-bottom: 1px solid rgba(127, 79, 79, 0.20) !important;
  color: var(--rose-800);
  font-weight: 600;
}
table.dataTable tbody tr { background: transparent !important; }
table.dataTable tbody tr:hover { background: rgba(216, 167, 167, 0.18) !important; }
/* Soft, subtle gridlines for data tables */
table.dataTable,
table.dataTable.gridlines {
  border-collapse: separate !important;
  border-spacing: 0 !important;
}
table.dataTable thead th,
table.dataTable.gridlines thead th {
  border-right: 1px solid rgba(127, 79, 79, 0.07) !important;
}
table.dataTable thead th:last-child,
table.dataTable.gridlines thead th:last-child { border-right: 0 !important; }
table.dataTable tbody td,
table.dataTable.gridlines tbody td {
  border-right: 1px solid rgba(127, 79, 79, 0.07) !important;
  border-bottom: 1px solid rgba(127, 79, 79, 0.07) !important;
}
table.dataTable tbody td:last-child,
table.dataTable.gridlines tbody td:last-child { border-right: 0 !important; }
table.dataTable tbody tr:last-child td { border-bottom: 0 !important; }
.dataTables_filter input {
  border-radius: var(--radius-md) !important;
  border: 1px solid rgba(127, 79, 79, 0.16) !important;
  padding: 0.22rem 0.45rem;
}

/* ---------- Profile mini-table ------------------------- */
.profile-table { width: 100%; font-size: 0.78rem; border-collapse: collapse; }
.profile-table td {
  padding: 0.22rem 0.4rem;
  border-bottom: 1px solid rgba(127, 79, 79, 0.07);
  border-right: 1px solid rgba(127, 79, 79, 0.07);
}
.profile-table td:last-child { border-right: 0; }
.profile-table tr:last-child td { border-bottom: 0; }
.profile-table td:first-child { color: var(--rose-700); font-weight: 500; }
.profile-table td:last-child {
  text-align: right; font-weight: 600; color: var(--rose-900);
  font-variant-numeric: tabular-nums;
}

/* ---------- Subtle card-title chip --------------------- */
.metric-chip {
  display: inline-block;
  padding: 0.14rem 0.45rem;
  border-radius: 999px;
  background: rgba(216, 167, 167, 0.45);
  color: var(--rose-900);
  font-size: 0.66rem;
  font-weight: 600;
  letter-spacing: 0.02em;
  margin-left: 0.4rem;
}

/* ---------- Editable company name ---------------------- */
.company-name-edit {
  font-weight: 700;
  font-size: 1rem;
  color: var(--rose-900);
  letter-spacing: -0.01em;
  padding: 0.18rem 0.4rem;
  border-radius: var(--radius-sm);
  border: 1px dashed transparent;
  cursor: text;
  outline: none;
  min-width: 6ch;
  background: rgba(255, 255, 255, 0.30);
  transition: border-color 120ms ease, background 120ms ease, box-shadow 120ms ease;
}
.company-name-edit:hover { border-color: rgba(127, 79, 79, 0.30); }
.company-name-edit:focus,
.company-name-edit:focus-visible {
  border-style: solid;
  border-color: var(--rose-600);
  background: rgba(255, 255, 255, 0.92);
  box-shadow: 0 0 0 3px rgba(181, 107, 107, 0.18);
}

/* ---------- Derived KPI rows in the sidebar ------------ */
.derived-kpi-block {
  margin-top: 0.5rem;
  padding: 0.4rem 0.6rem;
  border-radius: var(--radius-md);
  background: rgba(255, 255, 255, 0.55);
  border: 1px dashed rgba(127, 79, 79, 0.18);
}
.derived-kpi-row {
  display: flex; justify-content: space-between; align-items: baseline;
  gap: 0.5rem; padding: 0.12rem 0;
}
.derived-kpi-row + .derived-kpi-row { border-top: 1px dashed rgba(127, 79, 79, 0.10); }
.derived-kpi-label { color: var(--rose-700); font-size: 0.74rem; font-weight: 600; }
.derived-kpi-value {
  color: var(--rose-900); font-weight: 700;
  font-variant-numeric: tabular-nums; font-size: 0.86rem;
}

/* ---------- Percentile summary table (custom HTML) ------ */
.percentile-card-body { padding: 0.5rem 0.7rem !important; }
.pt-table {
  width: 100%;
  border-collapse: separate;
  border-spacing: 0;
  font-size: 0.74rem;
  table-layout: fixed;
}
.pt-table thead th {
  text-align: left;
  font-weight: 700;
  font-size: 0.66rem;
  text-transform: uppercase;
  letter-spacing: 0.04em;
  color: var(--rose-700);
  padding: 0.2rem 0.35rem 0.3rem;
  border-bottom: 1px solid rgba(127, 79, 79, 0.22);
}
.pt-table tbody tr + tr td { border-top: 1px solid rgba(127, 79, 79, 0.07); }
.pt-table thead th { border-right: 1px solid rgba(127, 79, 79, 0.07); }
.pt-table thead th:last-child { border-right: 0; }
.pt-table td { padding: 0.18rem 0.35rem; vertical-align: middle;
  border-right: 1px solid rgba(127, 79, 79, 0.07); }
.pt-table td:last-child { border-right: 0; }
.pt-table th.pt-name, .pt-table td.pt-name { width: 30%; }
.pt-table th.pt-yval, .pt-table td.pt-yval { width: 17%; text-align: right; }
.pt-table th.pt-pct,  .pt-table td.pt-pct  { width: 36%; }
.pt-table th.pt-mean, .pt-table td.pt-mean { width: 17%; text-align: right; }
.pt-name { color: var(--rose-800); font-weight: 600; }
.pt-yval, .pt-mean {
  color: var(--rose-900); font-weight: 600;
  font-variant-numeric: tabular-nums; white-space: nowrap;
}
.pt-pct { white-space: nowrap; }
.pt-bar {
  display: inline-block;
  width: calc(100% - 50px);
  height: 6px;
  background: rgba(127, 79, 79, 0.12);
  border-radius: 999px;
  margin-right: 0.4rem;
  vertical-align: middle;
  overflow: hidden;
}
.pt-bar-fill {
  display: block; height: 100%; border-radius: 999px;
  transition: width 200ms ease;
}
.pt-pct-text {
  display: inline-block;
  font-weight: 600; font-variant-numeric: tabular-nums;
  font-size: 0.72rem; width: 42px; text-align: right;
  color: var(--rose-900);
}
.pt-pct.pcl-high  .pt-bar-fill { background: var(--pcl-high); }
.pt-pct.pcl-above .pt-bar-fill { background: var(--pcl-above); }
.pt-pct.pcl-below .pt-bar-fill { background: var(--pcl-below); }
.pt-pct.pcl-low   .pt-bar-fill { background: var(--pcl-low); }
.pt-pct.pcl-na    .pt-bar-fill { background: rgba(127, 79, 79, 0.20); }
'
}

# ---------------------------------------------------------------------------
# .dashboard_css() - back-compat shim
#
# Pre-2026-05-03, .dashboard_ui() injected this string into <head> via
# tags$style(). After S5 the same content lives in bs_add_rules() inside
# the bs_theme pipeline. The shim returns "" so any leftover injection
# is a no-op; it remains here only to avoid breaking older callers.
# ---------------------------------------------------------------------------

.dashboard_css <- function() ""
