# =====================================================================
# Layout of the method pages (no calculations here)
#
#   page head   section icon, name of the page and its formula
#   settings    cards next to each other, above the results
#   stage       colored panel with the main result and the main chart
#   tables      below the stage, over the whole width
#
# Every method page is built with tool_page(), set_card() and stage().
# The page head is made by app_layout_js() from the menu, so a new page
# only needs its entry in app.R.
# =====================================================================


# ---------------------------------------------------------------------
# 1) BUILDING BLOCKS OF A PAGE
# ---------------------------------------------------------------------
# cols:     relative widths of the settings cards on a wide screen, e.g. c(2, 1)
# formula:  lines for formula_box(); the page head shows them
# settings: list of set_card()
# ...:      the results
tool_page <- function(cols, formula, settings, ...) {
  settings <- Filter(Negate(is.null), settings)
  div(class = paste0("row tool-page cards-", length(settings)),
      style = paste0("--cols:", paste0("minmax(0,", cols, "fr)", collapse = " ")),
      sidebarPanel(formula_box(formula), settings),
      mainPanel(...))
}

# One card with settings. class: "set-data"  = file, example button and lists in three columns,
#   "set-wide" = as wide as the page, "set-stack" = everything below each other,
#   "set-item" = numbers with a unit, "set-example" = example of a planning method.
set_card <- function(title, ..., class = NULL) {
  div(class = paste(c("set-card", class), collapse = " "), h4(title), div(class = "set-fields", ...))
}

# title: small text above the numbers; top: sentence over the whole width;
# kpis: the summary tiles (the first one is large); plot: the main chart; note: text below it.
stage <- function(title = NULL, top = NULL, kpis = NULL, plot = NULL, note = NULL, class = NULL) {
  has_side <- !is.null(kpis)
  div(class = paste(c("stage", if (is.null(plot)) "no-plot", if (!has_side) "no-side", class), collapse = " "),
      if (!is.null(top)) div(class = "stage-top", top),
      if (!is.null(title) || has_side)
        div(class = "stage-side", if (!is.null(title)) div(class = "result-title", title), kpis),
      plot,
      if (!is.null(note)) p(class = "result-note", note))
}


# ---------------------------------------------------------------------
# 2) CHARTS ON THE STAGE
# ---------------------------------------------------------------------
# The stage is dark in the light and in the dark theme, so its chart uses light colors.
stage_colors <- function() modifyList(app_colors, list(
  ink = "#ffffff", ink_2 = "#ffffff", muted = "#dbe6f3", grid = "#ffffff26", border = "#ffffff40",
  on_mark = "#14204f", bar_dim = "#ffffff59", band_future = "#ffffff17", band_test = "#7ff0c42e",
  series = c("#7fe4f7", "#ffb938", "#e6bdff", "#86efbd", "#ffb3cb", "#cbd5e1", "#b8f0c8", "#ffc9b8")))

# renderPlot(on_stage({ ... })): the plot helpers read app_colors, which is replaced while
# the chart is drawn and put back afterwards (also after an error).
on_stage <- function(expr) {
  page_colors <- app_colors
  on.exit(app_colors <<- page_colors)
  app_colors <<- stage_colors()
  expr
}


# ---------------------------------------------------------------------
# 3) STYLE
# ---------------------------------------------------------------------
app_layout_css <- function() {
  tags$style(HTML("
    :root { --muted: #56647a; --faint: #64728a; --s1: #1c1a5e; --s2: #3f37b5; --s3: #6d5ae6; }
    :root[data-theme=dark] { --muted: #97a3b4; --faint: #8592a5; }
    .theme-forecast  { --s1: #1b1f5e; --s2: #0d4f86; --s3: #0b8ba6; }
    .theme-plan      { --s1: #35144f; --s2: #842c12; --s3: #b85c0a; }
    .theme-layout    { --s1: #14305c; --s2: #04604e; --s3: #0c8a5f; }
    .theme-location  { --s1: #34155f; --s2: #931040; --s3: #c93a5c; }
    .theme-inventory { --s1: #1e1b62; --s2: #1f45b4; --s3: #2f78dd; }

    /* ---------- page head ---------- */
    .tab-pane:has(> .page-head) { font-size: 14.5px; margin-top: 0 !important; }
    .page-head { display: flex; align-items: center; gap: 12px 16px; margin: 0 0 20px; flex-wrap: wrap; }
    .page-head .app-icon { width: 54px; height: 54px; border-radius: 16px; flex: none; display: flex; align-items: center; justify-content: center; color: #fff;
      background: linear-gradient(145deg, var(--accent-2), var(--accent)); box-shadow: 0 6px 14px rgba(var(--accent-rgb), .3); }
    :root[data-theme=dark] .page-head .app-icon, :root[data-theme=dark] .navbar .nav-icon { background: linear-gradient(145deg, var(--s3), var(--s2)); box-shadow: none; }
    .page-head .app-icon svg { width: 30px; height: 30px; }
    .page-head .crumb { font-size: .84rem; color: var(--muted); line-height: 1.3; }
    .page-head h1 { font: 800 1.9rem/1.15 var(--display) !important; letter-spacing: -.03em; margin: 2px 0 0; color: var(--ink); }
    .page-head .formula-box { margin: 0 0 0 auto; }
    .page-head .formula-box, .tool-page .well > .formula-box { display: flex; flex-wrap: wrap; align-items: center; gap: 6px 0; max-width: 100%;
      background: none !important; border: 0 !important; border-radius: 0 !important; padding: 0 !important; font-size: .9rem !important; }
    .page-head .formula-box > div, .tool-page .well > .formula-box > div { margin: 0 !important; padding: 2px 16px; border-left: 2px solid rgba(var(--accent-rgb), .35); }
    .page-head .formula-box > div:first-child, .tool-page .well > .formula-box > div:first-child { border-left: 0; padding-left: 0; }
    .page-head .formula-box > div:last-child { padding-right: 0; }
    .page-head .formula-box .MathJax_CHTML { font-size: 108% !important; }

    /* ---------- settings: cards above the results ---------- */
    .tool-page > .col-sm-4, .tool-page > .col-sm-8 { width: 100% !important; }
    .tool-page .well { background: none !important; border: 0 !important; box-shadow: none !important; padding: 0 !important; overflow: visible; margin: 0 0 18px;
      display: grid; grid-template-columns: var(--cols); gap: 14px; border-radius: 16px !important; }
    .tool-page .well::before { display: none; }
    .tool-page .well > .formula-box { grid-column: 1 / -1; margin: 0 !important; }
    .set-card { background: var(--card); border: 1px solid var(--line); border-radius: 16px; box-shadow: var(--shadow); padding: 16px 18px 4px; min-width: 0; }
    .set-card.set-wide { grid-column: 1 / -1; }
    .set-card > h4 { font: 700 1rem/1.3 var(--display) !important; text-transform: none !important; letter-spacing: -.01em !important; color: var(--ink) !important;
      margin: 0 0 12px !important; padding: 0 !important; border: 0 !important; }
    .set-fields { display: grid; grid-template-columns: repeat(auto-fit, minmax(min(100%, 150px), 1fr)); gap: 0 14px; align-items: end; grid-auto-flow: row dense; }
    .set-fields > .grid-block, .set-fields > .help-block, .set-fields > .data-actions, .set-fields > .shiny-input-radiogroup, .set-fields > .shiny-input-checkboxgroup,
    .set-fields > .shiny-panel-conditional, .set-fields > .shiny-html-output, .set-fields > .method-example, .set-fields > .shiny-input-container:has(textarea),
    .set-fields > .shiny-input-container:has(input[type=file]) { grid-column: 1 / -1; }
    .set-fields > .shiny-panel-conditional.shiny-conditional--shown { display: grid !important; grid-template-columns: repeat(auto-fit, minmax(min(100%, 130px), 1fr)); gap: 0 14px; align-items: end; }
    .set-fields > .shiny-panel-conditional > :is(.grid-block, .help-block, .shiny-input-container:has(input[type=file]), a) { grid-column: 1 / -1; }
    .set-fields > .shiny-input-container:has(#winters-N, [id^=seasonal_][id$='-N']) { grid-column: 1 / -1; }
    .set-card .shiny-input-container { margin-bottom: 12px; }
    .set-card .help-block { margin: 0 0 12px; }
    .set-card .grid-scroll { max-height: 330px; overflow-y: auto; overscroll-behavior: contain; }                /* a long table scrolls inside its card */
    .set-card .grid-scroll thead th { position: sticky; top: 0; z-index: 2; }
    .set-card .grid-block { margin-bottom: 12px; } .set-card .grid-block .help-block { margin: 6px 0 0; }
    .set-card .data-actions { margin: 0 0 12px !important; justify-content: flex-start; gap: 8px 18px; }
    .set-card .data-check { margin: 0 0 12px !important; border-radius: 9px !important; }
    .set-card .form-control, .set-card .selectize-input { border-radius: 9px !important; min-height: 38px; }
    .set-card .selectize-control.single .selectize-input { display: flex !important; flex-wrap: nowrap; align-items: center; white-space: nowrap; overflow: hidden; height: 38px; padding-right: 26px !important; }
    .set-card .selectize-control.single .selectize-input > input { flex: 0 1 auto; min-width: 0 !important; }
    .set-card .selectize-control.single .selectize-input > .item { display: block; max-width: 100%; overflow: hidden; text-overflow: ellipsis; }
    .set-card .selectize-control.single .selectize-input::after { right: 11px !important; }
    .set-card > .set-fields > .btn { margin-bottom: 12px; justify-self: start; }
    .example-btn { background: var(--accent) !important; border: 0 !important; color: var(--on-accent) !important; font-weight: 600 !important;
      border-radius: 9px !important; min-height: 38px; white-space: nowrap; padding: 8px 14px !important; }
    .example-btn:hover { filter: brightness(1.1); } .example-btn:active { transform: scale(.98); }
    .tool-page .shiny-input-container:has(input[type=file])::after { display: none; }

    /* file, example and lists: three columns */
    .set-data > .set-fields { grid-template-columns: repeat(3, minmax(0, 1fr)); }
    .set-data > .set-fields > .shiny-input-container:has(input[type=file]) { grid-column: span 2; }
    .set-data > .set-fields > .data-actions { grid-column: auto; flex-direction: column; align-items: stretch !important; gap: 4px; margin: 25px 0 0 !important; text-align: center; align-self: start; }
    .set-data > .set-fields > .data-actions .example-btn { padding: 8px 6px !important; }
    .set-data > .set-fields > .shiny-input-container:has([id$='-names']) { grid-column: span 2; }
    .set-stack > .set-fields { grid-template-columns: minmax(0, 1fr); }
    .set-item > .set-fields { grid-template-columns: repeat(auto-fit, minmax(min(100%, 215px), 1fr)); }
    .set-item > .set-fields > .shiny-input-radiogroup { grid-column: span 2; }
    .set-card .with-unit { display: grid; grid-template-columns: minmax(0, 1.25fr) minmax(0, 1fr); gap: 0 10px; margin: 0; align-items: end; }
    .set-card .with-unit > [class*=col-sm] { width: 100%; padding: 0; }
    .set-card .with-unit .control-label { white-space: normal; }
    .set-example .method-example { display: flex; align-items: center; gap: 10px 20px; margin: 0 0 12px; flex-wrap: wrap; }
    .set-example .method-example > div, .set-example .method-example .help-block { margin: 0; }
    .set-example .method-example > .help-block { flex: 1 1 260px; }

    /* two or three choices: one switch instead of rows of buttons */
    .set-card .shiny-input-radiogroup .shiny-options-group { display: grid; grid-auto-flow: column; background: var(--page); border: 1px solid var(--line); border-radius: 10px; padding: 3px; gap: 3px; }
    .set-card .shiny-input-radiogroup .radio { margin: 0 !important; padding: 0 !important; min-height: 0; }
    .set-card .shiny-input-radiogroup :is(.radio label, .radio-inline) { display: flex; align-items: center; justify-content: center; text-align: center; width: 100%; height: 100%; padding: 6px 8px !important; margin: 0 !important; border-radius: 8px;
      font-size: .84rem !important; font-weight: 500; color: var(--muted) !important; cursor: pointer; transition: background-color .15s, color .15s; line-height: 1.25; }
    .set-card .shiny-input-radiogroup input[type=radio] { position: absolute; opacity: 0; width: 1px; height: 1px; margin: 0; }
    .set-card .shiny-input-radiogroup :is(.radio label, .radio-inline):hover { color: var(--ink) !important; }
    .set-card .shiny-input-radiogroup :is(.radio label, .radio-inline):has(input:checked) { background: var(--accent); color: var(--on-accent) !important; font-weight: 600; }
    .set-card .shiny-input-radiogroup :is(.radio label, .radio-inline):has(input:focus-visible) { outline: 2px solid var(--accent); outline-offset: 2px; }
    .set-card .shiny-input-checkboxgroup .shiny-options-group { display: flex; flex-wrap: wrap; gap: 4px 20px; }
    .set-card .shiny-input-checkboxgroup .checkbox { margin: 0; }

    /* ---------- the stage: main result and main chart ---------- */
    .stage { position: relative; border-radius: 22px; color: #fff; padding: 26px 26px 20px 30px; margin-bottom: 26px; display: grid; grid-template-columns: 284px minmax(0, 1fr); gap: 10px 22px;
      background: radial-gradient(700px 380px at 100% 0%, rgba(255, 255, 255, .1), transparent 65%), linear-gradient(118deg, var(--s1) 0%, var(--s2) 62%, var(--s3) 118%);
      box-shadow: 0 16px 36px rgba(20, 30, 80, .2); }
    .stage.no-side, .stage.no-plot { grid-template-columns: minmax(0, 1fr); }
    .stage-top { grid-column: 1 / -1; min-width: 0; } .stage-side { min-width: 0; }
    .stage .result-title { color: rgba(255, 255, 255, .88) !important; font: 600 .9rem/1.4 var(--font) !important; letter-spacing: 0 !important; margin: 0 0 14px !important; }
    .stage .result-title::before { display: none; }
    .stage.no-side .result-title { margin: 0 !important; }
    .stage .policy-sentence { background: none; border: 0; border-radius: 0; padding: 0; margin: 0 0 10px; color: #fff; font: 600 1.2rem/1.45 var(--display); letter-spacing: -.01em; max-width: 86ch; text-wrap: pretty; }
    .stage .data-check { background: rgba(255, 255, 255, .12) !important; border-color: rgba(255, 255, 255, .3) !important; color: #fff !important; margin: 0 0 10px; }
    .stage .kpi-row { display: block !important; margin: 0 !important; }
    .stage .kpi { background: none !important; border: 0 !important; box-shadow: none !important; border-radius: 0 !important; padding: 11px 0 !important; min-width: 0;
      display: grid; grid-template-columns: minmax(0, 1fr) auto; align-items: baseline; gap: 0 10px; }
    .stage .kpi::before { display: none; }
    .stage .kpi + .kpi { border-top: 1px solid rgba(255, 255, 255, .22) !important; }
    .stage .kpi .kpi-label { color: rgba(255, 255, 255, .9) !important; text-transform: none; letter-spacing: 0 !important; font-size: .9rem !important; font-weight: 500; }
    .stage .kpi .kpi-value { color: #fff !important; font-size: 1.3rem !important; margin: 0; overflow-wrap: anywhere; }
    .stage .kpi .kpi-value.kpi-text { font-size: 1.05rem !important; }
    .stage .kpi .kpi-sub { grid-column: 1 / -1; color: rgba(255, 255, 255, .82) !important; font-size: .8rem !important; margin: 0; }
    .stage .kpi:first-child { display: block; padding: 0 0 16px !important; }
    .stage .kpi:first-child .kpi-value { font-size: min(3.6rem, calc(470px / var(--len, 6))) !important; font-weight: 800 !important; line-height: 1.08; letter-spacing: -.04em; margin: 4px 0; }
    .stage .kpi:first-child .kpi-value.kpi-text { font-size: 1.65rem !important; letter-spacing: -.02em; line-height: 1.2; }
    /* error measures: label, in-sample and value in one row */
    .stage-forecast .kpi:not(:first-child) { grid-template-columns: auto 1fr auto; }
    .stage-forecast .kpi:not(:first-child) .kpi-value { order: 3; } .stage-forecast .kpi:not(:first-child) .kpi-sub { grid-column: auto; }
    .stage .kpi-sub .test { display: block; }
    /* no chart: the numbers stand next to each other */
    .stage.no-plot .kpi-row { display: grid !important; grid-template-columns: minmax(0, 1.5fr); grid-auto-columns: minmax(0, 1fr); grid-auto-flow: column; gap: 0 26px; align-items: end; margin-top: 6px !important; }
    .stage.no-plot .kpi { display: block !important; padding: 0 !important; }
    .stage.no-plot .kpi + .kpi { border-top: 0 !important; border-left: 1px solid rgba(255, 255, 255, .22) !important; padding-left: 22px !important; }
    .stage .shiny-plot-output { background: none !important; border: 0 !important; box-shadow: none !important; border-radius: 0 !important; }
    .stage .result-note { grid-column: 1 / -1; color: rgba(255, 255, 255, .88) !important; margin: 0; }

    /* no data yet, or a wrong input: only the message */
    .stage:has(.empty-state, .input-warning) .shiny-plot-output { visibility: hidden; position: absolute; left: 336px; right: 26px; width: auto !important; }
    .stage.no-side:has(.empty-state, .input-warning) .shiny-plot-output { left: 30px; }
    .stage:has(.empty-state, .input-warning) .stage-side { grid-column: 1 / -1; }
    .stage:has(.empty-state, .input-warning) :is(.result-title, .result-note) { display: none !important; }
    .stage .empty-state { background: rgba(255, 255, 255, .08) !important; border: 1.5px dashed rgba(255, 255, 255, .5) !important; color: rgba(255, 255, 255, .9) !important; border-radius: 16px !important; padding: 84px 24px !important; margin: 0 0 6px; }
    .stage .empty-state:hover, .stage .empty-state.drop-active { background: rgba(255, 255, 255, .16) !important; border-color: #fff !important; }
    .stage .empty-state .empty-icon { color: #fff !important; }
    .stage .empty-state .empty-title { color: #fff !important; font-size: 1.25rem !important; }
    .stage .input-warning { background: #fff7e6; color: #3b2a06; margin: 0 0 6px; }
    .stage .shiny-output-error-validation { background: rgba(255, 255, 255, .08) !important; border-color: rgba(255, 255, 255, .4) !important; color: #fff !important; }
    .col-sm-8:has(.empty-state, .input-warning) > .result-tables { display: none; }
    /* the message stays in sight while the user corrects a box further up the page */
    .tool-page > .col-sm-8:has(.input-warning) { position: sticky; bottom: 0; z-index: 5; }

    /* ---------- tables ---------- */
    .result-tables { display: grid; grid-template-columns: minmax(0, .8fr) minmax(0, 1.35fr) minmax(0, 1.05fr); gap: 24px 18px; }
    .result-tables:has(> div:nth-child(2) th:nth-child(4)) { grid-template-columns: minmax(0, .7fr) minmax(0, 1.7fr) minmax(0, 1fr); }
    .result-tables > div { min-width: 0; }
    .tool-page .col-sm-8 h4, .tool-page .table-head h4 { font: 700 1.05rem/1.3 var(--display) !important; text-transform: none !important; letter-spacing: -.01em !important; color: var(--ink) !important; }
    .result-tables h4 { margin: 0 0 10px !important; }
    .tool-page .col-sm-8 > h4::before, .tool-page .col-sm-8 > h4::after { display: none; }
    .tool-page .col-sm-8 table.shiny-table { width: 100% !important; border-radius: 14px !important; font-size: .875rem !important; }
    .tool-page .col-sm-8 table.shiny-table thead th { font-size: .8rem !important; padding-top: 10px !important; padding-bottom: 10px !important; background: rgba(var(--accent-rgb), .1) !important; }
    .tool-page .col-sm-8 table.shiny-table td { padding-top: 8px !important; padding-bottom: 8px !important; }
    .tool-page .col-sm-8 table.shiny-table :is(th, td):first-child { padding-left: 16px !important; }
    .tool-page .col-sm-8 table.shiny-table :is(th, td):last-child { padding-right: 16px !important; }

    /* ---------- menu: section icons, one section open at a time ---------- */
    .navbar .nav-icon { width: 28px; height: 28px; flex: none; border-radius: 9px; display: inline-flex; align-items: center; justify-content: center; color: #fff; background: linear-gradient(145deg, var(--accent-2), var(--accent)); }
    .navbar .nav-icon svg { width: 17px; height: 17px; }
    .navbar .dropdown-toggle { display: flex; align-items: center; gap: 11px; }
    @media (min-width: 992px) {
      .navbar .navbar-brand { padding-left: 24px !important; }
      .navbar .nav-link, .navbar .dropdown-item { font-size: .89rem !important; color: #c3cbe0 !important; border-radius: 10px !important; }
      .navbar .nav-link.active, .navbar .nav-link:hover, .navbar .dropdown-item:hover { color: #fff !important; }
      .navbar .nav-link.active:not(.dropdown-toggle) { background: rgba(255, 255, 255, .13) !important; box-shadow: none !important; }
      .navbar .dropdown { margin-top: 4px; }
      .navbar .dropdown-menu { margin-top: 5px !important; }
      .navbar .navbar-nav > .dropdown > a.dropdown-toggle.nav-link { font: 600 .92rem/1.3 var(--display) !important; letter-spacing: 0; text-transform: none; color: #eef1fb !important; padding: 7px 10px 7px 5px !important; gap: 11px;
        background: transparent !important; box-shadow: none !important; }
      .navbar .navbar-nav > .dropdown > a.dropdown-toggle.nav-link:hover { background: rgba(255, 255, 255, .07) !important; }
      .navbar .navbar-nav > li.dropdown.dropdown:has(a[data-value]) .dropdown-toggle::before { display: none; }
      .navbar .dropdown-header { color: #96a2c2 !important; font-size: .78rem !important; font-weight: 500; text-transform: none; letter-spacing: 0 !important; padding: 9px 12px 3px 49px !important; }
      .navbar .dropdown-menu .dropdown-divider, .navbar .dropdown-menu .divider { display: none !important; }
      .navbar .dropdown-item { padding: 6px 12px 6px 49px; }
      .navbar .navbar-nav > li.dropdown.dropdown.dropdown:has(a[data-value]) .dropdown-item.active { color: var(--on-accent) !important; font-weight: 600; box-shadow: none !important; background: var(--accent) !important; }
      .container-fluid > .tab-content > .tab-pane:has(> .page-head) { max-width: 1480px; }
    }

    /* ---------- smaller screens ---------- */
    @media (max-width: 1199.98px) {
      .cards-3 .well { grid-template-columns: minmax(0, 1fr) minmax(0, 1fr); }
      .cards-3 .well:has(> .set-data), .cards-4 .well { grid-template-columns: minmax(0, 1.6fr) minmax(0, 1fr); }
      .cards-3 .set-data, .cards-3 .well:not(:has(> .set-data, > .set-wide)) > .set-card:last-child, .cards-4 .set-card:last-child { grid-column: 1 / -1; }
      .cards-2 .set-data > .set-fields { grid-template-columns: 1fr 1fr; }
      .cards-2 .set-data > .set-fields > .data-actions { grid-column: 1 / -1; margin: 0 0 12px !important; }
      .page-head .formula-box { margin-left: 0; width: 100%; }
      .result-tables { grid-template-columns: 1fr 1fr !important; } .result-tables > div:nth-child(2) { grid-column: 1 / -1; order: 3; }
    }
    @media (min-width: 768px) and (max-width: 1199.98px) {      /* the numbers in a row, the chart below them */
      .stage { grid-template-columns: minmax(0, 1fr); }
      .stage .kpi-row { display: grid !important; grid-template-columns: minmax(0, 1.5fr); grid-auto-columns: minmax(0, 1fr); grid-auto-flow: column; gap: 0 22px; align-items: end; }
      .stage .kpi, .stage-forecast .kpi:not(:first-child) { display: block; padding: 0 !important; }
      .stage .kpi:first-child .kpi-value { font-size: min(3.2rem, calc(300px / var(--len, 6))) !important; }
      .stage .kpi + .kpi { border-top: 0 !important; border-left: 1px solid rgba(255, 255, 255, .22) !important; padding-left: 18px !important; }
      .stage:has(.empty-state, .input-warning) .shiny-plot-output { left: 30px; }
    }
    @media (max-width: 767.98px) {
      .page-head { margin-bottom: 16px; gap: 12px; } .page-head > div:not(.app-icon):not(.formula-box) { flex: 1; min-width: 0; } .page-head h1 { font-size: 1.5rem !important; }
      .page-head .app-icon { width: 46px; height: 46px; border-radius: 14px; }
      .page-head .formula-box, .tool-page .well > .formula-box { display: block; overflow-x: auto; }
      .page-head .formula-box > div, .tool-page .well > .formula-box > div { border: 0; padding: 3px 0; }
      .tool-page .well { grid-template-columns: minmax(0, 1fr); gap: 12px; }
      .tool-page .well > .set-card { grid-column: 1 / -1 !important; }
      .set-data > .set-fields { grid-template-columns: 1fr 1fr; }
      .set-data > .set-fields > .shiny-input-container:has(input[type=file]), .set-data > .set-fields > .data-actions, .set-data > .set-fields > .shiny-input-container:has([id$='-dataset']) { grid-column: 1 / -1; }
      .set-data > .set-fields > .data-actions { margin: 0 0 14px !important; }
      .set-item > .set-fields { grid-template-columns: minmax(0, 1fr); } .set-item > .set-fields > .shiny-input-radiogroup { grid-column: auto; }
      .set-card .form-control, .set-card .selectize-input { min-height: 44px; font-size: 1rem !important; }
      .set-card .selectize-control.single .selectize-input { height: 44px; }
      .stage { grid-template-columns: minmax(0, 1fr); padding: 22px 18px 16px; border-radius: 18px; }
      .stage:has(.empty-state, .input-warning) .shiny-plot-output, .stage.no-side:has(.empty-state, .input-warning) .shiny-plot-output { left: 18px; right: 18px; }
      .stage .policy-sentence { font-size: 1.08rem; }
      .stage .kpi-row, .stage.no-plot .kpi-row { display: grid !important; grid-template-columns: repeat(2, minmax(0, 1fr)); grid-auto-flow: row; gap: 0 16px; }
      .stage-forecast .kpi-row { grid-template-columns: repeat(3, minmax(0, 1fr)); }
      .stage .kpi, .stage.no-plot .kpi { display: block !important; padding: 10px 0 !important; }
      .stage.no-plot .kpi + .kpi { border-left: 0 !important; border-top: 1px solid rgba(255, 255, 255, .22) !important; padding-left: 0 !important; }
      .stage .kpi:first-child { grid-column: 1 / -1; padding-top: 0 !important; }
      .stage .empty-state { padding: 44px 16px !important; }
      .result-tables { grid-template-columns: minmax(0, 1fr) !important; } .result-tables > div:nth-child(2) { order: 0; }
    }
  "))
}


# ---------------------------------------------------------------------
# 4) PAGE HEADS AND THE MENU
# ---------------------------------------------------------------------
app_layout_js <- function() {
  tags$script(HTML("
    (function () {
      var LIBRARY = '<svg viewBox=\"0 0 32 32\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2.4\" stroke-linecap=\"round\" stroke-linejoin=\"round\">' +
                    '<path d=\"M5 10l11-5 11 5-11 5z\"/><path d=\"M5 16l11 5 11-5\"/><path d=\"M5 22l11 5 11-5\" opacity=\".6\"/></svg>';
      function each(selector, root, f) { Array.prototype.forEach.call(root.querySelectorAll(selector), f); }

      // Head of a method page: icon, 'section, group', name of the page and its formula.
      // A page with sub-pages keeps the formula of each sub-page above its settings.
      function addHead(name, crumb, glyph) {
        each('.tab-pane[data-value]', document, function (pane) {
          if (pane.getAttribute('data-value') !== name || !pane.querySelector('.tool-page')) return;
          var head = document.createElement('header');
          head.className = 'page-head';
          head.innerHTML = '<div class=\"app-icon\" aria-hidden=\"true\">' + glyph + '</div><div><div class=\"crumb\"></div><h1></h1></div>';
          head.querySelector('.crumb').textContent = crumb;
          head.querySelector('h1').textContent = name;
          var formula = pane.querySelectorAll('.formula-box');
          if (formula.length === 1) head.appendChild(formula[0]);
          pane.insertBefore(head, pane.firstChild);
        });
      }

      // Only the section of the open page shows its methods.
      function openSection() {
        var active = document.querySelector('.navbar .dropdown-item.active');
        each('.navbar .dropdown', document, function (d) { d.classList.toggle('nav-collapsed', !(active && d.contains(active))); });
      }

      document.addEventListener('DOMContentLoaded', function () {
        addHead('Data Library', 'All modules', LIBRARY);
        each('.navbar .dropdown', document, function (d) {
          var toggle = d.querySelector('.dropdown-toggle'), section = toggle.textContent.trim(), group = '', glyph = '';
          each('.module-tile[data-key]', document, function (tile) {            // the icon of the Home page
            var title = tile.querySelector('h3'), svg = tile.querySelector('.app-icon svg');
            if (title && svg && title.textContent.trim() === section) glyph = svg.outerHTML;
          });
          each('.dropdown-menu > *', d, function (item) {
            var a = item.querySelector('a[data-value]');
            if (item.querySelector('.dropdown-divider') || item.matches('.divider, .dropdown-divider')) { group = ''; return; }
            if (!a) { group = item.textContent.trim() || group; return; }
            var name = a.getAttribute('data-value');
            each('.tab-pane[data-value]', document, function (pane) {
              if (pane.getAttribute('data-value') === name) pane.classList.forEach(function (c) { if (/^theme-/.test(c)) d.classList.add(c); });
            });
            addHead(name, section + (group ? ', ' + (group === 'Box-Jenkins' ? group : group.toLowerCase()) : ''), glyph);
          });
          var icon = document.createElement('span');
          icon.className = 'nav-icon'; icon.setAttribute('aria-hidden', 'true'); icon.innerHTML = glyph;
          toggle.insertBefore(icon, toggle.firstChild);
        });
        openSection();
        document.addEventListener('shown.bs.tab', openSection);
      });
    })();
  "))
}
