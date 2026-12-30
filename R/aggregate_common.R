# =====================================================================
# Shared tools for all Aggregate Planning modules
# Nahmias, Chapter 3
#
# Notation:
#   D_t   demand forecast of period t          n_t  working days
#   K     units produced by one worker in one day
#   K n_t units one worker produces in period t
#   W_t   workers, H_t hired, F_t fired
#   I_0   starting inventory, I_T required ending inventory
#   Net demand:  D'_1 = D_1 - I_0,  D'_T = D_T + I_T,  D'_t = D_t otherwise
#   Inventory:   I_t = cumulative production - cumulative net demand,
#                and in the last period + I_T: the required ending inventory
#                is part of the net demand, but it is really in stock, so it
#                is shown and its holding cost is paid
#
# Costs of a plan:
#   Hiring         c_H x sum(H_t)
#   Firing         c_F x sum(F_t)
#   Holding        c_I x sum(I_t)
#   Regular time   c_R x units made on regular time
#   Overtime       c_O x units made on overtime
#   Idle time      c_U x unused regular-time capacity (units)
#   Subcontracting c_S x units bought from subcontractors
#
# This file contains:
#   1) the "Data and Costs" tab (aggregate_data_ui / aggregate_data_server);
#      its server returns one reactive that every other module uses
#   2) building a plan table and computing its costs
#   3) the common outputs (cost table, cumulative plot, plan tables)
# =====================================================================


# ---------------------------------------------------------------------
# 1) DATA AND COSTS TAB
# ---------------------------------------------------------------------

# First column whose name contains one of the patterns.
guess_column <- function(cols, patterns, exclude = character(0)) {
  cand <- setdiff(cols, exclude)
  hit <- cand[grepl(paste(patterns, collapse = "|"), tolower(cand))]
  if (length(hit) > 0) hit[1] else if (length(cand) > 0) cand[1] else NULL
}

aggregate_data_ui <- function(id) {
  ns <- NS(id)
  tool_page(cols = c(2.1, 1, 1),
    formula = "Enter the data once here; every Aggregate Planning tab uses it.",
    settings = list(
      set_card("Demand data", class = "set-data set-wide",
      fileInput(ns("file"), "Upload or drop a file (.xlsx, .xls or .csv)",
                accept = c(".xlsx", ".xls", ".csv")),
      div(class = "data-actions", example_button(ns),
          downloadLink(ns("template"), "Empty Excel template", class = "template-link")),
      selectInput(ns("dataset"), "Or from the library", choices = c("(none loaded yet)" = "")),
      selectInput(ns("name_col"), "Period names column", choices = NULL),
      selectInput(ns("demand_col"), "Demand forecast column", choices = NULL),
      selectInput(ns("days_col"), "Working days column", choices = NULL),
      textInput(ns("names"), "Period names (comma separated, you can edit them)"),
      uiOutput(ns("names_note"))),

      set_card("Costs",
      numericInput(ns("c_hire"), "Hiring cost per worker (c_H)", value = 500, min = 0),
      numericInput(ns("c_fire"), "Firing cost per worker (c_F)", value = 1000, min = 0),
      numericInput(ns("c_hold"), "Holding cost per unit per period (c_I)", value = 80, min = 0),
      numericInput(ns("c_reg"), "Regular time cost per unit (c_R)", value = 0, min = 0),
      numericInput(ns("c_ot"), "Overtime cost per unit (c_O)", value = 0, min = 0),
      numericInput(ns("c_idle"), "Idle time cost per unit (c_U)", value = 0, min = 0),
      numericInput(ns("c_sub"), "Subcontracting cost per unit (c_S)", value = 0, min = 0)),

      set_card("Plant data",
      numericInput(ns("W0"), "Starting workforce W_0", value = 300, min = 0),
      numericInput(ns("I0"), "Starting inventory I_0", value = 500, min = 0),
      numericInput(ns("IT"), "Required ending inventory I_T", value = 600, min = 0)),

      set_card("Productivity K (units per worker per day)",
      radioButtons(ns("k_mode"), NULL,
                   choices = c("Enter K directly" = "direct",
                               "Compute K from past data" = "past")),
      conditionalPanel("input.k_mode == 'direct'", ns = ns,
        numericInput(ns("K"), "K", value = 0.14653, min = 0, step = 0.01)
      ),
      conditionalPanel("input.k_mode == 'past'", ns = ns,
        numericInput(ns("past_units"), "Units produced", value = 245, min = 0),
        numericInput(ns("past_workers"), "Number of workers", value = 76, min = 0),
        numericInput(ns("past_days"), "Working days", value = 22, min = 0),
        helpText("K = units produced / (workers x working days)")
      ))
    ),
      stage(kpis = uiOutput(ns("data_kpis")), plot = plotOutput(ns("demand_plot"), height = "320px")),
      div(class = "table-head", h4("Data used by the Aggregate Planning tabs"),
          downloadButton(ns("download"), "Download Excel", class = "btn-sm btn-outline-secondary")),
      tableOutput(ns("data_table"))
  )
}

aggregate_data_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    num <- function(x) if (is.null(x) || is.na(x)) 0 else x

    data_rv <- reactiveVal(NULL)
    lib <- data_library(session)
    boxes <- c("The hiring cost" = "c_hire", "The firing cost" = "c_fire", "The holding cost" = "c_hold",
               "The regular time cost" = "c_reg", "The overtime cost" = "c_ot", "The idle time cost" = "c_idle",
               "The subcontracting cost" = "c_sub", "The starting workforce" = "W0",
               "The starting inventory" = "I0", "The required ending inventory" = "IT")
    # an empty box counts as 0; this note tells the user
    empty_boxes <- function() {
      empty <- vapply(boxes, function(id) !is.null(input[[id]]) && is.na(input[[id]]), TRUE)
      if (any(empty)) paste0("Empty boxes count as 0: ", paste(sub("^The ", "", names(boxes)[empty]), collapse = ", "), ".")
    }

    # a file uploaded here goes into the library (all its sheets) and is selected
    observeEvent(input$file, {
      res <- tryCatch(library_add_files(session, input$file), error = function(e) e)
      if (inherits(res, "error") || length(res$added) == 0) {
        showNotification(library_problem(res), type = "error")
        return()
      }
      data_rv(lib()[[res$added[1]]])
      # after the flush: by then the list has been updated by the observer of lib() below
      session$onFlushed(function() updateSelectInput(session, "dataset", selected = res$added[1]))
    })
    # the example of this tab: Densepack with its costs (see example_aggregate_scenarios())
    observeEvent(input$example, {
      ap_example_signal(session)(list(key = "densepack", time = Sys.time()))
    })
    observeEvent(lib(), {
      nms <- names(lib())
      sel <- if (isTruthy(input$dataset) && input$dataset %in% nms) input$dataset else ""
      updateSelectInput(session, "dataset",
                        choices = c(if (length(nms)) c("(choose data)" = "") else c("(none loaded yet)" = ""), nms),
                        selected = sel)
    })
    observeEvent(input$dataset, {
      req(input$dataset, input$dataset %in% names(lib()))
      data_rv(lib()[[input$dataset]])
    })
    # "Send to a method" from the Data Library
    send <- library_send(session)
    observeEvent(send(), {
      s <- send()
      req(s$target == "aggregate_data", s$name %in% names(lib()))
      updateSelectInput(session, "dataset", selected = s$name)
      data_rv(NULL); data_rv(lib()[[s$name]])
    }, ignoreInit = TRUE)
    # "Load this method's example" from a plan tab: data, costs, plant data and K
    example <- ap_example_signal(session)
    observeEvent(example(), {
      sc <- example_aggregate_scenarios()[[example()$key]]
      req(sc)
      data_rv(sc$data)
      updateSelectInput(session, "dataset", selected = "")
      k <- sc$costs
      updateNumericInput(session, "c_hire", value = k$hire)
      updateNumericInput(session, "c_fire", value = k$fire)
      updateNumericInput(session, "c_hold", value = k$hold)
      updateNumericInput(session, "c_reg", value = k$reg)
      updateNumericInput(session, "c_ot", value = k$ot)
      updateNumericInput(session, "c_idle", value = k$idle)
      updateNumericInput(session, "c_sub", value = k$sub)
      updateNumericInput(session, "W0", value = sc$W0)
      updateNumericInput(session, "I0", value = sc$I0)
      updateNumericInput(session, "IT", value = sc$IT)
      if (is.null(sc$k_past)) {
        updateRadioButtons(session, "k_mode", selected = "direct")
        updateNumericInput(session, "K", value = sc$K)
      } else {
        updateRadioButtons(session, "k_mode", selected = "past")
        updateNumericInput(session, "past_units", value = sc$k_past[["units"]])
        updateNumericInput(session, "past_workers", value = sc$k_past[["workers"]])
        updateNumericInput(session, "past_days", value = sc$k_past[["days"]])
      }
      showNotification(paste0("Loaded: ", sc$label, ". The data and costs are in the 'Data and Costs' tab."),
                       type = "message", duration = 6)
    }, ignoreInit = TRUE)
    # The chosen data with its periods in time order; the user is told if the rows were moved.
    data <- reactive({
      df <- req(data_rv()); name <- label_column_candidates(df)$labels
      if (length(name) == 0) return(df)
      label <- as_text(df[[name[1]]]); period <- !is_total(label)
      time <- time_order(label[period]); notes <- c(attr(df, "notes"), time$note)
      if (!is.null(time$order)) df <- df[c(which(period)[time$order], which(!period)), , drop = FALSE]
      attr(df, "notes") <- notes
      df
    })

    output$template <- downloadHandler(
      filename = function() "aggregate_planning_template.xlsx",
      content = function(file) writexl::write_xlsx(list(
        Data = data.frame(Period = c("January", "February", "March"),
                          Demand = c(NA_real_, NA_real_, NA_real_),
                          "Working days" = c(NA_real_, NA_real_, NA_real_), check.names = FALSE),
        Instructions = data.frame(Instructions = c(
          "One row per period, in time order.",
          "Period: name of the period (month, week, ...).",
          "Demand: demand forecast of the period (aggregate units).",
          "Working days: number of working days in the period."))), file))

    # Guess the columns when a file is uploaded
    observeEvent(data(), {
      df <- data()
      nums <- numeric_columns(df, 2)
      texts <- setdiff(names(df), nums)
      demand <- guess_column(nums, c("demand", "forecast", "talep"))
      days <- guess_column(nums, c("day", "gun", "g\u00fcn"), exclude = demand)
      name <- if (length(texts) > 0) texts[1] else names(df)[1]
      updateSelectInput(session, "name_col", choices = names(df), selected = name)
      updateSelectInput(session, "demand_col", choices = nums, selected = demand)
      updateSelectInput(session, "days_col", choices = nums, selected = days)
    })

    # Fill the editable period names from the chosen column
    observeEvent(list(data(), input$name_col), {
      req(input$name_col %in% names(data()))
      nm <- gsub(" *, *", " ", as_text(data()[[input$name_col]]))      # a comma separates the names in the box
      nm[is.na(nm)] <- ""
      updateTextInput(session, "names", value = paste(nm[!is_total(nm)], collapse = ", "))
    })

    K <- reactive({
      if (input$k_mode == "direct") num(input$K)
      else {
        past <- c(num(input$past_units), num(input$past_workers), num(input$past_days))
        if (all(past > 0)) past[1] / (past[2] * past[3]) else NA_real_      # NA: K cannot be computed
      }
    })

    ap <- reactive({
      df <- data()
      validate(need(length(numeric_columns(df, 2)) >= 2,
                    "The file needs a demand column and a working days column with numbers, and at least 2 periods."))
      req(input$demand_col %in% names(df), input$days_col %in% names(df))
      validate(need(input$demand_col != input$days_col, "The demand and the working days are read from the same column: choose two different columns."))
      D <- as_number(df[[input$demand_col]])
      n <- as_number(df[[input$days_col]])
      label <- if (isTRUE(input$name_col %in% names(df))) as_text(df[[input$name_col]]) else rep(NA_character_, nrow(df))
      # empty rows and a "Total" row are ignored; a period with only one of the two numbers is an error
      keep <- !(is_blank(df[[input$demand_col]]) & is_blank(df[[input$days_col]])) & !is_total(label)
      bad <- which(keep & (is.na(D) | is.na(n)))
      if (length(bad))
        validate(paste0("Row ", bad[1], if (!is_blank(label[bad[1]])) paste0(" (", label[bad[1]], ")"), ": the ",
                        if (is.na(D[bad[1]])) "demand" else "number of working days", " is missing or is not a number."))
      D <- D[keep]; n <- n[keep]
      Tn <- length(D)
      validate(need(Tn >= 2, "At least 2 periods are needed."),
               need(all(D >= 0), "The demand cannot be negative."),
               need(all(n > 0), "Working days must be positive."),
               need(!is.na(K()), "K cannot be computed: the units produced, the number of workers and the working days of the past data must be larger than 0."),
               need(is.na(K()) || K() > 0, "K must be positive."),
               need(all(c(D, n, K()) <= largest_number, na.rm = TRUE), "The demand, the working days or K is too large."))
      # typed names are used if there is one for every period; every period gets a name of its own
      typed_nm <- trimws(strsplit(paste0(input$names, " "), ",")[[1]])
      nm <- if (length(typed_nm) == Tn) typed_nm else label[keep]
      nm[is_blank(nm)] <- paste("Period", which(is_blank(nm)))
      nm <- unique_names(nm)
      for (i in seq_along(boxes)) check_number(num(input[[boxes[i]]]), names(boxes)[i], zero_ok = TRUE)
      I0 <- num(input$I0); IT <- num(input$IT)
      Dnet <- D
      Dnet[1] <- Dnet[1] - I0
      Dnet[Tn] <- Dnet[Tn] + IT
      list(periods = nm, typed_names = length(typed_nm), D = D, days = n, Dnet = Dnet, K = K(),
           W0 = num(input$W0), I0 = I0, IT = IT,
           costs = list(hire = num(input$c_hire), fire = num(input$c_fire),
                        hold = num(input$c_hold), reg = num(input$c_reg),
                        ot = num(input$c_ot), idle = num(input$c_idle),
                        sub = num(input$c_sub)))
    })

    output$names_note <- renderUI({
      a <- tryCatch(ap(), error = function(e) NULL)
      if (is.null(a) || !isTruthy(input$names) || a$typed_names == length(a$D)) return(NULL)
      helpText(paste0("The box has ", count_text(a$typed_names, "name"), " for ", length(a$D), " periods, so the names in the file are used."))
    })

    output$data_kpis <- renderUI({
      if (is.null(data_rv()))
        return(empty_state("Drop the demand file here", "Columns: period, demand, working days - or use 'Load example data'."))
      a <- tryCatch(ap(), error = function(e) e)
      ready <- !inherits(a, "error")
      tagList(
        if (!ready) warning_box(a),
        note_box(c(if (!is.null(data_rv())) attr(data(), "notes"), empty_boxes())),
        div(class = "kpi-row",
          kpi_tile("K (units / worker / day)", if (is.na(K()) || K() >= 0.001) fmt_num(K(), 5) else number_text(signif(K(), 4))),
          kpi_tile("Periods", if (ready) length(a$Dnet) else "-"),
          kpi_tile("Total net demand", if (ready) fmt_num(sum(a$Dnet), 0) else "-"),
          kpi_tile("Starting workforce", fmt_num(num(input$W0), 0))))
    })

    output$download <- downloadHandler(
      filename = function() "aggregate_planning_data.xlsx",
      content = function(file) {
        a <- ap()
        k <- a$costs
        writexl::write_xlsx(list(
          Data = data.frame(Period = a$periods, "Demand forecast" = a$D, "Working days" = a$days,
                            "Net demand D'" = a$Dnet, "Units per worker (K n_t)" = a$K * a$days,
                            "Cum. net demand" = cumsum(a$Dnet), check.names = FALSE),
          `Costs and plant` = data.frame(
            Item = c("Hiring cost per worker", "Firing cost per worker", "Holding cost per unit per period",
                     "Regular time cost per unit", "Overtime cost per unit", "Idle time cost per unit",
                     "Subcontracting cost per unit", "Starting workforce W0", "Starting inventory I0",
                     "Required ending inventory IT", "K (units per worker per day)"),
            Value = c(k$hire, k$fire, k$hold, k$reg, k$ot, k$idle, k$sub, a$W0, a$I0, a$IT, a$K))), file)
      })

    output$data_table <- renderTable({
      a <- ap(); units <- a$K * a$days
      data.frame(Period = a$periods, "Demand forecast" = a$D,
                 "Working days" = a$days, "Net demand D'" = a$Dnet,
                 "Units per worker (K n_t)" = formatC(units, digits = decimals(units), format = "f"),
                 "Cum. net demand" = cumsum(a$Dnet), check.names = FALSE)
    }, align = "lrrrrr")

    output$demand_plot <- renderPlot(on_stage({
      a <- ap()
      plot_setup(mar = c(3, 5.2, 2.6, 1))
      yr <- c(min(0, a$Dnet), max(a$Dnet) * 1.08)
      bp <- barplot(a$Dnet, plot = FALSE)
      plot_frame(range(bp) + c(-0.7, 0.7), yr, ylab = "Units", xaxt = "n",
                 main = "Net demand by period")
      barplot(a$Dnet, col = app_colors$series[1], border = app_colors$plot_bg,
              add = TRUE, axes = FALSE, width = 1, space = 0.2)
      bottom_axis(as.vector(bp), a$periods, ticks = FALSE)
      # the values are written above the bars if they fit next to each other
      if (max(strwidth(fmt_num(a$Dnet, 0), cex = 0.78)) < 1.15)
        text(bp, a$Dnet, fmt_num(a$Dnet, 0), pos = 3, cex = 0.78, col = app_colors$ink_2, xpd = TRUE)
    }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)

    ap
  })
}

# Stops a module with a friendly message when no data has been entered,
# or shows the problem found in the 'Data and Costs' tab.
ap_require <- function(ap) {
  res <- tryCatch(ap(), error = function(e) e)
  if (inherits(res, "error")) {
    msg <- conditionMessage(res)
    validate(need(FALSE,
      if (nzchar(msg)) paste0("Problem in the 'Data and Costs' tab: ", msg)
      else "First upload the demand data in the 'Data and Costs' tab."))
  }
  res
}

# Shown on the plan tabs before any demand data has been entered.
ap_empty_state <- function() empty_state("Drop the demand file here",
  "or click to choose it - it is loaded into the 'Data and Costs' tab.", aggregate = TRUE)

# Total units a plan makes available in each period (own production + subcontracting).
ap_plan_production <- function(plan) {
  plan[["Regular production"]] + plan$Overtime + plan$Subcontract
}


# ---------------------------------------------------------------------
# 2) PLAN TABLE AND COSTS
# ---------------------------------------------------------------------

# Builds the plan table from the workforce W and (optionally) overtime O,
# idle units U and subcontracted units S of every period.
ap_build_plan <- function(ap, W, O = 0, U = 0, S = 0) {
  Tn <- length(ap$Dnet)
  full <- function(x) if (length(x) == 1) rep(x, Tn) else x
  W <- full(W); O <- full(O); U <- full(U); S <- full(S)
  per_worker <- ap$K * ap$days
  # remove round-off from the LP solver (e.g. 2.8e-11 instead of 0, 300.0000001 instead of 300)
  tidy <- function(x, limit = 1e-6) { near <- abs(x - round(x)) < limit; x[near] <- round(x)[near]; x }
  W <- tidy(W, worker_round_off(per_worker)); O <- tidy(O); U <- tidy(U); S <- tidy(S)
  regular <- per_worker * W - U
  produced <- regular + O + S
  dW <- diff(c(ap$W0, W))
  data.frame(Period = ap$periods,
             "Net demand" = ap$Dnet,
             "Units per worker" = per_worker,
             Workers = W,
             Hired = pmax(dW, 0),
             Fired = pmax(-dW, 0) + 0,                 # + 0: shows 0 instead of -0
             "Regular production" = regular,
             Overtime = O,
             "Idle (units)" = U,
             Subcontract = S,
             "Cum. production" = cumsum(produced),
             "Cum. net demand" = cumsum(ap$Dnet),
             Inventory = (function(x) { x[abs(x) < 1e-6] <- 0; x })(cumsum(produced - ap$Dnet) + c(rep(0, Tn - 1), ap$IT)),
             check.names = FALSE)
}

# Cost of each item and the total.
ap_costs <- function(plan, ap) {
  k <- ap$costs
  items <- c("Hiring"         = k$hire * sum(plan$Hired),
             "Firing"         = k$fire * sum(plan$Fired),
             "Holding"        = k$hold * sum(pmax(plan$Inventory, 0)),
             "Regular time"   = k$reg  * sum(plan[["Regular production"]]),
             "Overtime"       = k$ot   * sum(plan$Overtime),
             "Idle time"      = k$idle * sum(plan[["Idle (units)"]]),
             "Subcontracting" = k$sub  * sum(plan$Subcontract))
  c(items, "Total" = sum(items))
}

# TRUE if some period's cumulative production is below its cumulative net demand.
ap_shortage <- function(plan) {
  demand <- plan[["Cum. net demand"]]
  any(plan[["Cum. production"]] < demand - 1e-6 - 1e-9 * abs(demand))
}

# Whole workers. A difference below 0.000001 workers is round-off (300.0000001 workers).
# The limit is smaller if one worker makes more than 1,000 units, because then a tiny
# part of a worker can already cover the demand of a period.
worker_round_off <- function(units) 1e-6 / pmax(1, units / 1000)
whole_workers <- function(W, units) ceiling(W - worker_round_off(units))       # rounded up
is_whole <- function(W, units = 1) all(abs(W - round(W)) < worker_round_off(units))


# ---------------------------------------------------------------------
# 3) COMMON OUTPUTS
# ---------------------------------------------------------------------
# Every module builds a result list:
#   title  text
#   plans  named list of 1 or 2 plan tables, e.g.
#          list("Original" = ..., "Whole workers" = ...)
#   note   extra text (optional)

ap_results_ui <- function(ns) {
  tagList(
    stage(title = textOutput(ns("headline"), inline = TRUE),
          kpis = uiOutput(ns("kpis")),
          plot = plotOutput(ns("cum_plot"), height = "340px"),
          note = textOutput(ns("note"), inline = TRUE)),
    h4("Cost of each item"),
    tableOutput(ns("cost_table")),
    div(class = "table-head", h4(textOutput(ns("plan_title_1"))),
        downloadButton(ns("download"), "Download Excel", class = "btn-sm btn-outline-secondary")),
    tableOutput(ns("plan_table_1")),
    h4(textOutput(ns("plan_title_2"))),
    tableOutput(ns("plan_table_2"))
  )
}

# Hides the overtime / idle / subcontract columns when they are all zero.
ap_display_plan <- function(plan) {
  for (col in c("Overtime", "Idle (units)", "Subcontract")) {
    if (all(abs(plan[[col]]) < 1e-9)) plan[[col]] <- NULL
  }
  num <- vapply(plan, is.numeric, logical(1))
  plan[num] <- lapply(plan[num], function(x) round(x, 2) + 0)        # + 0: shows 0 instead of -0
  plan
}

# Cumulative production of the plans against cumulative net demand.
plot_cumulative <- function(plans, a) {
  Tn <- length(a$Dnet)
  cols <- app_colors$series[1:2]
  ys <- c(0, cumsum(a$Dnet), unlist(lapply(plans, function(p) p[["Cum. production"]])))
  yr <- range(ys); yr[2] <- yr[2] + 0.05 * diff(yr)
  plot_setup(mar = c(4, 5.2, 2.6, 1))
  plot_frame(c(0, Tn), yr, xlab = "", ylab = "Cumulative units", xaxt = "n")
  bottom_axis(0:Tn, c("Start", a$periods))
  lines(0:Tn, c(0, cumsum(a$Dnet)), col = app_colors$ink_2, lwd = 2.5)
  points(0:Tn, c(0, cumsum(a$Dnet)), pch = 16, col = app_colors$ink_2, cex = 0.9)
  for (i in seq_along(plans)) {
    y <- c(0, plans[[i]][["Cum. production"]])
    lines(0:Tn, y, col = cols[i], lwd = 2, lty = if (i == 1) 1 else 2)
    points(0:Tn, y, pch = 21, bg = cols[i], col = app_colors$plot_bg, cex = 1.2, lwd = 1.2)
  }
  plot_legend(if (plot_is_narrow()) c("Net demand", names(plans)) else c("Cumulative net demand", paste("Cumulative production -", names(plans))),
              c(app_colors$ink_2, cols[seq_along(plans)]),
              lty = c(1, 1, 2)[seq_len(length(plans) + 1)], stacked = TRUE)
}

# `extra_sheets`: optional function returning a named list of extra Excel sheets.
render_ap_results <- function(output, ap, result, extra_sheets = NULL) {
  output$headline <- renderText(result()$title)

  output$kpis <- renderUI({
    a <- tryCatch(ap(), error = function(e) e)
    if (inherits(a, "error") && !nzchar(conditionMessage(a))) return(ap_empty_state())
    r <- tryCatch(result(), error = function(e) e)
    if (inherits(r, "error")) return(warning_box(r))
    tiles <- lapply(names(r$plans), function(nm) {
      p <- r$plans[[nm]]
      kpi_tile(paste("Total cost -", nm), fmt_num(ap_costs(p, a)[["Total"]]),
               paste0("Workers ", fmt_num(min(p$Workers), 1), " - ", fmt_num(max(p$Workers), 1),
                      "  |  hired ", fmt_num(sum(p$Hired), 1),
                      ", fired ", fmt_num(sum(p$Fired), 1)))
    })
    div(class = "kpi-row", tiles)
  })

  output$note <- renderText({
    r <- result()
    short <- vapply(r$plans, ap_shortage, logical(1))
    IT <- ap()$IT
    paste(c(r$note,
            if (IT > 0) paste0("The inventory of the last period includes the required ending inventory of ", units_text(IT), "."),
            if (any(short)) "Warning: inventory becomes negative (shortage) in some periods."),
          collapse = " ")
  })

  output$cum_plot <- renderPlot(on_stage({
    r <- result(); a <- ap()
    plot_cumulative(r$plans, a)
  }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)

  output$cost_table <- renderTable({
    r <- result(); a <- ap()
    costs <- lapply(r$plans, function(p) ap_costs(p, a))
    out <- data.frame(Item = names(costs[[1]]))
    for (nm in names(costs)) out[[nm]] <- round(unname(costs[[nm]]), 2)
    out
  })

  output$plan_title_1 <- renderText(paste("Plan -", names(result()$plans)[1]))
  output$plan_table_1 <- renderTable(ap_display_plan(result()$plans[[1]]))
  output$plan_title_2 <- renderText({
    p <- result()$plans
    if (length(p) >= 2) paste("Plan -", names(p)[2]) else ""
  })
  output$download <- downloadHandler(
    filename = function() paste0(gsub("[^A-Za-z0-9]+", "_", result()$title), ".xlsx"),
    content = function(file) {
      r <- result(); a <- ap()
      costs <- lapply(r$plans, function(p) ap_costs(p, a))
      cost_sheet <- data.frame(Item = names(costs[[1]]))
      for (nm in names(costs)) cost_sheet[[nm]] <- round(unname(costs[[nm]]), 2)
      plan_sheets <- lapply(r$plans, function(p) {
        num <- vapply(p, is.numeric, logical(1))
        p[num] <- lapply(p[num], function(x) round(x, 3))
        p
      })
      names(plan_sheets) <- substr(gsub("[^A-Za-z0-9 ]", "", names(plan_sheets)), 1, 31)
      sheets <- c(list(Costs = cost_sheet), plan_sheets)
      if (!is.null(extra_sheets)) sheets <- c(sheets, extra_sheets())
      writexl::write_xlsx(sheets, file)
    })

  output$plan_table_2 <- renderTable({
    p <- result()$plans
    if (length(p) >= 2) ap_display_plan(p[[2]]) else NULL
  })
}

# The original plan and, if workers are fractional, the whole-worker plan.
ap_with_rounding <- function(original, rounded_fn) {
  W <- original$Workers
  if (is_whole(W, original[["Units per worker"]])) {
    list(plans = list("Original" = original),
         note = "The number of workers is already a whole number in every period.")
  } else {
    list(plans = list("Original (fractional workers)" = original,
                      "Whole workers (rounded up)" = rounded_fn()),
         note = "Workers were fractional, so a second plan with the workers rounded up is shown.")
  }
}

# A complete page: the example and the module's own controls, then the results.
# `example`: key of this tab's example in example_aggregate_scenarios() (optional).
ap_page <- function(ns, explanation, ..., extra_main = NULL, example = NULL) {
  own <- list(...)
  tool_page(cols = if (length(own)) c(1, 1.35) else 1, formula = explanation,
    settings = list(
      set_card("Data", class = "set-example",
               if (!is.null(example)) ap_example_box(ns, example),
               helpText("Data, costs, K and plant data come from the 'Data and Costs' tab.")),
      if (length(own)) set_card("Settings", own)),
    ap_results_ui(ns), extra_main
  )
}
