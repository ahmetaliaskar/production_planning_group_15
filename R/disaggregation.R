# =====================================================================
# Topic: Disaggregating the aggregate plan - square-root rule
# Nahmias, Chapter 3 (Bitran and Hax)
#
# The aggregate production X of a period is split among product families
# j = 1..J with setup cost K_j and demand lambda_j:
#   minimize  sum_j K_j lambda_j / Y_j      (setup cost of the runs)
#   s.t.      sum_j Y_j = X,   a_j <= Y_j <= b_j
# Without bounds the solution is the square-root rule:
#   Y_j = X * sqrt(K_j lambda_j) / sum_i sqrt(K_i lambda_i)
# With bounds: Y_j = min(b_j, max(a_j, c * sqrt(K_j lambda_j))), where the
# constant c is chosen so that the Y_j add up to X (found by bisection).
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------
disaggregation_split <- function(X, setup, demand, lower, upper) {
  r <- sqrt(setup * demand)
  y_of <- function(c) pmin(upper, pmax(lower, c * r))
  if (X <= sum(lower)) return(lower)
  if (X >= sum(upper)) return(upper)
  lo <- 0; hi <- 1
  while (sum(y_of(hi)) < X) hi <- hi * 2
  for (i in 1:200) {
    mid <- (lo + hi) / 2
    if (sum(y_of(mid)) < X) lo <- mid else hi <- mid
  }
  y_of(hi)
}

# Reads the family table typed in the text box (or pasted from Excel). The line with
# the column names is optional; an empty bound means no bound (0 and Inf).
parse_families <- function(text) {
  csv <- tryCatch(csv_cells(text), error = function(e) NULL)
  validate(need(!is.null(csv) && ncol(csv$cells) >= 3,
                "Type one family per line: Family, Setup cost, Demand, Lower bound, Upper bound."))
  cells <- csv$cells
  first <- unlist(cells[1, ]); note <- NULL
  if (all(is.na(as_number(first[2:3])))) {                             # column names
    cells <- cells[-1, , drop = FALSE]
    # a family with two wrong numbers would look the same, so unusual names are shown to the user
    if (!any(grepl("famil|product|item|cost|demand|bound|aile|\u00fcr\u00fcn|talep|maliyet", first, ignore.case = TRUE)))
      note <- paste0("The first line (", paste(first[!is_blank(first)], collapse = ", "), ") was read as the column names.")
  }
  validate(need(nrow(cells) > 0, "Type at least one product family under the column names."),
           need(all(is_blank(unlist(cells[-(1:5)]))), "A line has more than 5 values. Write the numbers without a thousands separator (1200, not 1,200)."))
  out <- data.frame(Family = check_row_names(trimws(cells[[1]]), "family"))
  value <- function(j, what, optional = NULL) {
    typed <- if (j <= ncol(cells)) cells[[j]] else rep("", nrow(cells))
    x <- as_number(typed, csv$decimal)
    if (!is.null(optional)) x[is_blank(typed)] <- optional
    bad <- which(is.na(x) | is.finite(x) & abs(x) > largest_number)
    if (length(bad) > 0) validate(paste0("Family ", out$Family[bad[1]], ": the ", what, if (is_blank(typed[bad[1]])) " is missing."
      else if (is.na(x[bad[1]])) paste0(" '", typed[bad[1]], "' is not a number.") else " is too large."))
    x
  }
  out$Setup <- value(2, "setup cost"); out$Demand <- value(3, "demand")
  out$Lower <- value(4, "lower bound", 0); out$Upper <- value(5, "upper bound", Inf)
  validate(need(all(out$Setup > 0 & out$Demand > 0 & out$Setup * out$Demand > 0),
                "The setup cost and the demand of every family must be larger than 0."),
           need(all(out$Lower >= 0), "A lower bound cannot be negative."),
           need(all(out$Lower <= out$Upper), "A lower bound is larger than its upper bound."))
  attr(out, "note") <- note
  out
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
disaggregation_ui <- function(id) {
  ns <- NS(id)
  tool_page(cols = c(1.4, 1),
    formula = c("\\(Y_j = X\\, \\dfrac{\\sqrt{K_j \\lambda_j}}{\\sum_i \\sqrt{K_i \\lambda_i}}\\)", "\\(a_j \\le Y_j \\le b_j\\)"),
    settings = list(
      set_card("Product families",
      textAreaInput(ns("families"),
                    "One family per line: Family, Setup cost, Demand, Lower bound, Upper bound",
                    value = paste("Family, Setup cost, Demand, Lower bound, Upper bound",
                                  "A, 1200, 400, 0, 5000",
                                  "B, 800, 250, 0, 5000",
                                  "C, 2000, 600, 100, 5000", sep = "\n"),
                    rows = 6)),
      set_card("Aggregate production",
      radioButtons(ns("source"), "Production X of each period",
                   choices = c("Take it from an aggregate plan" = "plan",
                               "Type the values" = "manual")),
      conditionalPanel("input.source == 'plan'", ns = ns,
        selectInput(ns("plan"), "Aggregate plan", choices = NULL),
        helpText("X = regular + overtime + subcontracted units of the plan.",
                 "If the plan has a whole-worker version, that version is used.")),
      conditionalPanel("input.source == 'manual'", ns = ns,
        textInput(ns("X"), "X values (comma separated, one per period)",
                  value = "1000, 1200, 900")))
    ),
      stage(title = "Aggregate production split among families",
            top = uiOutput(ns("warning")),
            plot = plotOutput(ns("split_plot"), height = "320px")),
      div(class = "step", h4("Square-root weights"), tableOutput(ns("weight_table"))),
      div(class = "table-head", h4("Production of each family by period"),
          downloadButton(ns("download"), "Download Excel", class = "btn-sm btn-outline-secondary")),
      tableOutput(ns("split_table")),
      uiOutput(ns("source_block"))
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
# `plans` is a named list of the plan modules' results (see app.R).
disaggregation_server <- function(id, ap, plans = list()) {
  moduleServer(id, function(input, output, session) {
    families <- reactive(parse_families(input$families))
    updateSelectInput(session, "plan", choices = names(plans))

    # the aggregate plan that is split: whole-worker version if there is one
    source_plan <- reactive({
      req(input$source == "plan", input$plan %in% names(plans))
      a <- ap_require(ap)
      r <- plans[[input$plan]]()
      list(a = a, name = input$plan, plans = r$plans[length(r$plans)])
    })

    X <- reactive({
      if (input$source == "plan") {
        s <- source_plan()
        setNames(pmax(ap_plan_production(s$plans[[1]]), 0), s$a$periods)
      } else {
        x <- number_list(input$X)
        validate(need(length(x) >= 1 && all(!is.na(x) & x >= 0 & x <= largest_number),
                      "Type the X values as non-negative numbers separated by commas."))
        setNames(x, paste("Period", seq_along(x)))
      }
    })

    split <- reactive({
      f <- families(); x <- X()
      Y <- t(vapply(x, function(v) disaggregation_split(v, f$Setup, f$Demand, f$Lower, f$Upper),
                    numeric(nrow(f))))
      if (nrow(f) == 1) Y <- matrix(Y, ncol = 1)
      colnames(Y) <- f$Family
      Y
    })

    output$warning <- renderUI(tryCatch({ split(); note_box(attr(families(), "note")) }, error = warning_box))

    output$weight_table <- renderTable({
      f <- families()
      r <- sqrt(f$Setup * f$Demand)
      data.frame(Family = f$Family, "Setup cost K_j" = f$Setup, "Demand lambda_j" = f$Demand,
                 "sqrt(K_j lambda_j)" = round(r, 3), "Share (no bounds)" = round(r / sum(r), 4),
                 "Lower a_j" = f$Lower, "Upper b_j" = if (all(is.finite(f$Upper))) f$Upper else
                   ifelse(is.finite(f$Upper), fmt_num(f$Upper), "no limit"), check.names = FALSE)
    })

    output$split_table <- renderTable({
      Y <- split(); x <- X(); f <- families()
      # the check compares the exact numbers; the table shows them with 2 decimals
      check <- ifelse(abs(rowSums(Y) - x) < 1e-6 + 1e-12 * x, "sum = X",
                      ifelse(x < sum(f$Lower), "X below sum of lower bounds",
                             "X above sum of upper bounds"))
      data.frame(Period = names(x), "Aggregate X" = x, round(Y, 2), Check = check, check.names = FALSE)
    })

    output$download <- downloadHandler(
      filename = function() "disaggregation_square_root_rule.xlsx",
      content = function(file) {
        Y <- split(); x <- X(); f <- families()
        f$Upper[!is.finite(f$Upper)] <- NA                       # an empty cell = no limit
        writexl::write_xlsx(c(list(
          Split = data.frame(Period = names(x), "Aggregate X" = x, Y, check.names = FALSE),
          Families = f),
          if (input$source == "plan") list(`Aggregate plan` = ap_display_plan(source_plan()$plans[[1]]), Costs = source_costs())), file)
      })

    # the aggregate plan itself: table, cumulative plot and costs
    source_costs <- function() {
      s <- source_plan(); k <- ap_costs(s$plans[[1]], s$a)
      data.frame(Item = names(k), Cost = round(unname(k), 2))
    }
    output$source_block <- renderUI({
      if (input$source != "plan") return(NULL)
      ns <- session$ns; s <- source_plan()
      tagList(h4(paste0("Aggregate plan that is split: ", s$name, " - ", names(s$plans))),
              tableOutput(ns("source_table")),
              plotOutput(ns("source_plot"), height = "320px"),
              h4("Cost of each item"),
              tableOutput(ns("source_costs")))
    })
    output$source_table <- renderTable(ap_display_plan(source_plan()$plans[[1]]))
    output$source_costs <- renderTable(source_costs())
    output$source_plot <- renderPlot({
      s <- source_plan(); plot_cumulative(s$plans, s$a)
    }, bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)

    output$split_plot <- renderPlot(on_stage({
      Y <- split()
      cols <- many_colors(ncol(Y))
      plot_setup(mar = c(3, 5.2, 2.6, 1))
      yr <- c(0, max(rowSums(Y)) * 1.15)
      bp <- barplot(t(Y), plot = FALSE)
      plot_frame(range(bp) + c(-0.7, 0.7), yr, ylab = "Units", xaxt = "n")
      barplot(t(Y), names.arg = rep("", nrow(Y)), col = cols, border = app_colors$plot_bg, add = TRUE,
              axes = FALSE)
      bottom_axis(as.vector(bp), names(X()), ticks = FALSE)
      plot_legend(short_name(colnames(Y)), cols, pch = 15, lty = NA, lwd = NA)
    }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)
  })
}
