# =====================================================================
# Topic: Inventory planning - production lot size (EPQ)
# Nahmias, Chapter 4 (finite production rate)
#
#   h' = h (1 - lambda / P)            Q* = sqrt(2 K lambda / h')
#   Cycle  T = Q / lambda,  uptime  T1 = Q / P,  downtime  T2 = T - T1
#   Maximum inventory  H = Q (1 - lambda / P)
#   Annual cost = K lambda / Q + h' Q / 2
#   The production rate must be larger than the demand rate (P > lambda).
#   Q is rounded up to a whole unit; the other results use the rounded Q.
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------
epq_policy <- function(K, lambda, h, P) {
  h1 <- h * (1 - lambda / P)
  at <- function(Q) list(Q = Q, T = Q / lambda, T1 = Q / P, T2 = Q / lambda - Q / P, H = Q * (1 - lambda / P),
                         setup = K * lambda / Q, holding = h1 * Q / 2, total = K * lambda / Q + h1 * Q / 2)
  Q_exact <- sqrt(2 * K * lambda / h1)
  list(h1 = h1, exact = at(Q_exact), whole = at(max(1, ceil_units(Q_exact))))
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
epq_ui <- function(id) {
  ns <- NS(id)
  tool_page(cols = c(1, 2.3),
    formula = c("\\(Q^* = \\sqrt{\\dfrac{2K\\lambda}{h'}}, \\quad h' = h\\left(1 - \\dfrac{\\lambda}{P}\\right)\\)",
                    "\\(T_1 = \\dfrac{Q}{P}, \\quad T_2 = T - T_1\\)", "\\(H = Q\\left(1 - \\dfrac{\\lambda}{P}\\right)\\)"),
    settings = list(
      set_card("Item data", class = "set-stack", item_input_ui(ns("items"))),
      set_card("Item", class = "set-item",
      number_with_unit(ns, "demand", "Demand \u03bb (units)", 2500, "year"),
      number_with_unit(ns, "prod_rate", "Production rate P (units)", 10000, "year"),
      numericInput(ns("order_cost"), "Setup cost K (per production run)", 50, min = 0),
      holding_ui(ns, h = 0.6, i = 30, c = 2),
      work_days_ui(ns))
    ),
      stage(top = uiOutput(ns("summary")), kpis = uiOutput(ns("kpis")), plot = plotOutput(ns("plot"), height = "340px")),
      h4("Results"),
      uiOutput(ns("result_table")),
      uiOutput(ns("rounding")),
      h4("Values used in the calculation (all per year)"),
      uiOutput(ns("converted")),
      uiOutput(ns("policy_block"))
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
epq_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    store <- item_input_server("items", function(row, lead_unit) {
      fill_item_inputs(session, row)
      if (!is.null(row$prod_rate) && !is.na(row$prod_rate)) {
        updateNumericInput(session, "prod_rate", value = row$prod_rate)
        updateSelectInput(session, "prod_rate_unit", selected = "year")
      }
    })

    result <- reactive({
      wd <- read_work_days(input)
      lambda <- check_number(input$demand, "The demand") * per_year(input$demand_unit, wd)
      P <- check_number(input$prod_rate, "The production rate P") * per_year(input$prod_rate_unit, wd)
      validate(need(P != lambda, paste0("The production rate P is equal to the demand \u03bb (", units_text(lambda), " per year). Production would never stop, ",
                                        "so there is no lot size to calculate: P must be larger than \u03bb.")),
               need(P > lambda, paste0("The production rate P (", units_text(P), " per year) must be larger than the demand \u03bb (", units_text(lambda),
                                       " per year). With P < \u03bb the plant cannot meet the demand.")))
      K <- check_number(input$order_cost, "The setup cost K"); h <- read_holding(input)
      c(list(K = K, lambda = lambda, h = h, P = P, wd = wd), epq_policy(K, lambda, h, P))
    })

    output$summary <- render_summary(result, function(r) {
      w <- r$whole
      paste0("Produce ", units_text(w$Q), " in each run and start a new run when the stock reaches 0; this happens about every ",
             time_text(w$T, r$wd), ", and each run takes about ", time_text(w$T1, r$wd), ".")
    })
    output$kpis <- renderUI({
      r <- quiet(result); w <- r$whole
      div(class = "kpi-row",
          kpi_tile("Lot size Q", num_text(w$Q), "units per run"), kpi_tile("Maximum inventory H", num_text(w$H), "units"),
          kpi_tile("Runs per year", num_text(1 / w$T)), kpi_tile("Annual cost", num_text(w$total), "setup + holding"))
    })
    output$plot <- renderPlot(on_stage({
      r <- quiet(result); w <- r$whole; cycles <- 3
      unit <- plot_time_unit(cycles * w$T, r$wd); f <- per_year(unit, r$wd)
      top <- w$H * 1.3
      plot_setup(); plot_frame(c(0, cycles * w$T * f), c(0, top), xlab = unit_axis_label(unit), ylab = "Stock on hand (units)")
      for (k in seq_len(cycles) - 1) {
        x <- (k * w$T + c(0, w$T1, w$T)) * f
        rect(x[1], 0, x[2], w$H, col = app_colors$band_test, border = NA)
        lines(x, c(0, w$H, 0), col = app_colors$series[1], lwd = 2.5)
        fits <- strwidth("uptime", cex = 0.75) < diff(x[1:2]) && strwidth("downtime", cex = 0.75) < 0.7 * diff(x[2:3])
        if (k == 0 && fits) {                       # else the legend alone explains the green part
          text(mean(x[1:2]), 0, "uptime", pos = 3, cex = 0.75, col = app_colors$ink_2)
          text(mean(x[2:3]), 0, "downtime", pos = 3, cex = 0.75, col = app_colors$ink_2)
        }
      }
      abline(h = w$H, lty = 2, col = app_colors$series[2])
      text(cycles * w$T * f, w$H, paste("H =", num_text(w$H)), adj = c(1, -0.5), cex = 0.8, col = app_colors$ink_2)
      plot_legend(c("Stock on hand", "Maximum inventory", "Production is running"), c(app_colors$series[1:2], adjustcolor(app_colors$band_test, 2.5)),
                  pch = c(NA, NA, 15), lty = c(1, 2, NA))
    }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)

    output$result_table <- renderUI({
      r <- quiet(result)
      show <- function(x) c(num_text(x$Q), num_text(1 / x$T), time_text(x$T, r$wd), time_text(x$T1, r$wd), time_text(x$T2, r$wd),
                            num_text(c(x$H, x$setup, x$holding, x$total)))
      result_table(data.frame(
        Result = c("Lot size Q", "Production runs per year", "Cycle time T", "Uptime T1", "Downtime T2", "Maximum inventory H",
                   "Annual setup cost", "Annual holding cost", "Annual total cost"),
        "Exact" = show(r$exact), "Rounded policy (whole units)" = show(r$whole), check.names = FALSE))
    })
    output$rounding <- renderUI({
      r <- quiet(result)
      p(class = "result-note", "Q is rounded up to whole units.",
        rounding_note(r$exact$Q, r$whole$Q, function(Q) r$K * r$lambda / Q + r$h1 * Q / 2))
    })
    output$converted <- renderUI({
      r <- quiet(result)
      result_table(data.frame("Demand \u03bb (units / year)" = r$lambda, "Production rate P (units / year)" = r$P, "Setup cost K" = r$K,
                              "Holding cost h (per unit / year)" = r$h, "h' = h (1 - \u03bb/P)" = r$h1, check.names = FALSE), 4)
    })

    # ---- policy of every item in the uploaded list ----
    policy <- reactive({
      req(store()); it <- store()$data; wd <- read_work_days(input)
      K <- item_or_screen(it, "order_cost", function() check_number(input$order_cost, "The setup cost K"))
      P <- item_or_screen(it, "prod_rate", function() check_number(input$prod_rate, "The production rate P") * per_year(input$prod_rate_unit, wd))
      h <- item_holding(it, input)
      from_screen <- screen_values_note(it, list("K" = "order_cost", "production rate" = "prod_rate", "holding cost" = c("hold_h", "hold_i")))
      note <- ifelse(!(it$demand > 0 & K > 0 & h > 0), "demand, K and h must be larger than 0", ifelse(P <= it$demand, "P must be larger than the demand", ""))
      ok <- !nzchar(note)
      p <- lapply(which(ok), function(i) epq_policy(K[i], it$demand[i], h[i], P[i])$whole)
      column <- function(f) { x <- rep(NA_real_, nrow(it)); x[ok] <- vapply(p, function(w) round_small(f(w)), numeric(1)); x }    # one result of every item
      data.frame("Item code" = it$item, "Annual demand" = it$demand, "Annual production rate" = P, K = K, h = h,
                 "Lot size Q" = column(function(w) w$Q), "Maximum inventory H" = column(function(w) w$H), "Runs per year" = column(function(w) 1 / w$T),
                 "Uptime (days)" = column(function(w) w$T1 * wd), "Downtime (days)" = column(function(w) w$T2 * wd),
                 "Setup cost" = column(function(w) w$setup), "Holding cost" = column(function(w) w$holding), "Total annual cost" = column(function(w) w$total),
                 Note = ifelse(ok, from_screen, note), check.names = FALSE)
    })
    output$policy_block <- renderUI({
      req(store())
      tagList(table_head("Policy table - all items in the list", excel_button(session$ns("download")), csv_button(session$ns("download_csv"))),
              uiOutput(session$ns("policy_table")))
    })
    output$policy_table <- renderUI(result_table(quiet(policy), 3))
    output$download <- download_excel("epq_policy_table", function() list(Policy = policy()))
    output$download_csv <- download_csv("epq_policy_table", policy)
  })
}
