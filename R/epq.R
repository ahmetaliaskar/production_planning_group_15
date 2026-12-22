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
  sidebarLayout(
    sidebarPanel(
      formula_box(c("\\(Q^* = \\sqrt{\\dfrac{2K\\lambda}{h'}}, \\quad h' = h\\left(1 - \\dfrac{\\lambda}{P}\\right)\\)",
                    "\\(T_1 = \\dfrac{Q}{P}, \\quad T_2 = T - T_1\\)", "\\(H = Q\\left(1 - \\dfrac{\\lambda}{P}\\right)\\)")),
      item_input_ui(ns("items")),
      h4("Item"),
      number_with_unit(ns, "demand", "Demand \u03bb (units)", 2500, "year"),
      number_with_unit(ns, "prod_rate", "Production rate P (units)", 10000, "year"),
      numericInput(ns("order_cost"), "Setup cost K (per production run)", 50, min = 0),
      holding_ui(ns, h = 0.6, i = 30, c = 2),
      work_days_ui(ns)
    ),
    mainPanel(
      div(class = "result-title", "Production lot size (EPQ)"),
      uiOutput(ns("summary")),
      uiOutput(ns("kpis")),
      plotOutput(ns("plot"), height = "340px"),
      h4("Results"),
      uiOutput(ns("result_table")),
      h4("Values used in the calculation (all per year)"),
      uiOutput(ns("converted")),
      uiOutput(ns("policy_block"))
    )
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
      validate(need(P > lambda, paste0("The production rate P (", fmt_num(P), " units per year) must be larger than the demand \u03bb (", fmt_num(lambda),
                                       " units per year). With P \u2264 \u03bb the plant cannot meet the demand.")))
      K <- check_number(input$order_cost, "The setup cost K"); h <- read_holding(input)
      c(list(K = K, lambda = lambda, h = h, P = P, wd = wd), epq_policy(K, lambda, h, P))
    })

    output$summary <- render_summary(result, function(r) {
      w <- r$whole
      paste0("Produce ", fmt_num(w$Q), " units in each run and start a new run when the stock reaches 0; this happens about every ",
             time_text(w$T, r$wd), ", and each run takes about ", time_text(w$T1, r$wd), ".")
    })
    output$kpis <- renderUI({
      r <- quiet(result); w <- r$whole
      div(class = "kpi-row",
          kpi_tile("Lot size Q", fmt_num(w$Q), "units per run"), kpi_tile("Maximum inventory H", fmt_num(w$H), "units"),
          kpi_tile("Runs per year", fmt_num(1 / w$T)), kpi_tile("Annual cost", fmt_num(w$total), "setup + holding"))
    })
    output$plot <- renderPlot({
      r <- quiet(result); w <- r$whole; cycles <- 3
      unit <- plot_time_unit(cycles * w$T, r$wd); f <- per_year(unit, r$wd)
      top <- w$H * 1.3
      plot_setup(); plot_frame(c(0, cycles * w$T * f), c(0, top), xlab = unit_axis_label(unit), ylab = "Stock on hand (units)")
      for (k in seq_len(cycles) - 1) {
        x <- (k * w$T + c(0, w$T1, w$T)) * f
        rect(x[1], 0, x[2], w$H, col = app_colors$band_test, border = NA)
        lines(x, c(0, w$H, 0), col = app_colors$series[1], lwd = 2.5)
        if (k == 0) {
          text(mean(x[1:2]), 0, "uptime", pos = 3, cex = 0.75, col = app_colors$ink_2, xpd = TRUE)
          text(mean(x[2:3]), 0, "downtime", pos = 3, cex = 0.75, col = app_colors$ink_2)
        }
      }
      abline(h = w$H, lty = 2, col = app_colors$series[2])
      text(cycles * w$T * f, w$H, paste("H =", fmt_num(w$H)), adj = c(1, -0.5), cex = 0.8, col = app_colors$ink_2)
      plot_legend(c("Stock on hand", "Maximum inventory", "Production is running"), c(app_colors$series[1:2], "#14a37f55"),
                  pch = c(NA, NA, 15), lty = c(1, 2, NA), ncol = 3)
    }, bg = app_colors$plot_bg, res = 96)

    output$result_table <- renderUI({
      r <- quiet(result)
      show <- function(x) c(fmt_num(x$Q), fmt_num(1 / x$T), time_text(x$T, r$wd), time_text(x$T1, r$wd), time_text(x$T2, r$wd),
                            fmt_num(c(x$H, x$setup, x$holding, x$total)))
      result_table(data.frame(
        Result = c("Lot size Q", "Production runs per year", "Cycle time T", "Uptime T1", "Downtime T2", "Maximum inventory H",
                   "Annual setup cost", "Annual holding cost", "Annual total cost"),
        "Exact" = show(r$exact), "Rounded policy (whole units)" = show(r$whole), check.names = FALSE))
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
      do.call(rbind, lapply(seq_len(nrow(it)), function(i) {
        base <- data.frame("Item code" = it$item[i], "Annual demand" = it$demand[i], "Annual production rate" = P[i], K = K[i], h = h[i], check.names = FALSE)
        note <- if (!all(c(it$demand[i], K[i], h[i]) > 0)) "demand, K and h must be larger than 0" else if (P[i] <= it$demand[i]) "P must be larger than the demand" else ""
        w <- if (nzchar(note)) list(Q = NA, H = NA, T = NA, T1 = NA, T2 = NA, setup = NA, holding = NA, total = NA) else epq_policy(K[i], it$demand[i], h[i], P[i])$whole
        cbind(base, data.frame("Lot size Q" = w$Q, "Maximum inventory H" = round(w$H, 2), "Runs per year" = round(1 / w$T, 2),
                               "Uptime (days)" = round(w$T1 * wd, 2), "Downtime (days)" = round(w$T2 * wd, 2),
                               "Setup cost" = round(w$setup, 2), "Holding cost" = round(w$holding, 2), "Total annual cost" = round(w$total, 2), Note = if (nzchar(note)) note else from_screen[i], check.names = FALSE))
      }))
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
