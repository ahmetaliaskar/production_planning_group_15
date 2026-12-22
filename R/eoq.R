# =====================================================================
# Topic: Inventory planning - economic order quantity and reorder point
# Nahmias, Chapter 4
#
#   Q* = sqrt(2 K lambda / h)          T = Q / lambda   (time between orders)
#   Annual ordering cost = K lambda / Q,  annual holding cost = h Q / 2
#   Reorder point  R = lambda x tau    (stock on hand when an order is placed)
#
#   Lead time longer than the cycle (tau > T): when an order is placed,
#   n = floor(tau / T) earlier orders are still on the way. They cover n full
#   cycles, so only the fraction of tau / T must come from the shelf:
#   R = (tau / T - n) x T x lambda = lambda x tau - n Q.
#   Q and R are rounded up to whole units; T, n and the costs are computed
#   again with the rounded Q.
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------

# Reorder point for a given (whole) order quantity. lambda per year, tau in years.
reorder_point <- function(Q, lambda, tau) {
  demand <- lambda * tau                      # demand during the lead time
  n <- floor(demand / Q + 1e-9)               # = floor(tau / T)
  R <- max(0, demand - n * Q)
  list(lead_demand = demand, on_way = n, R_exact = R, R = ceil_units(R))
}

# All results of the EOQ model; K, lambda, h, tau per year.
eoq_policy <- function(K, lambda, h, tau) {
  costs <- function(Q) c(ordering = K * lambda / Q, holding = h * Q / 2, total = K * lambda / Q + h * Q / 2)
  Q_exact <- sqrt(2 * K * lambda / h)
  Q <- max(1, ceil_units(Q_exact))
  c(list(Q_exact = Q_exact, Q = Q, T = Q / lambda, T_exact = Q_exact / lambda, costs = costs(Q), costs_exact = costs(Q_exact)),
    reorder_point(Q, lambda, tau))
}

# "Order Q units when the stock falls to R units; this happens about every ..."
order_sentence <- function(Q, rp, T, work_days, price = NULL) {
  s <- function(n) if (n == 1) "" else "s"
  paste0("Order ", fmt_num(Q), " unit", s(Q), price, " when the stock on hand falls to ", fmt_num(rp$R), " unit", s(rp$R),
         if (rp$on_way > 0) paste0(" (", rp$on_way, " earlier order", s(rp$on_way), " still on the way)"),
         "; this happens about every ", time_text(T, work_days), ".")
}

# Stock on hand over time: orders arrive every T; each is placed tau before it arrives.
plot_inventory_eoq <- function(Q, lambda, tau, rp, work_days) {
  T <- Q / lambda; cycles <- 4
  unit <- plot_time_unit(cycles * T, work_days); f <- per_year(unit, work_days)
  end <- cycles * T
  plot_setup()
  plot_frame(c(0, end * f), c(0, Q * 1.25), xlab = unit_axis_label(unit), ylab = "Stock on hand (units)")
  for (k in seq_len(cycles) - 1) {
    lines(c(k, k + 1) * T * f, c(Q, 0), col = app_colors$series[1], lwd = 2.5)
    lines(rep(k * T * f, 2), c(0, Q), col = app_colors$series[1], lwd = 1.3)
  }
  abline(h = rp$R, col = app_colors$series[2], lty = 2)
  arrive <- seq_len(cycles + rp$on_way + 1) * T; placed <- arrive - tau
  ok <- placed >= -1e-9 & placed < end - 1e-9
  points(placed[ok] * f, rep(rp$R_exact, sum(ok)), pch = 21, bg = app_colors$series[2], col = app_colors$ink, cex = 1.4)
  first <- which(ok)[1]                       # one lead time is drawn as an example
  if (tau > 0 && !is.na(first)) {
    x <- c(placed[first], min(arrive[first], end)) * f; y <- Q * 1.07
    arrows(x[1], y, x[2], y, length = 0.07, code = if (arrive[first] <= end) 3 else 1, col = app_colors$ink_2)
    text(mean(x), y, "lead time", pos = 3, offset = 0.25, cex = 0.75, col = app_colors$ink_2)
  }
  plot_legend(c("Stock on hand", "Order is placed", "Reorder point R"), app_colors$series[c(1, 2, 2)],
              pch = c(NA, 16, NA), lty = c(1, NA, 2), ncol = 3)
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
eoq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      formula_box(c("\\(Q^* = \\sqrt{\\dfrac{2K\\lambda}{h}}, \\quad T = \\dfrac{Q}{\\lambda}\\)",
                    "\\(G(Q) = \\dfrac{K\\lambda}{Q} + \\dfrac{hQ}{2}, \\quad R = \\lambda\\tau\\)",
                    "If \\(\\tau > T\\): \\(R = \\lambda\\tau - nQ\\), \\(n\\) = orders on the way")),
      item_input_ui(ns("items")),
      h4("Item"),
      number_with_unit(ns, "demand", "Demand \u03bb (units)", 60, "week"),
      numericInput(ns("order_cost"), "Ordering cost K (per order)", 12, min = 0),
      holding_ui(ns, h = 0.005, i = 25, c = 0.02),
      lead_time_ui(ns, 4, "month"),
      work_days_ui(ns)
    ),
    mainPanel(
      div(class = "result-title", "EOQ and reorder point"),
      uiOutput(ns("summary")),
      uiOutput(ns("kpis")),
      plotOutput(ns("plot"), height = "340px"),
      h4("Results"),
      uiOutput(ns("result_table")),
      uiOutput(ns("reorder_note")),
      h4("Values used in the calculation (all per year)"),
      uiOutput(ns("converted")),
      uiOutput(ns("policy_block"))
    )
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
eoq_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    store <- item_input_server("items", function(row, lead_unit) fill_item_inputs(session, row, lead_unit))
    lead_years <- function(x, unit, wd) x / per_year(unit, wd)

    result <- reactive({
      wd <- read_work_days(input)
      lambda <- check_number(input$demand, "The demand") * per_year(input$demand_unit, wd)
      K <- check_number(input$order_cost, "The ordering cost K")
      h <- read_holding(input)
      tau <- lead_years(check_number(input$lead, "The lead time", zero_ok = TRUE), input$lead_unit, wd)
      c(list(K = K, lambda = lambda, h = h, tau = tau, wd = wd), eoq_policy(K, lambda, h, tau))
    })

    output$summary <- render_summary(result, function(r) order_sentence(r$Q, r, r$T, r$wd))
    output$kpis <- renderUI({
      r <- quiet(result)
      div(class = "kpi-row",
          kpi_tile("Order quantity Q", fmt_num(r$Q), "units per order"),
          kpi_tile("Reorder point R", fmt_num(r$R), paste0("units on hand", if (r$on_way > 0) paste0(", ", r$on_way, " on the way"))),
          kpi_tile("Orders per year", fmt_num(1 / r$T)),
          kpi_tile("Annual cost", fmt_num(r$costs[["total"]]), "ordering + holding"))
    })
    output$plot <- renderPlot({
      r <- quiet(result); plot_inventory_eoq(r$Q, r$lambda, r$tau, r, r$wd)
    }, bg = app_colors$plot_bg, res = 96)
    output$result_table <- renderUI({
      r <- quiet(result)
      result_table(data.frame(
        Result = c("Order quantity Q", "Orders per year", "Time between orders", "Annual ordering cost", "Annual holding cost", "Annual total cost",
                   "Lead time demand \u03bb\u03c4 (stock on hand + on the way)", "Orders on the way when ordering", "Reorder point R (stock on hand)"),
        "Exact" = c(fmt_num(c(r$Q_exact, 1 / r$T_exact)), time_text(r$T_exact, r$wd), fmt_num(r$costs_exact), "", "", ""),
        "Rounded policy (whole units)" = c(fmt_num(c(r$Q, 1 / r$T)), time_text(r$T, r$wd), fmt_num(r$costs), fmt_num(c(r$lead_demand, r$on_way, r$R))),
        check.names = FALSE))
    })
    output$reorder_note <- renderUI({
      r <- quiet(result)
      p(class = "result-note", if (r$on_way == 0)
        "The lead time is shorter than the time between orders, so no earlier order is on the way when an order is placed." else
        paste0("The lead time is ", fmt_num(r$tau / r$T), " cycles long, so ", r$on_way, " earlier order(s) are still on the way when an order is placed. ",
               "Only the rest of the lead time demand must come from the shelf: R = \u03bb\u03c4 - nQ = ", fmt_num(r$lead_demand), " - ", r$on_way,
               " x ", fmt_num(r$Q), " = ", fmt_num(r$R_exact), if (r$R_exact != r$R) paste0(", rounded up to ", fmt_num(r$R)), " units."))
    })
    output$converted <- renderUI({
      r <- quiet(result)
      result_table(data.frame("Demand \u03bb (units / year)" = r$lambda, "Ordering cost K" = r$K, "Holding cost h (per unit / year)" = r$h,
                              "Lead time \u03c4 (years)" = r$tau, check.names = FALSE), 4)
    })

    # ---- policy of every item in the uploaded list ----
    policy <- reactive({
      req(store()); it <- store()$data; wd <- read_work_days(input)
      K <- item_or_screen(it, "order_cost", function() check_number(input$order_cost, "The ordering cost K"))
      h <- item_holding(it, input)
      from_screen <- screen_values_note(it, list("K" = "order_cost", "holding cost" = c("hold_h", "hold_i"), "lead time" = "lead"))
      unit <- if (is.null(it$lead) || is.null(store()$lead_unit)) input$lead_unit else store()$lead_unit
      lead <- item_or_screen(it, "lead", function() check_number(input$lead, "The lead time", TRUE) / per_year(input$lead_unit, wd) * per_year(unit, wd))
      rows <- lapply(seq_len(nrow(it)), function(i) {
        base <- data.frame("Item code" = it$item[i], "Annual demand" = it$demand[i], K = K[i], h = h[i], lead = lead[i], check.names = FALSE)
        names(base)[5] <- paste0("Lead time (", unit, "s)")
        if (!all(c(it$demand[i], K[i], h[i]) > 0))
          return(cbind(base, data.frame("Order quantity Q" = NA, "Reorder point R" = NA, "Orders on the way" = NA, "Orders per year" = NA,
                                        "Ordering cost" = NA, "Holding cost" = NA, "Total annual cost" = NA, Note = "demand, K and h must be larger than 0", check.names = FALSE)))
        p <- eoq_policy(K[i], it$demand[i], h[i], lead[i] / per_year(unit, wd))
        cbind(base, data.frame("Order quantity Q" = p$Q, "Reorder point R" = p$R, "Orders on the way" = p$on_way, "Orders per year" = round(1 / p$T, 2),
                               "Ordering cost" = round(p$costs[["ordering"]], 2), "Holding cost" = round(p$costs[["holding"]], 2),
                               "Total annual cost" = round(p$costs[["total"]], 2), Note = from_screen[i], check.names = FALSE))
      })
      do.call(rbind, rows)
    })
    output$policy_block <- renderUI({
      req(store())
      tagList(table_head("Policy table - all items in the list", excel_button(session$ns("download")), csv_button(session$ns("download_csv"))),
              uiOutput(session$ns("policy_table")))
    })
    output$policy_table <- renderUI(result_table(quiet(policy), 3))
    output$download <- download_excel("eoq_policy_table", function() list(Policy = policy()))
    output$download_csv <- download_csv("eoq_policy_table", policy)
  })
}
