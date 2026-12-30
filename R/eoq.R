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
  n <- demand / Q; n <- floor(n + min(1e-6, 1e-12 * n))        # = floor(tau / T); 1.9999999999999998 is 2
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
  paste0("Order ", units_text(Q), price, " when the stock on hand falls to ", units_text(rp$R),
         if (rp$on_way > 0) paste0(" (", num_text(rp$on_way), " earlier order", if (rp$on_way != 1) "s", " still on the way)"),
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
  arrive <- (rp$on_way + 0:(cycles + 1)) * T; placed <- arrive - tau      # only the orders placed in the picture
  ok <- placed >= -1e-9 * T & placed < end - 1e-9 * T
  points(placed[ok] * f, rep(rp$R_exact, sum(ok)), pch = 21, bg = app_colors$series[2], col = app_colors$ink, cex = 1.4)
  first <- which(ok)[1]                       # one lead time is drawn as an example
  x <- c(placed[first], min(arrive[first], end)) * f; y <- Q * 1.07
  if (!is.na(first) && diff(x) > 0.015 * end * f) {                       # a shorter arrow cannot be seen
    arrows(x[1], y, x[2], y, length = 0.07, code = if (arrive[first] <= end) 3 else 1, col = app_colors$ink_2)
    text_inside(mean(x), y, "lead time", cex = 0.75, pos = 3, offset = 0.25, col = app_colors$ink_2)
  }
  plot_legend(c("Stock on hand", "Order is placed", "Reorder point R"), app_colors$series[c(1, 2, 2)],
              pch = c(NA, 16, NA), lty = c(1, NA, 2))
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
eoq_ui <- function(id) {
  ns <- NS(id)
  tool_page(cols = c(1, 2.3),
    formula = c("\\(Q^* = \\sqrt{\\dfrac{2K\\lambda}{h}}, \\quad T = \\dfrac{Q}{\\lambda}\\)",
                    "\\(G(Q) = \\dfrac{K\\lambda}{Q} + \\dfrac{hQ}{2}, \\quad R = \\lambda\\tau\\)",
                    "If \\(\\tau > T\\): \\(R = \\lambda\\tau - nQ\\), \\(n\\) = orders on the way"),
    settings = list(
      set_card("Item data", class = "set-stack", item_input_ui(ns("items"))),
      set_card("Item", class = "set-item",
      number_with_unit(ns, "demand", "Demand \u03bb (units)", 60, "week"),
      numericInput(ns("order_cost"), "Ordering cost K (per order)", 12, min = 0),
      holding_ui(ns, h = 0.005, i = 25, c = 0.02),
      lead_time_ui(ns, 4, "month"),
      work_days_ui(ns))
    ),
      stage(top = uiOutput(ns("summary")), kpis = uiOutput(ns("kpis")), plot = plotOutput(ns("plot"), height = "340px")),
      h4("Results"),
      uiOutput(ns("result_table")),
      uiOutput(ns("reorder_note")),
      h4("Values used in the calculation (all per year)"),
      uiOutput(ns("converted")),
      uiOutput(ns("policy_block"))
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
          kpi_tile("Order quantity Q", num_text(r$Q), "units per order"),
          kpi_tile("Reorder point R", num_text(r$R), paste0("units on hand", if (r$on_way > 0) paste0(", ", num_text(r$on_way), " on the way"))),
          kpi_tile("Orders per year", num_text(1 / r$T)),
          kpi_tile("Annual cost", num_text(r$costs[["total"]]), "ordering + holding"))
    })
    output$plot <- renderPlot(on_stage({
      r <- quiet(result); plot_inventory_eoq(r$Q, r$lambda, r$tau, r, r$wd)
    }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)
    output$result_table <- renderUI({
      r <- quiet(result)
      result_table(data.frame(
        Result = c("Order quantity Q", "Orders per year", "Time between orders", "Annual ordering cost", "Annual holding cost", "Annual total cost",
                   "Lead time demand \u03bb\u03c4 (stock on hand + on the way)", "Orders on the way when ordering", "Reorder point R (stock on hand)"),
        "Exact" = c(num_text(c(r$Q_exact, 1 / r$T_exact)), time_text(r$T_exact, r$wd), num_text(r$costs_exact), "", "", ""),
        "Rounded policy (whole units)" = c(num_text(c(r$Q, 1 / r$T)), time_text(r$T, r$wd), num_text(r$costs), num_text(c(r$lead_demand, r$on_way, r$R))),
        check.names = FALSE))
    })
    output$reorder_note <- renderUI({
      r <- quiet(result)
      p(class = "result-note", "Q and R are rounded up to whole units.",
        rounding_note(r$Q_exact, r$Q, function(Q) r$K * r$lambda / Q + r$h * Q / 2, "would cost"), if (r$on_way == 0)
        " The lead time is shorter than the time between orders, so no earlier order is on the way when an order is placed." else
        paste0(" The lead time is ", count_text(r$tau / r$T, "cycle"), " long, so ", if (r$on_way == 1) "1 earlier order is" else paste(num_text(r$on_way), "earlier orders are"),
               " still on the way when an order is placed. ",
               "Only the rest of the lead time demand must come from the shelf: R = \u03bb\u03c4 - nQ = ", num_text(r$lead_demand), " - ", num_text(r$on_way),
               " x ", num_text(r$Q), " = ", units_text(r$R_exact), if (r$R_exact != r$R) paste0(", rounded up to ", units_text(r$R)), "."))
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
      ok <- it$demand > 0 & K > 0 & h > 0
      p <- lapply(which(ok), function(i) eoq_policy(K[i], it$demand[i], h[i], lead[i] / per_year(unit, wd)))
      column <- function(f) { x <- rep(NA_real_, nrow(it)); x[ok] <- vapply(p, f, numeric(1)); x }    # one result of every item
      cost <- function(name) column(function(p) round_small(p$costs[[name]]))
      out <- data.frame("Item code" = it$item, "Annual demand" = it$demand, K = K, h = h, lead = lead,
                        "Order quantity Q" = column(function(p) p$Q), "Reorder point R" = column(function(p) p$R),
                        "Orders on the way" = column(function(p) p$on_way), "Orders per year" = column(function(p) round_small(1 / p$T)),
                        "Ordering cost" = cost("ordering"), "Holding cost" = cost("holding"), "Total annual cost" = cost("total"),
                        Note = ifelse(ok, from_screen, "demand, K and h must be larger than 0"), check.names = FALSE)
      names(out)[5] <- paste0("Lead time (", unit, "s)")
      out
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
