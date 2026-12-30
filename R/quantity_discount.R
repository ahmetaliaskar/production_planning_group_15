# =====================================================================
# Topic: Inventory planning - all-units quantity discount
# Nahmias, Chapter 4
#
#   The unit price c_j applies to ALL units when the order quantity is in
#   price range j. Annual cost including the purchase cost:
#     G_j(Q) = lambda c_j + K lambda / Q + h_j Q / 2,   h_j = I c_j  (or h)
#   1. Compute the EOQ of every price.
#   2. The EOQ is realizable if it lies inside its own price range.
#   3. Candidate quantity: the EOQ if realizable; the start of the range if
#      the EOQ is below it. If the EOQ is above the range, the range is
#      skipped (no candidate): ordering more at the next price is cheaper.
#   4. The candidate with the lowest annual cost is the best quantity.
#   Candidates are whole units (rounded up). If rounding up reaches the next
#   price break, the order gets the price of that range.
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------
# from: smallest quantity of each range, price: its unit price, h: holding cost
# per unit per year for each price.
discount_solve <- function(from, price, K, lambda, h) {
  to <- c(from[-1], Inf)                       # range j: from <= Q < to
  eoq <- sqrt(2 * K * lambda / h)
  realizable <- eoq >= from & eoq < to
  Q <- ifelse(realizable, ceil_units(eoq), ifelse(eoq < from, ceil_units(from), ceiling(to) - 1))
  Q <- pmax(Q, 1)
  Q[eoq >= to] <- NA                            # EOQ above the range: skip it, the next price is cheaper
  paid <- ifelse(is.na(Q), seq_along(from), pmax(findInterval(Q, from), 1))   # range whose price is paid for Q
  t <- data.frame(from = from, to = to, price = price, h = h, eoq = eoq, realizable = realizable, Q = Q, paid_price = price[paid],
                  purchase = lambda * price[paid], ordering = K * lambda / Q, holding = h[paid] * Q / 2)
  t$purchase[is.na(Q)] <- NA
  t$total <- t$purchase + t$ordering + t$holding
  best <- which.min(t$total)
  if (paid[best] > best && identical(Q[paid[best]], Q[best])) best <- paid[best]   # same order: show it in the row of the price paid
  list(table = t, best = best)
}

discount_example <- function() as_grid(data.frame("From quantity" = c(1, 500, 1000), "Unit price" = c(0.30, 0.29, 0.28), check.names = FALSE))


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
quantity_discount_ui <- function(id) {
  ns <- NS(id)
  tool_page(cols = c(1, 1.15, 1.6),
    formula = c("\\(G_j(Q) = \\lambda c_j + \\dfrac{K\\lambda}{Q} + \\dfrac{h_j Q}{2}\\)",
                    "\\(EOQ_j = \\sqrt{\\dfrac{2K\\lambda}{h_j}}, \\quad h_j = I c_j\\)"),
    settings = list(
      set_card("Item data", class = "set-stack", item_input_ui(ns("items"))),
      set_card("Price breaks",
      grid_input_ui(ns("breaks"), "Order quantity from ... and its unit price",
                    hint = "One row per price range, smallest quantity first. The price applies to all units of the order."),
      actionLink(ns("example_breaks"), "Load example data", class = "template-link")),
      set_card("Item", class = "set-item",
      number_with_unit(ns, "demand", "Demand \u03bb (units)", 600, "year"),
      numericInput(ns("order_cost"), "Ordering cost K (per order)", 8, min = 0),
      holding_ui(ns, h = 0.06, i = 20),
      lead_time_ui(ns, 2, "week"),
      work_days_ui(ns))
    ),
      stage(top = uiOutput(ns("summary")), kpis = uiOutput(ns("kpis")), plot = plotOutput(ns("plot"), height = "380px")),
      table_head("Comparison of the prices", excel_button(ns("download"))),
      uiOutput(ns("price_table")),
      uiOutput(ns("rounding")),
      p(class = "result-note", "EOQ above its range: the range is skipped (no candidate), because ordering more at the next lower price is cheaper.")
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
quantity_discount_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    item_input_server("items", function(row, lead_unit) fill_item_inputs(session, row, lead_unit), auto = FALSE)
    breaks <- grid_input_server("breaks", discount_example())
    observeEvent(input$example_breaks, {
      breaks$set(discount_example())
      updateNumericInput(session, "demand", value = 600); updateSelectInput(session, "demand_unit", selected = "year")
      updateNumericInput(session, "order_cost", value = 8); updateNumericInput(session, "hold_i", value = 20)
      updateRadioButtons(session, "hold_mode", selected = "ic")
      updateNumericInput(session, "lead", value = 2); updateSelectInput(session, "lead_unit", selected = "week")
    })

    result <- reactive({
      m <- drop_empty_rows(breaks$values())
      validate(need(nrow(m) >= 1, "Enter the price breaks."))
      x <- grid_numbers(m, "Price breaks")
      from <- x[, 1]; price <- x[, 2]
      validate(need(all(diff(from) > 0), "The price breaks are not in increasing order: each 'From quantity' must be larger than the one above it."),
               need(from[1] <= 1, "The first price range must start at 0 or 1 unit."),
               need(all(price > 0), "Every unit price must be larger than 0."),
               need(all(diff(price) < 0), "The unit prices must decrease: a larger order quantity must have a lower unit price."))
      wd <- read_work_days(input)
      lambda <- check_number(input$demand, "The demand") * per_year(input$demand_unit, wd)
      K <- check_number(input$order_cost, "The ordering cost K")
      h <- rep_len(read_holding(input, price), length(price))
      tau <- check_number(input$lead, "The lead time", TRUE) / per_year(input$lead_unit, wd)
      s <- discount_solve(from, price, K, lambda, h); b <- s$table[s$best, ]
      c(s, list(K = K, lambda = lambda, wd = wd, row = b, T = b$Q / lambda, rp = reorder_point(b$Q, lambda, tau)))
    })

    output$summary <- render_summary(result, function(r)
      order_sentence(r$row$Q, r$rp, r$T, r$wd, price = paste0(" at a unit price of ", num_text(r$row$paid_price, 4))))
    output$kpis <- renderUI({
      r <- quiet(result)
      div(class = "kpi-row",
          kpi_tile("Best order quantity", num_text(r$row$Q), paste("unit price", num_text(r$row$paid_price, 4))),
          kpi_tile("Reorder point R", num_text(r$rp$R), paste0("units on hand", if (r$rp$on_way > 0) paste0(", ", num_text(r$rp$on_way), " on the way"))),
          kpi_tile("Orders per year", num_text(1 / r$T)),
          kpi_tile("Annual cost", num_text(r$row$total), "purchase + ordering + holding"))
    })

    price_table <- function(r) {
      t <- r$table; n <- nrow(t)
      rounded <- !is.na(t$Q) & t$paid_price < t$price
      decision <- ifelse(rounded, paste("rounded up, price paid:", num_text(t$paid_price, 4)), ifelse(t$eoq >= t$to, "skipped: the next price is cheaper", ""))
      decision[r$best] <- if (rounded[r$best]) paste0("best (", decision[r$best], ")") else "best"
      data.frame("Quantity range" = ifelse(is.finite(t$to), paste0(num_text(t$from), " to under ", num_text(t$to)), paste(num_text(t$from), "and above")),
                 "Unit price" = t$price, "h" = round_small(t$h, 4), EOQ = round_small(t$eoq, 2),
                 "Realizable" = ifelse(t$realizable, "yes", ifelse(t$eoq < t$from, "no - below the range", "no - above the range")),
                 "Candidate Q" = t$Q, "Total annual cost" = round_small(t$total, 2), "Purchase cost" = round_small(t$purchase, 2), "Ordering cost" = round_small(t$ordering, 2), "Holding cost" = round_small(t$holding, 2),
                 Decision = decision, check.names = FALSE)
    }
    output$price_table <- renderUI({ r <- quiet(result); t <- price_table(r); result_table(t, 4, marks = mark_rows(t, r$best)) })
    output$rounding <- renderUI({
      r <- quiet(result); t <- r$table; low <- floor(t$eoq)
      cost <- r$lambda * t$price + r$K * r$lambda / low + t$h * low / 2           # the EOQs rounded down
      j <- which(t$realizable & low >= pmax(1, t$from)); j <- j[which.min(cost[j])]
      p(class = "result-note", "Every candidate Q is rounded up to whole units.",
        if (length(j) == 1 && cost[j] < r$row$total && num_text(cost[j]) != num_text(r$row$total))
          paste0(" Rounding down to ", units_text(low[j]), " would cost ", num_text(cost[j]), " instead of ", num_text(r$row$total), "."))
    })

    output$plot <- renderPlot(on_stage({
      r <- quiet(result); t <- r$table; n <- nrow(t)
      cols <- many_colors(n)
      xmax <- 1.35 * max(t$from, t$Q, min(t$eoq), na.rm = TRUE)
      G <- function(j, Q) r$lambda * t$price[j] + r$K * r$lambda / Q + t$h[j] * Q / 2
      q <- seq(xmax / 400, xmax, length.out = 400)
      ends <- vapply(seq_len(n), function(j) G(j, xmax), 0)
      low <- min(vapply(seq_len(n), function(j) min(G(j, q)), 0)); high <- max(t$total, ends, na.rm = TRUE)
      span <- max(high - low, 0.02 * high)
      yr <- c(low - 0.25 * span, high + 0.75 * span)
      plot_setup(mar = c(4, 5.4, 3.4, 1)); plot_frame(c(0, xmax), yr, xlab = "Order quantity Q")
      title(ylab = "Total annual cost", line = 4)
      op <- par(xpd = FALSE)
      abline(v = t$from[-1], lty = 3, col = app_colors$muted)
      for (j in seq_len(n)) {
        show <- G(j, q) <= high + 0.45 * span            # leaves room for the legend
        lines(q[show], G(j, q[show]), col = adjustcolor(cols[j], 0.45), lty = 2, lwd = 1.4)
        inside <- show & q >= t$from[j] & q < t$to[j]
        lines(q[inside], G(j, q[inside]), col = cols[j], lwd = 3.2)
      }
      points(t$Q, t$total, pch = 21, bg = "#ffffff", col = cols, cex = 1.3, lwd = 2)
      points(t$Q[r$best], t$total[r$best], pch = 21, bg = app_colors$series[2], col = app_colors$ink, cex = 1.9)
      par(op)
      text_inside(t$Q[r$best], t$total[r$best], paste("best: Q =", num_text(t$Q[r$best])), cex = 0.82, pos = 1, offset = 0.8, font = 2, col = app_colors$ink)
      plot_legend(paste("Price", num_text(t$price, 4)), cols)
    }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)
    output$download <- download_excel("quantity_discount", function() list(Prices = price_table(result())))
  })
}
