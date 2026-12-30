# =====================================================================
# Topic: Inventory planning - single period model (newsvendor)
# Nahmias, Chapter 5
#
#   c = unit cost, r = selling price, v = salvage value,
#   g = penalty cost for a lost customer (optional)
#   Overage cost   c_o = c - v         (one unit too many)
#   Underage cost  c_u = r - c + g     (one unit too few)
#   Critical ratio CR = c_u / (c_u + c_o);  Q* satisfies F(Q*) = CR
#     normal demand:   Q* = mean + z x standard deviation, rounded up
#     discrete demand: the smallest Q with F(Q) >= CR
#   Starting inventory u: order Q* - u if u < Q*, otherwise nothing.
#   Expected cost  G(Q) = c_o E[units left over] + c_u E[units short]
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------
newsvendor_costs <- function(c, r, v, g = 0) {
  co <- c - v; cu <- r - c + g
  list(co = co, cu = cu, ratio = cu / (cu + co))
}

# z with P(Z <= z) = critical ratio. The smaller tail is used: a ratio of 1 - 1e-20 would
# be rounded to 1, which has no z value.
newsvendor_z <- function(k) if (k$cu < k$co) qnorm(k$cu / (k$cu + k$co)) else qnorm(k$co / (k$cu + k$co), lower.tail = FALSE)

# Expected units short and left over when Q units are available.
expected_normal <- function(Q, mean, sd) {
  z <- (Q - mean) / sd
  short <- max(0, sd * (dnorm(z) - z * pnorm(z, lower.tail = FALSE)))
  c(short = short, left = Q - mean + short)
}
expected_discrete <- function(Q, x, f) c(short = sum(pmax(x - Q, 0) * f), left = sum(pmax(Q - x, 0) * f))

newsvendor_discrete_q <- function(x, f, ratio) x[which(cumsum(f) >= ratio - 1e-12)[1]]

# Demand table -> probabilities. Accepts probabilities (sum 1), percentages
# (sum 100) or frequencies (whole numbers, e.g. "sold on 5 days").
demand_distribution <- function(x, f) {
  total <- sum(f)
  validate(need(total > 0, "Enter the probabilities of the demand values."))
  note <- NULL
  if (abs(total - 1) > 0.001 && abs(total - 100) > 0.1) {
    validate(need(all(f == round(f)), paste0("The probabilities add up to ", num_text(total, 4), "; they must add up to 1.")))
    note <- paste0("The second column adds up to ", num_text(total), ", so it was read as frequencies (number of periods) and divided by the total.")
  }
  g <- tapply(f / total, x, sum)               # equal demand values are added together
  list(x = as.numeric(names(g)), f = as.numeric(g), note = note)
}

newsvendor_example <- function() as_grid(data.frame(
  Demand = c(0, 4:19, 22), Frequency = c(1, 3, 1, 2, 2, 4, 6, 2, 5, 4, 1, 5, 5, 1, 3, 3, 3, 1)))


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
newsvendor_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      formula_box(c("\\(c_o = c - v, \\quad c_u = r - c + g\\)",
                    "\\(F(Q^*) = \\dfrac{c_u}{c_u + c_o}, \\quad Q^* = \\mu + z\\sigma\\)")),
      item_input_ui(ns("items")),
      h4("Costs"),
      numericInput(ns("nv_cost"), "Unit cost c", 0.25, min = 0),
      numericInput(ns("price"), "Selling price r", 0.75, min = 0),
      numericInput(ns("salvage"), "Salvage value v", 0.10, min = 0),
      numericInput(ns("penalty"), "Penalty for a lost customer g (optional)", 0, min = 0),
      h4("Demand in the period"),
      radioButtons(ns("dist"), "Distribution", c("Normal" = "normal", "Discrete table" = "discrete")),
      conditionalPanel("input.dist == 'normal'", ns = ns,
        numericInput(ns("mu"), "Mean \u03bc", 11.73, min = 0),
        numericInput(ns("sigma"), "Standard deviation \u03c3", 4.74, min = 0)),
      conditionalPanel("input.dist == 'discrete'", ns = ns,
        fileInput(ns("demand_file"), "Upload a demand table (.xlsx, .xls or .csv)", accept = c(".xlsx", ".xls", ".csv")),
        grid_input_ui(ns("table"), "Demand values and their probability",
                      hint = "Probabilities (sum 1), percentages (sum 100) or frequencies. You can paste a block copied from Excel."),
        actionLink(ns("example_table"), "Load example data", class = "template-link")),
      h4("Stock"),
      numericInput(ns("start"), "Starting inventory u", 0, min = 0)
    ),
    mainPanel(
      div(class = "result-title", "Single period model (newsvendor)"),
      uiOutput(ns("summary")),
      uiOutput(ns("note")),
      uiOutput(ns("kpis")),
      plotOutput(ns("plot"), height = "360px"),
      table_head("Results", excel_button(ns("download"))),
      uiOutput(ns("result_table")),
      uiOutput(ns("table_title")),
      uiOutput(ns("dist_table"))
    )
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
newsvendor_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    item_input_server("items", function(row, lead_unit) {
      put <- function(id, v) if (!is.null(v) && !is.na(v)) updateNumericInput(session, id, value = v)
      put("nv_cost", row$unit_cost); put("price", row$price); put("salvage", row$salvage); put("mu", row$mean); put("sigma", row$sd)
      if (is.null(row$price) || is.na(row$price))
        showNotification("The item list has no selling price for this item: enter the price, the salvage value and the demand of the period here.", type = "message")
    }, auto = FALSE)
    tab <- grid_input_server("table", newsvendor_example())
    observeEvent(input$example_table, tab$set(newsvendor_example()))
    observeEvent(input$demand_file, {
      df <- tryCatch(read_data_file(input$demand_file$datapath, input$demand_file$name), error = function(e) NULL)
      if (is.null(df) || ncol(df) < 2 || nrow(df) < 1) {
        showNotification("The demand table needs two columns: demand and probability (or frequency).", type = "error"); return()
      }
      df <- df[, 1:2]; names(df) <- c("Demand", if (grepl("freq|count|days", tolower(names(df)[2]))) "Frequency" else "Probability")
      tab$set(as_grid(df))
    })

    result <- reactive({
      c <- check_number(input$nv_cost, "The unit cost c"); price <- check_number(input$price, "The selling price r")
      salvage <- check_number(input$salvage, "The salvage value v", TRUE)
      g <- if (is.null(input$penalty) || is.na(input$penalty)) 0 else check_number(input$penalty, "The penalty cost", TRUE)
      u <- check_number(input$start, "The starting inventory u", TRUE)
      k <- newsvendor_costs(c, price, salvage, g)
      validate(need(k$co > 0, "The salvage value must be smaller than the unit cost; otherwise there is no loss on unsold units."),
               need(k$cu > 0, "The selling price (plus the penalty) must be larger than the unit cost; otherwise it is best to order nothing."))
      if (input$dist == "normal") {
        mu <- check_number(input$mu, "The mean demand"); sd <- check_number(input$sigma, "The standard deviation")
        z <- newsvendor_z(k); exact <- mu + z * sd; Q <- max(0, ceil_units(exact))
        d <- list(mu = mu, sd = sd, z = z, F = pnorm((Q - mu) / sd), expected = function(q) expected_normal(q, mu, sd))
      } else {
        m <- drop_empty_rows(tab$values())
        validate(need(nrow(m) >= 1, "Enter the demand table."))
        x <- grid_numbers(m, "Demand table")
        dd <- demand_distribution(x[, 1], x[, 2])
        exact <- newsvendor_discrete_q(dd$x, dd$f, k$ratio); Q <- ceil_units(exact)
        d <- c(dd, list(F = sum(dd$f[dd$x <= Q]), expected = function(q) expected_discrete(q, dd$x, dd$f)))
      }
      order <- max(0, ceil_units(Q - u))       # whole units, also when u is fractional
      level <- u + order                       # units available after ordering
      e <- d$expected(level)
      c(k, d, list(normal = input$dist == "normal", exact = exact, Q = Q, u = u, order = order, level = level,
                   e = e, cost_o = k$co * e[["left"]], cost_u = k$cu * e[["short"]]))
    })

    output$summary <- render_summary(result, function(r) paste0(
      if (r$order > 0) paste0("Order ", units_text(r$order), " once, before the period starts") else
        if (r$u > 0) paste0("Order nothing: the starting inventory of ", units_text(r$u), " is enough (Q* = ", num_text(r$Q), ")") else "Order nothing (Q* = 0)",
      if (r$order > 0 && r$u > 0) paste0(" (Q* = ", num_text(r$Q), " minus the ", units_text(r$u), " in stock)"),
      "; the expected cost of this policy is ", num_text(r$cost_o + r$cost_u), "."))
    output$note <- renderUI({
      r <- quiet(result)
      if (r$normal && r$Q > r$exact + 1e-6)
        note_box(paste0("Exact Q* = ", num_text(r$exact), "; it is rounded up to ", num_text(r$Q), " whole unit", if (r$Q != 1) "s", ".",
                        if (r$u <= floor(r$exact)) rounding_note(r$exact, r$level, function(q) { e <- r$expected(q); r$co * e[["left"]] + r$cu * e[["short"]] },
                                                                 "would have an expected cost of")))
      else note_box(r$note)
    })   
    output$kpis <- renderUI({
      r <- quiet(result)
      div(class = "kpi-row",
          kpi_tile("Optimal quantity Q*", num_text(r$Q), if (r$normal) "rounded up to whole units" else "units"), kpi_tile("Units to order", num_text(r$order), paste("starting inventory", num_text(r$u))),
          kpi_tile("Critical ratio", num_text(r$ratio, 4)), kpi_tile("Expected cost", num_text(r$cost_o + r$cost_u), "overage + underage"))
    })
    results <- function(r) data.frame(
      Result = c("Overage cost c_o", "Underage cost c_u", "Critical ratio c_u / (c_u + c_o)", if (r$normal) c("z value", "Exact Q"),
                 if (r$normal) "Optimal quantity Q* (rounded up to whole units)" else "Optimal quantity Q* (whole units)", "F(Q*): probability of meeting all demand", "Starting inventory u", "Units to order",
                 "Expected units left over", "Expected units short", "Expected overage cost", "Expected underage cost", "Expected total cost"),
      Value = unname(c(r$co, r$cu, r$ratio, if (r$normal) c(r$z, r$exact), r$Q, r$F, r$u, r$order, r$e[["left"]], r$e[["short"]],
                       r$cost_o, r$cost_u, r$cost_o + r$cost_u)))
    output$result_table <- renderUI(result_table(results(quiet(result)), 4))

    dist_table <- function(r) data.frame(Demand = r$x, "Probability f(Q)" = round_small(r$f, 4), "Cumulative F(Q)" = round(cumsum(r$f), 4),
                                         Decision = ifelse(r$x == r$exact, "Q*: first F(Q) \u2265 critical ratio", ""), check.names = FALSE)
    output$table_title <- renderUI(if (!quiet(result)$normal) p(class = "result-note", style = "margin-top: 18px;", "Demand distribution"))
    output$dist_table <- renderUI({
      r <- quiet(result); if (r$normal) return(NULL)
      t <- dist_table(r); result_table(t, 4, marks = mark_rows(t, r$x == r$exact))
    })
    output$plot <- renderPlot({
      r <- quiet(result)
      plot_setup()
      if (r$normal) {
        x <- seq(min(r$mu - 4 * r$sd, r$exact), max(r$mu + 4 * r$sd, r$exact), length.out = 400); y <- dnorm(x, r$mu, r$sd)
        plot_frame(range(x), c(0, max(y) * 1.2), xlab = "Demand", ylab = "Density")
        left <- x <= r$exact
        polygon(c(x[left], r$exact, x[1]), c(y[left], 0, 0), col = adjustcolor(app_colors$series[1], 0.25), border = NA)
        lines(x, y, col = app_colors$series[1], lwd = 2.5)
        lines(rep(r$exact, 2), c(0, max(y) * 1.05), col = app_colors$series[2], lwd = 2.5)
        text_beside(r$exact, max(y) * 1.05, paste0("Q* = ", num_text(r$exact), c(paste(", rounded up to", num_text(r$Q)), "")), cex = 0.85, col = app_colors$ink)
        plot_legend(c("Demand distribution", paste0("Area = critical ratio ", num_text(r$ratio, 3)), "Q*"),
                    c(app_colors$series[1], adjustcolor(app_colors$series[1], 0.4), app_colors$series[2]), pch = c(NA, 15, NA), lty = c(1, NA, 1))
      } else {
        F <- cumsum(r$f); lo <- min(r$x); hi <- max(r$x); pad <- max(0.05 * (hi - lo), 0.5)
        plot_frame(c(lo - pad, hi + pad), c(0, 1.15), xlab = "Demand", ylab = "Probability")
        segments(r$x, 0, r$x, r$f, col = ifelse(r$x == r$exact, app_colors$series[2], app_colors$series[1]), lwd = 7, lend = 1)
        lines(c(lo - pad, r$x, hi + pad), c(0, F, 1), type = "s", col = app_colors$series[3], lwd = 2.2)
        abline(h = r$ratio, lty = 2, col = app_colors$ink_2)
        lines(rep(r$exact, 2), c(0, F[r$x == r$exact]), col = app_colors$series[2], lwd = 1.6)
        text(lo - pad, r$ratio, paste("critical ratio", num_text(r$ratio, 3)), adj = c(0, -0.5), cex = 0.8, col = app_colors$ink_2)
        plot_legend(c("Probability f(Q)", "Cumulative F(Q)", "Q*"), app_colors$series[c(1, 3, 2)], pch = c(15, NA, 15), lty = c(NA, 1, NA))
      }
    }, bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)
    output$download <- download_excel("newsvendor", function() {
      r <- result(); c(list(Results = results(r)), if (!r$normal) list(`Demand distribution` = dist_table(r)))
    })
  })
}
