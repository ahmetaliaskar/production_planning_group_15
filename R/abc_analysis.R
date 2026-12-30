# =====================================================================
# Topic: Inventory planning - ABC analysis
# Nahmias, Chapter 5
#
#   1. Annual $ volume of an item = annual demand x unit cost
#   2. Sort the items from the largest to the smallest $ volume
#   3. Add up the share of each item (cumulative %)
#   4. Items are class A until the cumulative % reaches the A limit (80%),
#      then class B until it reaches the B limit (95%), then class C. The item
#      that reaches a limit still belongs to the higher class, as in the class
#      example (110 with 60.5% is A, 104 with 85.4% is B).
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------
abc_classify <- function(items, limit_a = 80, limit_b = 95) {
  volume <- items$demand * items$unit_cost
  o <- order(-volume)
  share <- 100 * volume[o] / sum(volume); cum <- cumsum(share)
  before <- c(0, cum[-length(cum)])            # cumulative % before the item is added
  class <- ifelse(before < limit_a - 1e-10, "A", ifelse(before < limit_b - 1e-10, "B", "C"))
  data.frame(rank = seq_along(o), item = items$item[o], demand = items$demand[o], unit_cost = items$unit_cost[o],
             volume = volume[o], share = share, cum = cum, class = class)
}

abc_summary <- function(t) {
  k <- c("A", "B", "C"); n <- vapply(k, function(x) sum(t$class == x), 0); v <- vapply(k, function(x) sum(t$volume[t$class == x]), 0)
  data.frame(Class = k, Items = n, "% of items" = 100 * n / nrow(t), "Annual $ volume" = v, "% of $ volume" = 100 * v / sum(v),
             check.names = FALSE, row.names = NULL)
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
abc_analysis_ui <- function(id) {
  ns <- NS(id)
  tool_page(cols = c(1.6, 1),
    formula = c("Annual $ volume = annual demand x unit cost", "Items are sorted by $ volume; the cumulative % gives the class."),
    settings = list(
      set_card("Item data", class = "set-data", item_input_ui(ns("items"), select = FALSE)),
      set_card("Class limits (cumulative % of $ volume)",
      numericInput(ns("limit_a"), "Class A up to (%)", 80, min = 1, max = 100),
      numericInput(ns("limit_b"), "Class B up to (%)", 95, min = 1, max = 100))
    ),
      stage(top = tagList(uiOutput(ns("empty")), uiOutput(ns("summary"))), plot = plotOutput(ns("pareto"), height = "360px")),
      h4("Classes"),
      uiOutput(ns("class_table")),
      table_head("Items", excel_button(ns("download")), csv_button(ns("download_csv"))),
      uiOutput(ns("item_table"))
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
abc_analysis_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    store <- item_input_server("items")
    output$empty <- renderUI(if (is.null(store()))
      empty_state("Drop an item list here (Excel or .csv)", "Columns: item code, annual demand, unit cost - or use 'Load example data'."))

    result <- reactive({
      req(store())
      a <- check_number(input$limit_a, "The class A limit"); b <- check_number(input$limit_b, "The class B limit")
      validate(need(a >= 1, "The class A limit must be at least 1%."),
               need(a < b && b <= 100, "The class limits must increase: A limit < B limit <= 100%."),
               need(sum(store()$data$demand * store()$data$unit_cost) > 0, "The total $ volume is 0: check the demand and unit cost columns."))
      list(t = abc_classify(store()$data, a, b), a = a, b = b)
    })
    output$summary <- render_summary(result, function(r) {
      s <- abc_summary(r$t)
      paste0(s$Items[1], " of ", count_text(nrow(r$t), "item"), if (s$Items[1] == 1) " is class A and makes up " else " are class A and make up ", num_text(s[["% of $ volume"]][1], 1),
             "% of the annual $ volume (", num_text(sum(r$t$volume), 0), "): control ", if (s$Items[1] == 1) "this item" else "these items", " most closely.")
    })
    item_table <- function() {
      t <- result()$t
      data.frame(Rank = t$rank, "Item code" = t$item, "Annual demand" = t$demand, "Unit cost" = t$unit_cost, "Annual $ volume" = t$volume,
                 "% of total" = round(t$share, 2), "Cumulative %" = round(t$cum, 2), Class = t$class, check.names = FALSE)
    }
    output$class_table <- renderUI(result_table(abc_summary(quiet(result)$t)))
    output$item_table <- renderUI({
      r <- quiet(result); t <- item_table()
      m <- matrix("", nrow(t), ncol(t)); m[, ncol(t)] <- paste0("class", t$Class)
      result_table(t, marks = m)
    })
    output$pareto <- renderPlot(on_stage({
      t <- quiet(result)$t; r <- result(); n <- nrow(t)
      cols <- app_colors$series[c(A = 1, B = 2, C = 6)]; names(cols) <- c("A", "B", "C")
      top <- max(t$volume) * 1.18
      plot_setup(mar = c(if (n <= 40) 5.5 else 4, 6, 2.6, 4))
      plot_frame(c(0.4, n + 0.6), c(0, top), xlab = if (n <= 40) "" else "Items, largest $ volume first", xaxt = "n")
      title(ylab = "Annual $ volume", line = 4.6)
      rect(seq_len(n) - 0.42, 0, seq_len(n) + 0.42, t$volume, col = cols[t$class], border = NA)
      if (n <= 40) axis(1, at = seq_len(n), labels = short_name(t$item, 16), las = 2, lwd = 0, cex.axis = 0.75)
      s <- max(t$volume) / 100                                   # right axis: cumulative %
      abline(h = c(r$a, r$b) * s, lty = 3, col = app_colors$muted)
      lines(seq_len(n), t$cum * s, col = app_colors$series[3], lwd = 2.2)
      points(seq_len(n), t$cum * s, pch = 16, cex = if (n <= 40) 0.9 else 0.4, col = app_colors$series[3])
      axis(4, at = seq(0, 100, 20) * s, labels = paste0(seq(0, 100, 20), "%"), lwd = 0)
      plot_legend(c("Class A", "Class B", "Class C", "Cumulative %"), c(cols, app_colors$series[3]), pch = c(15, 15, 15, 16), lty = NA)
    }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)
    output$download <- download_excel("abc_analysis", function() list(Items = item_table(), Classes = abc_summary(result()$t)))
    output$download_csv <- download_csv("abc_analysis", item_table)
  })
}
