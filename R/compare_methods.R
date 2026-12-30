# =====================================================================
# Topic: Comparing the forecasting methods on one series
#
# Every method is run with its best parameters (found with the same search
# as in its own tab, using the chosen criterion). For a fair comparison,
# all methods are then evaluated over the SAME periods: start ... n, where
# start = (largest MA length tried) + 1, so that every method has a forecast.
# Initial values of the smoothing methods come from a regression line.
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------

# Runs all methods. Returns results = a list of list(method, params, fitted, future),
# start = the first evaluated period and missing = why the other methods are not included.
compare_methods_run <- function(d, N, criterion, h) {
  n <- length(d)
  Nmax <- max(1, min(8, n - 3))
  out <- list(); missing <- character(0)
  add <- function(method, params, fitted, future) {
    validate(need(all(is.finite(future)), "no forecast can be calculated"))
    out[[length(out) + 1]] <<- list(method = method, params = params,
                                    fitted = fitted, future = future)
  }
  leave_out <- function(method, why) missing <<- c(missing, paste0(method, " (", sub("[.]$", "", why), ")"))
  try_add <- function(method, expr) tryCatch(expr, error = function(e)
    leave_out(method, if (inherits(e, "validation")) conditionMessage(e) else "cannot be calculated for this data"))
  seasons <- function(k) paste0("needs at least ", k * N, " observations for N = ", N)
  st <- regression_start(d)

  try_add("Moving average", {
    s <- moving_average_search(d, Nmax, criterion)
    F <- moving_average_forecast(d, s$N[1])
    add("Moving average", paste0("N = ", s$N[1]), F[1:n], rep(F[n + 1], h))
  })
  try_add("Weighted moving average", {
    k <- min(3, n - 2)
    g <- weight_grid(k, 0.05)
    s <- search_parameters(g, function(p) forecast_errors(
      d, weighted_moving_average_forecast(d, unname(p)), (k + 1):n), criterion)
    w <- unname(unlist(s[1, ]))[1:k]
    F <- weighted_moving_average_forecast(d, w)
    add("Weighted moving average", paste0("w = (", paste(w, collapse = ", "), ")"),
        F[1:n], rep(F[n + 1], h))
  })
  try_add("Simple exponential smoothing", {
    s <- search_parameters(data.frame(alpha = seq(0.01, 1, by = 0.01)), function(p)
      forecast_errors(d, exponential_smoothing_run(d, p[["alpha"]], st[["level"]])$F, 1:n),
      criterion)
    r <- exponential_smoothing_run(d, s$alpha[1], st[["level"]])
    add("Simple exponential smoothing", paste0("alpha = ", s$alpha[1]), r$F, rep(r$S[n], h))
  })
  try_add("Holt's method", {
    s <- search_smoothing_constants(c("alpha", "beta"), function(p) forecast_errors(
      d, holt_run(d, p[["alpha"]], p[["beta"]], st[["level"]], st[["slope"]])$F, 1:n), criterion)
    r <- holt_run(d, s$alpha[1], s$beta[1], st[["level"]], st[["slope"]])
    add("Holt's method", paste0("alpha = ", s$alpha[1], ", beta = ", s$beta[1]),
        r$F, r$S[n] + (1:h) * r$G[n])
  })
  if (n < N) leave_out("Seasonal factors", seasons(1)) else try_add("Seasonal factors", {
    r <- seasonal_factors_run(d, N)
    add("Seasonal factors (quick and dirty)", paste0("N = ", N),
        r$mean * r$factors[season_position(1:n, N)],
        r$mean * r$factors[season_position((n + 1):(n + h), N)])
  })
  if (n < 2 * N) leave_out("Seasonal decomposition", seasons(2)) else try_add("Seasonal decomposition", {
    r <- seasonal_decomposition_run(d, N)
    tf <- (n + 1):(n + h)
    add("Seasonal decomposition", paste0("N = ", N), r$fitted,
        (r$a + r$b * tf) * r$factors[season_position(tf, N)])
  })
  if (n < 2 * N) leave_out("Winters' method", seasons(2)) else try_add("Winters' method", {
    c0 <- winters_initial_factors(d, N, st[["level"]], st[["slope"]])
    s <- search_smoothing_constants(c("alpha", "beta", "gamma"), function(p) forecast_errors(
      d, winters_run(d, N, p[["alpha"]], p[["beta"]], p[["gamma"]],
                     st[["level"]], st[["slope"]], c0)$F, 1:n), criterion, coarse = 0.1)
    r <- winters_run(d, N, s$alpha[1], s$beta[1], s$gamma[1], st[["level"]], st[["slope"]], c0)
    tf <- (n + 1):(n + h)
    add("Winters' method",
        paste0("alpha = ", s$alpha[1], ", beta = ", s$beta[1], ", gamma = ", s$gamma[1]),
        r$F, (r$S[n] + (tf - n) * r$G[n]) * r$last_factors[season_position(tf, N)])
  })
  try_add("Box-Jenkins (ARIMA)", {
    # AIC chooses p and q for d = 0 and for d = 1; AIC values of different d are not
    # comparable, so d is chosen by the error measure over the same periods.
    s <- do.call(rbind, lapply(0:1, function(dd)
      head(box_jenkins_search(d, box_jenkins_grid("ARIMA", 2, dd, 2), TRUE, "AIC"), 1)))
    validate(need(!is.null(s), "no model could be estimated"))
    fits <- lapply(seq_len(nrow(s)), function(i) box_jenkins_fit(d, s$p[i], s$d[i], s$q[i], TRUE))
    err <- vapply(fits, function(f) forecast_errors(d, box_jenkins_fitted(d, f), (Nmax + 1):n)[[criterion]], 0)
    validate(need(any(!is.na(err)), "no model could be estimated"))
    k <- which.min(err); fit <- fits[[k]]
    add("Box-Jenkins (ARIMA)",
        paste0("ARIMA(", s$p[k], ",", s$d[k], ",", s$q[k], ")"),
        box_jenkins_fitted(d, fit), as.numeric(box_jenkins_predict(fit, n, h)$pred))
  })
  list(results = out, start = Nmax + 1, missing = missing)
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
compare_methods_ui <- function(id) {
  ns <- NS(id)
  tool_page(cols = c(1.75, 1.35, 0.62),
    formula = c("Every method is run with its best parameters.",
                "All methods are evaluated over the same periods."),
    settings = list(
      set_card("Data", class = "set-data", series_input_ui(ns("data"))),
      set_card("Comparison",
      numericInput(ns("N"), "Season length N",
                   value = 4, min = 2, step = 1),
      selectInput(ns("criterion"), "Compare by", choices = c("MAD", "MSE", "MAPE")),
      helpText("With hold-out periods the methods are ranked by their test error",
               "(fitted on the earlier periods only) - the fairest comparison."),
      helpText("Running all methods may take a few seconds.")),
      set_card("Forecast", horizon_ui(ns), holdout_ui(ns))
    ),
      stage(kpis = uiOutput(ns("kpis")), plot = plotOutput(ns("bar_plot"), height = "340px")),
      div(class = "table-head", h4("All methods"),
          downloadButton(ns("download"), "Download Excel", class = "btn-sm btn-outline-secondary")),
      tableOutput(ns("table")),
      p(class = "result-note", textOutput(ns("note"), inline = TRUE)),
      h4("Best method: actual demand and forecasts"),
      plotOutput(ns("best_plot"), height = "320px")
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
compare_methods_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    demand <- series_input_server("data", example_column = "Seasonal")
    # season length N from the period names / dates (monthly -> 12, quarterly -> 4, ...)
    auto_season_observe(input, session, demand)

    season <- reactive(check_whole(input$N, "The season length N", 2, 366))

    run <- reactive({
      d <- demand()
      validate(need(length(d) >= 6, "At least 6 observations are needed for a comparison."))
      N <- season(); h <- horizon(input)
      r <- withProgress(message = "Running all methods...",
                        compare_methods_run(d, N, input$criterion, h))
      validate(need(length(r$results) > 0 && (input$criterion != "MAPE" || any(d[r$start:length(d)] != 0)),
                    paste0("The methods cannot be compared by ", input$criterion, " for this data. Choose another error measure.")))
      r
    })

    # Hold-out: all methods fitted again on the first n - k periods
    test_run <- reactive({
      k <- holdout_k(input)
      if (k == 0) return(NULL)
      d <- as.numeric(demand()); n <- length(d)
      validate(need(n - k >= 6, "Too many hold-out periods: at least 6 periods must remain."),
               need(input$criterion != "MAPE" || any(d[(n - k + 1):n] != 0),
                    "The hold-out test cannot use MAPE: the demand of every hold-out period is 0. Choose MAD or MSE."))
      list(k = k, actual = d[(n - k + 1):n],
           run = withProgress(message = "Hold-out test...",
                              compare_methods_run(d[1:(n - k)], season(), input$criterion, k)))
    })

    table <- reactive({
      r <- run(); d <- demand(); periods <- r$start:length(d)
      tr <- test_run()
      rows <- lapply(r$results, function(m) {
        e <- forecast_errors(d, m$fitted, periods)
        row <- data.frame(Method = m$method, Parameters = m$params,
                          MAD = e[["MAD"]], MSE = e[["MSE"]], MAPE = e[["MAPE"]],
                          "Next forecast" = m$future[1], check.names = FALSE)
        if (!is.null(tr)) {
          mt <- Filter(function(x) x$method == m$method, tr$run$results)
          te <- if (length(mt)) mt[[1]]$future - tr$actual else rep(NA, tr$k)
          nz <- tr$actual != 0
          row[["Test MAD"]] <- mean(abs(te)); row[["Test MSE"]] <- mean(te^2)
          row[["Test MAPE"]] <- mean(abs(te[nz] / tr$actual[nz])) * 100
        }
        row
      })
      tab <- do.call(rbind, rows)
      key <- if (is.null(tr)) input$criterion else paste("Test", input$criterion)
      tab <- tab[order(tab[[key]], na.last = TRUE), ]
      rownames(tab) <- NULL
      attr(tab, "key") <- key
      validate(need(any(!is.na(tab[[key]])), paste0("The methods cannot be compared by ", key, " for this data. Choose another error measure or fewer hold-out periods.")))
      tab
    })

    best <- reactive({
      r <- run(); nm <- table()$Method[1]
      r$results[[which(vapply(r$results, `[[`, "", "method") == nm)]]
    })

    output$kpis <- renderUI({
      tab <- tryCatch(table(), error = function(e) e)
      if (inherits(tab, "error")) {
        if (nzchar(conditionMessage(tab))) return(warning_box(tab))
        return(empty_state("Drop an Excel or .csv file here to compare the methods",
                           "or click to choose a file - or use 'Load example data'."))
      }
      div(class = "kpi-row",
          kpi_tile("Best method", tab$Method[1], tab$Parameters[1]),
          kpi_tile(paste("Best", attr(tab, "key")),
                   paste0(fmt_num(tab[[attr(tab, "key")]][1], decimals(tab[[attr(tab, "key")]])), if (input$criterion == "MAPE") " %" else "")),
          kpi_tile("Its next-period forecast", fmt_num(tab[["Next forecast"]][1], decimals(demand()))))
    })

    output$bar_plot <- renderPlot(on_stage({
      tab <- table(); k <- attr(tab, "key")
      tab <- tab[!is.na(tab[[k]]), ]
      plot_ranking(tab$Method, tab[[k]], paste(k, "by method (lower is better)"), decimals(tab[[k]]))
    }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)

    output$table <- renderTable({
      tab <- table()
      tab$Method <- ifelse(seq_len(nrow(tab)) == 1, paste("\u2605", tab$Method), tab$Method)
      tab
    }, digits = function() decimals_mse(demand(), 3), na = "-")

    output$note <- renderText({
      r <- run()
      tr <- test_run()
      missing <- if (length(r$missing)) paste0(" Not included: ", paste(r$missing, collapse = "; "), ".")
      if (!is.null(tr)) {
        m <- length(demand()) - tr$k; short <- setdiff(tr$run$missing, r$missing)
        return(paste0("Ranked by the hold-out test: every method was fitted on the first ", m,
                      " periods and forecast the last ", tr$k,
                      ". The best method (\u2605) has the smallest ", attr(table(), "key"), ".",
                      if (length(short)) paste0(" No hold-out test with only ", m, " periods: ", paste(short, collapse = "; "), "."),
                      missing))
      }
      paste0("All methods are evaluated over periods ", period_label(demand(), r$start), " - ",
             period_label(demand(), length(demand())),
             ". The best method (\u2605) has the smallest ", input$criterion, ".", missing)
    })

    output$best_plot <- renderPlot({
      m <- best(); d <- demand(); n <- length(d); h <- length(m$future)
      yr <- range(c(d, m$fitted, m$future), na.rm = TRUE); yr <- yr + c(-0.04, 0.12) * diff(yr)
      plot_setup()
      plot_frame(c(1, n + h), yr, xlab = "Period", ylab = "Demand", xaxt = "n")
      axis_periods(d, h)
      lines(1:n, d, col = app_colors$ink_2, lwd = 2); points(1:n, d, pch = 16, col = app_colors$ink_2, cex = 0.9)
      lines(1:n, m$fitted, col = app_colors$series[1], lwd = 2, lty = 2)
      lines(c(n, (n + 1):(n + h)), c(m$fitted[n], m$future), col = app_colors$series[2], lwd = 2.5)
      points((n + 1):(n + h), m$future, pch = 21, bg = app_colors$series[2], col = app_colors$plot_bg, cex = 1.5)
      plot_legend(c("Actual demand", paste("One-step forecast -", m$method), "Future forecast"),
                  c(app_colors$ink_2, app_colors$series[1], app_colors$series[2]), lty = c(1, 2, 1))
    }, bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)

    output$download <- downloadHandler(
      filename = function() "forecasting_methods_comparison.xlsx",
      content = function(file) writexl::write_xlsx(list(Comparison = table()), file))
  })
}
