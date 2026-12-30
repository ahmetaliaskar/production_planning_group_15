# =====================================================================
# Topic: Box-Jenkins models - AR(p), MA(q), ARMA(p,q), ARIMA(p,d,q)
# Nahmias, Chapter 2
#
# AR(p):    D_t = mu + phi_1 D_{t-1} + ... + phi_p D_{t-p} + eps_t
# MA(q):    D_t = mu + eps_t - theta_1 eps_{t-1} - ... - theta_q eps_{t-q}
# ARMA:     both parts together
# ARIMA:    an ARMA(p,q) model for the series differenced d times
#           (d = 1: D_t - D_{t-1}, d = 2: difference of the differences).
#           With d = 1 the constant mu gives the series a trend; it is left out
#           with d = 2, where it would give a quadratic trend.
#
# Model identification: ACF and PACF plots
#   AR(p): PACF cuts off after lag p, ACF dies down
#   MA(q): ACF cuts off after lag q, PACF dies down
# Parameters are estimated with R's arima() (maximum likelihood).
# Note: R writes the MA part with "+" signs, so its ma coefficients
#       are -theta of the textbook form.
#
# The same module is used four times (AR, MA, ARMA, ARIMA tabs);
# `type` decides which orders the user can choose.
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------

# Fits the model; returns NULL if R cannot estimate it.
# R's arima() has no constant for a differenced series; for d = 1 it is added as
# a regression on t ("drift"), whose slope is the mean of the differences.
# "CSS-ML" takes the starting values of the maximum likelihood from a least-squares
# fit. When these are not stationary R stops with an error; the model is then
# estimated by maximum likelihood alone ("ML").
box_jenkins_fit <- function(d, p, dd, q, include_mean = TRUE) {
  # R's optimizer also fails for very large numbers (a demand of 250,000,000 units). Such a
  # series is fitted in a larger unit (100,000 units) and the result is converted back.
  size <- max(abs(d))
  if (is.finite(size) && size > 1e6) {
    unit <- 10^(floor(log10(size)) - 3)
    f <- box_jenkins_fit(d / unit, p, dd, q, include_mean)
    return(if (is.null(f)) NULL else box_jenkins_in_units(f, unit))
  }
  drift <- if (include_mean && dd == 1) cbind(drift = seq_along(d))
  fit <- function(method, maxit) {
    # do.call stores the values in the fit; predict() reads xreg from there
    f <- tryCatch(
      suppressWarnings(do.call(stats::arima, list(x = d, order = c(p, dd, q), xreg = drift,
                                                  include.mean = include_mean && dd == 0, method = method,
                                                  optim.control = list(maxit = maxit)))),
      error = function(e) NULL)
    if (is.null(f) || !is.finite(f$aic)) NULL else f
  }
  first <- fit("CSS-ML", 100)
  if (!is.null(first) && first$code == 0) return(first)
  second <- fit("ML", 1000)                 # no result yet, or the first fit has not converged
  if (is.null(first) || !is.null(second) && second$loglik > first$loglik) second else first
}

# The fit of d / unit written for d: AR and MA coefficients do not depend on the unit; the
# mean, the residuals and the state of the model are multiplied by it, sigma^2 by its square.
box_jenkins_in_units <- function(fit, unit) {
  k <- ifelse(names(fit$coef) %in% c("intercept", "drift"), unit, 1)
  fit$coef <- fit$coef * k
  if (length(k) > 0) fit$var.coef <- fit$var.coef * outer(k, k)
  fit$sigma2 <- fit$sigma2 * unit^2
  fit$residuals <- fit$residuals * unit; fit$model$a <- fit$model$a * unit
  fit$loglik <- fit$loglik - fit$nobs * log(unit); fit$aic <- fit$aic + 2 * fit$nobs * log(unit)
  fit
}

# Forecasts for the h periods after the n observed ones.
box_jenkins_predict <- function(fit, n, h) {
  if ("drift" %in% names(stats::coef(fit)))
    stats::predict(fit, n.ahead = h, newxreg = cbind(drift = n + 1:h))
  else stats::predict(fit, n.ahead = h)
}

# One-step forecasts in the data period: F_t = D_t - residual_t
box_jenkins_fitted <- function(d, fit) as.numeric(d - stats::residuals(fit))

# Standard errors of the coefficients (NA where R's variance estimate is negative).
box_jenkins_se <- function(fit) {
  v <- if (length(fit$var.coef) > 0) diag(fit$var.coef) else numeric(0)
  v[!is.finite(v) | v < 0] <- NA
  sqrt(v)
}

# Parameter estimates in the textbook form (the formulas on the screen):
#   theta_i = -(R's ma_i), because R writes the MA part with "+" signs
#   mu      = mean x (1 - phi_1 - ... - phi_p), because R's "intercept" is
#             the mean of the series (d = 1: "drift" is the mean of the
#             differences), not the constant of the equation
box_jenkins_coef_table <- function(fit) {
  est <- stats::coef(fit)
  if (length(est) == 0) return(data.frame(Note = "The model has no coefficients."))
  V  <- fit$var.coef
  se <- box_jenkins_se(fit)
  nm <- names(est)
  is_ar <- grepl("^ar[0-9]+$", nm)
  is_ma <- grepl("^ma[0-9]+$", nm)
  is_mean <- nm %in% c("intercept", "drift")
  
  label <- nm
  label[is_ar] <- sub("^ar", "phi_", nm[is_ar])
  label[is_ma] <- sub("^ma", "theta_", nm[is_ma])
  value <- est
  value[is_ma] <- -est[is_ma]
  
  if (any(is_mean)) {
    m <- est[is_mean]
    label[is_mean] <- "mu (constant)"
    value[is_mean] <- m * (1 - sum(est[is_ar]))
    # standard error of mu (delta method)
    g <- numeric(length(est))
    g[is_ar] <- -m
    g[is_mean] <- 1 - sum(est[is_ar])
    var_mu <- drop(t(g) %*% V %*% g)
    se_mu <- if (isTRUE(var_mu >= 0)) sqrt(var_mu) else NA
    if (any(is_ar)) {                     # also show the mean of the series
      label <- c(label, if ("drift" %in% nm) "Mean of the differences" else "Mean of the series")
      value <- c(value, m)
      se    <- c(se, se[is_mean])
    }
    se[which(is_mean)] <- se_mu
  }
  data.frame(Coefficient = label, Estimate = unname(value),
             "Std. error" = unname(se), "t value" = unname(ifelse(se > 0, value / se, NA)),
             check.names = FALSE)
}

# Which (p, d, q) combinations to try for each model type. For ARIMA the user
# chooses d: AIC values of models with different d cannot be compared.
box_jenkins_grid <- function(type, pmax, d, qmax) {
  g <- switch(type,
    AR    = expand.grid(p = 1:pmax, d = 0, q = 0),
    MA    = expand.grid(p = 0, d = 0, q = 1:qmax),
    ARMA  = expand.grid(p = 1:pmax, d = 0, q = 1:qmax),
    ARIMA = expand.grid(p = 0:pmax, d = d, q = 0:qmax))
  g <- g[rowSums(g) > 0, , drop = FALSE]
  validate(need(nrow(g) > 0, "Choose at least one order greater than 0."))
  g
}

# Every model of the grid that has enough observations, best first.
# attr(, "failed"): number of models R could not estimate.
box_jenkins_search <- function(d, grid, include_mean, criterion) {
  grid <- grid[length(d) > rowSums(grid) + 2, , drop = FALSE]
  rows <- lapply(seq_len(nrow(grid)), function(i) {
    p <- grid$p[i]; dd <- grid$d[i]; q <- grid$q[i]
    fit <- box_jenkins_fit(d, p, dd, q, include_mean)
    if (is.null(fit)) return(NULL)
    err <- forecast_errors(d, box_jenkins_fitted(d, fit), (dd + 1):length(d))
    data.frame(p = p, d = dd, q = q, AIC = fit$aic,
               MAD = err[["MAD"]], MSE = err[["MSE"]], MAPE = err[["MAPE"]])
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) return(NULL)
  out <- out[order(out[[criterion]]), , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "failed") <- nrow(grid) - nrow(out)
  out
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
box_jenkins_ui <- function(id, type = "ARIMA") {
  ns <- NS(id)
  has_p <- type %in% c("AR", "ARMA", "ARIMA")
  has_d <- type == "ARIMA"
  has_q <- type %in% c("MA", "ARMA", "ARIMA")
  min_order <- if (type == "ARIMA") 0 else 1
  formula_text <- switch(type,
    AR    = c("\\(D_t = \\mu + \\sum_{i=1}^{p} \\phi_i D_{t-i} + \\epsilon_t\\)",
              "PACF cuts off after lag \\(p\\)."),
    MA    = c("\\(D_t = \\mu + \\epsilon_t - \\sum_{i=1}^{q} \\theta_i \\epsilon_{t-i}\\)",
              "ACF cuts off after lag \\(q\\)."),
    ARMA  = c("\\(D_t = \\mu + \\sum_{i=1}^{p} \\phi_i D_{t-i} + \\epsilon_t - \\sum_{i=1}^{q} \\theta_i \\epsilon_{t-i}\\)"),
    ARIMA = c("\\(U_t = \\mu + \\sum_{i=1}^{p} \\phi_i U_{t-i} + \\epsilon_t - \\sum_{i=1}^{q} \\theta_i \\epsilon_{t-i}\\)",
              "\\(U_t = \\nabla^d D_t, \\quad \\nabla D_t = D_t - D_{t-1}\\)"))

  sidebarLayout(
    sidebarPanel(
      formula_box(formula_text),
      series_input_ui(ns("data")),
      if (has_d) numericInput(ns("d"), "d (number of differences)", value = 1,
                              min = 0, max = 2, step = 1),
      parameter_mode_ui(ns,
        manual = tagList(
          if (has_p) numericInput(ns("p"), "p (AR order)", value = 1,
                                  min = min_order, max = 6, step = 1),
          if (has_q) numericInput(ns("q"), "q (MA order)", value = 1,
                                  min = min_order, max = 6, step = 1)
        ),
        auto = tagList(
          if (has_p) numericInput(ns("pmax"), "Largest p to try", value = 3,
                                  min = 1, max = 6, step = 1),
          if (has_q) numericInput(ns("qmax"), "Largest q to try", value = 3,
                                  min = 1, max = 6, step = 1),
          if (has_d) helpText("p and q are searched for the d entered above: AIC values are",
                              "only comparable between models with the same d.")
        ),
        criteria = c("AIC", "MAD", "MSE", "MAPE")
      ),
      checkboxInput(ns("mean"), if (has_d) "Include a constant (not used with d = 2)" else "Include a constant (mean)", value = TRUE),
      horizon_ui(ns),
      holdout_ui(ns)
    ),
    mainPanel(
      forecast_results_ui(ns, extra = tagList(
        h4("Model identification: ACF and PACF"),
        plotOutput(ns("acf_plot"), height = if (has_d) "460px" else "260px"),
        h4("Parameter estimates"),
        fluidRow(column(7, tableOutput(ns("coef_table"))),
                 column(5, tableOutput(ns("model_table"))))
      ))
    )
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
box_jenkins_server <- function(id, type = "ARIMA") {
  moduleServer(id, function(input, output, session) {
    # each tab's example is a series simulated from that tab's model
    demand <- series_input_server("data",
                                  example_column = c(AR = "AR(1)", MA = "MA(1)", ARMA = "ARMA(1,1)",
                                                     ARIMA = "ARIMA(1,1,0)")[[type]],
                                  example_data = example_box_jenkins_data)
    include_mean <- reactive(isTRUE(input$mean))
    # An order typed by the user; an order that the model type does not have is 0.
    orders <- c("d"[type == "ARIMA"], c("p", "pmax")[type != "MA"], c("q", "qmax")[type != "AR"])
    min_order <- if (type == "ARIMA") 0 else 1
    get_order <- function(name, label, min = min_order, max = 6) {
      if (name %in% orders) check_whole(input[[name]], label, min, max) else 0L
    }

    # Chooses the orders, fits the model on data d and forecasts h periods
    # (also used for the hold-out test).
    compute <- function(d, h) {
      n <- length(d)
      validate(need(stats::sd(d) > 0, "All demand values are equal: a Box-Jenkins model cannot be estimated."))
      search <- NULL
      dd <- get_order("d", "d", 0, 2)
      validate(need(n > dd + 2, "Not enough observations for this d."))
      if (dd > 0) validate(need(stats::sd(diff(d, differences = dd)) > 1e-12 * max(abs(d)),
        paste0("With d = ", dd, " all differences are equal, so no random part is left to model. Choose a smaller d, or use Holt's method.")))
      if (input$mode == "manual") {
        p  <- get_order("p", "p"); q <- get_order("q", "q")
        validate(need(p + q + dd > 0, "Choose at least one order greater than 0."))
      } else {
        grid <- box_jenkins_grid(type, get_order("pmax", "The largest p"), dd, get_order("qmax", "The largest q"))
        search <- withProgress(message = "Fitting models...",
                               box_jenkins_search(d, grid, include_mean(), input$criterion))
        validate(need(!is.null(search), "No model could be estimated for this data: there are too few observations or the values hardly change."))
        validate(need(any(!is.na(search[[input$criterion]])), paste0(input$criterion, " cannot be calculated for this data. Choose another measure.")))
        p <- search$p[1]; q <- search$q[1]
      }
      validate(need(n > p + dd + q + 2, "Not enough observations for these orders."))
      fit <- box_jenkins_fit(d, p, dd, q, include_mean())
      validate(need(!is.null(fit), "R could not estimate this model. Try other orders."))
      pr <- box_jenkins_predict(fit, n, h)
      failed <- attr(search, "failed")
      note <- c(
        if (isTRUE(failed > 0)) paste0(failed, " of the ", nrow(search) + failed, " models could not be estimated by R and ", if (failed == 1) "is" else "are", " not in the search table."),
        if (fit$code != 0) "R stopped before the estimates had fully converged: a model with fewer parameters may be better.",
        if (anyNA(box_jenkins_se(fit))) "Some standard errors (-) cannot be calculated: the model has too many parameters for this series or needs a larger d.")
      list(method  = paste0(type, " model: ARIMA(", p, ",", dd, ",", q, ")"),
           d = d, fitted = box_jenkins_fitted(d, fit),
           future  = as.numeric(pr$pred),
           future_lower = as.numeric(pr$pred - 1.96 * pr$se),
           future_upper = as.numeric(pr$pred + 1.96 * pr$se),
           periods = (dd + 1):n,
           params  = data.frame(Parameter = c("p", "d", "q"), Value = c(p, dd, q)),
           search  = search, note = note,
           model   = list(fit = fit, p = p, d = dd, q = q))
    }
    result <- reactive(add_holdout(compute(demand(), horizon(input)), input, compute))
    model <- reactive(result()$model)

    output$acf_plot <- renderPlot({
      d <- demand()
      dd <- get_order("d", "d", 0, 2)
      series <- list("Series" = d)
      if (dd >= 1) series[["1st difference"]] <- diff(d)
      if (dd >= 2) series[["2nd difference"]] <- diff(d, differences = 2)
      par(mfrow = c(length(series), 2))
      plot_setup(mar = c(4, 4.2, 2.6, 1))
      # ACF / PACF need at least 3 values that are not all equal
      note_panel <- function(title_text, why) {
        plot.new(); plot_title(title_text, line = 1)
        lines <- strwrap(why, width = 1 / strwidth("n", cex = 0.85))
        text(0.5, 0.5, paste(lines, collapse = "\n"), col = app_colors$ink_2, cex = 0.85)
      }
      for (nm in names(series)) {
        x <- series[[nm]]
        why <- if (length(x) < 3) "Not enough values for an ACF."
               else if (stats::sd(x) == 0) "All values are equal: no autocorrelation to show."
               else NULL
        if (!is.null(why)) {
          note_panel(paste("ACF -", nm), why); note_panel(paste("PACF -", nm), why)
          next
        }
        stats::acf(x, main = "", xlab = "", col = app_colors$series[1], lwd = 3,
                   ci.col = app_colors$series[2])
        plot_title(paste("ACF -", nm), line = 1); plot_xlab("Lag")
        stats::pacf(x, main = "", xlab = "", col = app_colors$series[1], lwd = 3,
                    ci.col = app_colors$series[2])
        plot_title(paste("PACF -", nm), line = 1); plot_xlab("Lag")
      }
    }, bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)

    output$coef_table <- renderTable({
      box_jenkins_coef_table(model()$fit)
    }, digits = function() decimals(result()$d, 4), na = "-")

    output$model_table <- renderTable({
      fit <- model()$fit
      data.frame(Measure = c("sigma^2 (error variance)", "Log-likelihood", "AIC"),
                 Value = c(fit$sigma2, fit$loglik, fit$aic))
    }, digits = 3)


    render_forecast_results(output, result)
  })
}
