# =====================================================================
# Topic: Facility location - one new facility
# Nahmias, Chapter 10 (single-facility rectilinear and Euclidean problems)
#
#   Rectilinear minisum:  min sum of w_i ( |x - a_i| + |y - b_i| )
#     x and y are found separately with the weighted median rule: sort the
#     coordinates, add up the weights; the optimum is the first coordinate
#     whose cumulative weight exceeds half of the total weight. If a
#     cumulative weight is exactly half, every point up to the next
#     coordinate is optimal.
#
#   Euclidean:  min sum of w_i sqrt( (x - a_i)^2 + (y - b_i)^2 )
#     Iterative (Weiszfeld) method started from the centre of gravity:
#       g_i = w_i / distance to point i
#       x = sum(a_i g_i) / sum(g_i),   y = sum(b_i g_i) / sum(g_i)
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------
# Returns the sorted table and the optimal interval c(from, to).
weighted_median <- function(name, coord, w) {
  o <- order(coord)
  t <- data.frame(name = name[o], coord = coord[o], w = w[o], cum = cumsum(w[o]))
  half <- sum(w) / 2; eps <- 1e-12 * sum(w)               # only the last digits of the sums
  from <- t$coord[which(t$cum >= half - eps)[1]]
  to   <- t$coord[which(t$cum > half + eps)[1]]
  list(table = t, half = half, range = c(from, to))
}

# If the current point falls on existing point k, g_k is undefined. Point k is
# optimal when the pull of the other points is not larger than w_k; otherwise
# the search moves away from it along that pull.
weiszfeld <- function(p, tol = 1e-4, max_iter = 200) {
  scale <- max(diff(range(p$a)), diff(range(p$b)), 1e-12)
  objective <- function(z) load_distance(z[1], z[2], p, "euclidean")
  z <- unname(centre_of_gravity(p)); note <- NULL
  path <- data.frame(k = 0, x = z[1], y = z[2], cost = objective(z), move = NA_real_)
  converged <- FALSE
  pull_of <- function(z) {                       # pull of the points that are not at z
    d <- point_distance(z[1], z[2], p$a, p$b, "euclidean"); far <- d > 1e-9 * scale; g <- p$w[far] / d[far]
    list(g = sum(g), R = c(sum(g * (p$a[far] - z[1])), sum(g * (p$b[far] - z[2]))), here = sum(p$w[!far]))
  }
  for (k in seq_len(max_iter)) {
    u <- pull_of(z); R <- sqrt(sum(u$R^2))
    if (u$here > 0 && R <= u$here * (1 + 1e-12)) {
      j <- which.min(point_distance(z[1], z[2], p$a, p$b, "euclidean")); at <- c(p$a[j], p$b[j])
      if (any(at != z)) path[nrow(path) + 1, ] <- list(k, at[1], at[2], objective(at), sqrt(sum((at - z)^2)))
      z <- at; note <- "The solution is at an existing point."; converged <- TRUE; break
    }
    new <- z + u$R / u$g * (if (u$here > 0) 1 - u$here / R else 1)      # = sum(a g) / sum(g) when no point is hit
    move <- sqrt(sum((new - z)^2)); z <- new
    path[nrow(path) + 1, ] <- list(k, z[1], z[2], objective(z), move)
    if (move < tol) { converged <- TRUE; break }
  }
  # the method approaches an existing point very slowly: test the nearest one directly
  j <- which.min(point_distance(z[1], z[2], p$a, p$b, "euclidean"))
  at <- c(p$a[j], p$b[j]); u <- pull_of(at)
  if (is.null(note) && sqrt(sum(u$R^2)) <= u$here * (1 + 1e-12)) {
    z <- at; converged <- TRUE
    note <- paste0("The iterations approach the existing point ", p$name[j], ", which is the optimal location.")
  }
  list(z = z, cost = objective(z), path = path, converged = converged, note = note)
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
single_facility_ui <- function(id) {
  ns <- NS(id)
  tool_page(cols = c(1.7, 1),
    formula = c("Rectilinear: \\(\\min \\sum_i w_i(|x-a_i| + |y-b_i|)\\)",
                    "Euclidean: \\(\\min \\sum_i w_i\\sqrt{(x-a_i)^2+(y-b_i)^2}\\)",
                    "\\(g_i = \\dfrac{w_i}{d_i}, \\; x = \\dfrac{\\sum a_i g_i}{\\sum g_i}, \\; y = \\dfrac{\\sum b_i g_i}{\\sum g_i}\\)"),
    settings = list(
      set_card("Existing points",
      div(class = "data-actions", example_button(ns), clear_button(ns)),
      points_grid_ui(ns)),
      set_card("Euclidean search",
      numericInput(ns("tol"), "Stop when the point moves less than", 0.0001, min = 0, step = 0.0001),
      numericInput(ns("max_iter"), "Largest number of iterations", 200, min = 1, step = 1))
    ),
      stage(top = uiOutput(ns("summary")), kpis = uiOutput(ns("kpis")), plot = plotOutput(ns("plot"), height = "380px")),
      table_head("Rectilinear: weighted median of the x coordinates", excel_button(ns("download"))),
      uiOutput(ns("x_table")),
      h4("Rectilinear: weighted median of the y coordinates"),
      uiOutput(ns("y_table")),
      h4("Euclidean: iterations from the gravity solution"),
      uiOutput(ns("path_table"))
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
single_facility_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    pts <- grid_input_server("points", points_example())
    observeEvent(input$example, pts$set(points_example()))
    observeEvent(input$clear, pts$set(resize_grid(matrix("", 0, 0), 5, colnames(points_example()))))

    result <- reactive({
      p <- read_points(pts$values())
      tol <- check_number(input$tol, "The stopping distance")
      it <- check_whole(input$max_iter, "The number of iterations", 1, 5000)
      mx <- weighted_median(p$name, p$a, p$w); my <- weighted_median(p$name, p$b, p$w)
      list(p = p, mx = mx, my = my, rect_cost = load_distance(mx$range[1], my$range[1], p, "rectilinear"),
           euc = weiszfeld(p, tol, it))
    })

    interval <- function(r) if (r[1] == r[2]) fmt_num(r[1], 3) else paste("any value from", fmt_num(r[1], 3), "to", fmt_num(r[2], 3))
    output$summary <- render_summary(result, function(r) {
      one <- r$mx$range[1] == r$mx$range[2] && r$my$range[1] == r$my$range[2]
      paste0("Rectilinear distance: locate the facility at ",
             if (one) paste0("(", fmt_num(r$mx$range[1], 3), ", ", fmt_num(r$my$range[1], 3), ")") else
               paste0("x = ", interval(r$mx$range), ", y = ", interval(r$my$range)),
             ". Euclidean distance: locate it at (", fmt_num(r$euc$z[1], 3), ", ", fmt_num(r$euc$z[2], 3), ").")
    })
    output$kpis <- renderUI({
      r <- quiet(result)
      div(class = "kpi-row",
          kpi_tile("Rectilinear cost", num_text(r$rect_cost), "load x rectilinear distance"),
          kpi_tile("Euclidean cost", num_text(r$euc$cost), "load x Euclidean distance"),
          kpi_tile("Gravity start", paste0("x ", fmt_num(r$euc$path$x[1], 3), ", y ", fmt_num(r$euc$path$y[1], 3))),
          kpi_tile("Iterations", nrow(r$euc$path) - 1, if (r$euc$converged) "converged" else "not converged yet"))
    })
    output$plot <- renderPlot(on_stage({
      r <- quiet(result); draw_points(r$p)
      rect(r$mx$range[1], r$my$range[1], r$mx$range[2], r$my$range[2], col = adjustcolor(app_colors$series[3], 0.25), border = app_colors$series[3], lwd = 2)
      points(mean(r$mx$range), mean(r$my$range), pch = 22, cex = 1.7, bg = app_colors$series[3], col = app_colors$series[3])
      lines(r$euc$path$x, r$euc$path$y, col = app_colors$series[2], lwd = 1.6)
      points(r$euc$path$x, r$euc$path$y, pch = 16, cex = 0.5, col = app_colors$series[2])
      points(r$euc$z[1], r$euc$z[2], pch = 4, cex = 1.7, lwd = 3, col = app_colors$series[2])
      point_names(r$p, rbind(c(mean(r$mx$range), mean(r$my$range)), r$euc$z), c("", ""))
      plot_legend(c("Existing point (size = load)", "Rectilinear solution", "Euclidean solution and path"),
                  app_colors$series[c(1, 3, 2)], pch = c(16, 15, 4), lty = NA)
    }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)

    median_table <- function(m, axis) {
      setNames(m$table, c("Point", paste(axis, "coordinate"), "Weight", "Cumulative weight"))
    }
    show_median <- function(m, axis) {
      t <- median_table(m, axis)
      tagList(p(class = "result-note", paste0("Half of the total weight = ", num_text(m$half), ". Optimal ", axis, ": ", interval(m$range), ".")),
              result_table(t, 3, marks = mark_rows(t, m$table$coord >= m$range[1] & m$table$coord <= m$range[2])))
    }
    path_table <- function(r) setNames(r$euc$path, c("Iteration", "x", "y", "Total cost", "Distance moved"))
    output$x_table <- renderUI(show_median(quiet(result)$mx, "x"))
    output$y_table <- renderUI(show_median(quiet(result)$my, "y"))
    output$path_table <- renderUI({
      r <- quiet(result); t <- path_table(r); t[c("x", "y")] <- round(t[c("x", "y")], 4)
      note <- c(r$euc$note, if (!r$euc$converged) "The point is still moving: increase the number of iterations.")
      tagList(note_box(note), result_table(t, 4, marks = mark_rows(t, nrow(t))))
    })
    output$download <- download_excel("single_new_facility", function() {
      r <- result()
      list(Solution = data.frame(Distance = c("Rectilinear", "Euclidean"), "x from" = c(r$mx$range[1], r$euc$z[1]), "x to" = c(r$mx$range[2], r$euc$z[1]),
                                 "y from" = c(r$my$range[1], r$euc$z[2]), "y to" = c(r$my$range[2], r$euc$z[2]),
                                 Cost = c(r$rect_cost, r$euc$cost), check.names = FALSE),
           `x median` = median_table(r$mx, "x"), `y median` = median_table(r$my, "y"), Iterations = path_table(r))
    })
  })
}
