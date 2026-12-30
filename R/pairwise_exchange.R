# =====================================================================
# Topic: Facility layout - pairwise exchange (the idea of CRAFT)
# Nahmias, Chapter 10
#
#   (x_i, y_i)  centroid of department i,   f_ij  flow from i to j
#   Cost = sum over i, j of  f_ij x ( |x_i - x_j| + |y_i - y_j| )
#   In every iteration the centroids of each pair of departments are swapped
#   and the cost is computed. The best exchange is applied. The search stops
#   when no exchange reduces the cost.
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------
layout_cost <- function(xy, flow) {
  sum(flow * (abs(outer(xy[, 1], xy[, 1], "-")) + abs(outer(xy[, 2], xy[, 2], "-"))))
}

# Returns the starting and final cost and centroids, and for every iteration the
# cost of each candidate exchange.
pairwise_exchange_solve <- function(xy, flow) {
  pairs <- t(utils::combn(nrow(xy), 2))
  start <- cost <- layout_cost(xy, flow); first <- xy
  iterations <- list()
  repeat {
    new_cost <- apply(pairs, 1, function(p) { z <- xy; z[p, ] <- z[rev(p), ]; layout_cost(z, flow) })
    best <- which.min(new_cost)
    better <- new_cost[best] < cost * (1 - 1e-12)                          # more than the last digits
    iterations[[length(iterations) + 1]] <-
      list(before = cost, pairs = pairs, cost = new_cost, applied = if (better) best else NA)
    if (!better) break
    xy[pairs[best, ], ] <- xy[rev(pairs[best, ]), ]
    cost <- new_cost[best]
  }
  list(start = start, cost = cost, first = first, xy = xy, iterations = iterations)
}

pairwise_example <- function() {
  dep <- c("A", "B", "C", "D")
  list(centroids = as_grid(data.frame(Department = dep, x = c(30, 80, 20, 70), y = c(35, 35, 10, 10))),
       flow = from_to_example()$trips)
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
pairwise_exchange_ui <- function(id) {
  ns <- NS(id)
  tool_page(cols = c(1, 1.2),
    formula = c("Cost \\(= \\sum_i \\sum_j f_{ij}\\,(|x_i - x_j| + |y_i - y_j|)\\)",
                    "Exchange of two departments = swap of their centroids"),
    settings = list(
      set_card("Departments",
      div(class = "data-actions", example_button(ns), clear_button(ns)),
      grid_input_ui(ns("centroids"), "Centroid of each department", hint = "You can paste a block copied from Excel.")),
      set_card("Flow",
      grid_input_ui(ns("flow"), "Flow (from row to column)", add_rows = FALSE, hint = "Empty = no flow."))
    ),
      stage(top = uiOutput(ns("summary")), kpis = uiOutput(ns("kpis")), plot = plotOutput(ns("plot"), height = "auto")),
      table_head("Centroids before and after", excel_button(ns("download"))),
      uiOutput(ns("final_table")),
      h4("Candidate exchanges in every iteration"),
      uiOutput(ns("iterations"))
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
pairwise_exchange_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ex <- pairwise_example()
    centroids <- grid_input_server("centroids", ex$centroids)
    flow <- grid_input_server("flow", ex$flow, colnames(ex$flow), diagonal = FALSE)

    departments <- reactive({
      m <- drop_empty_rows(centroids$values())
      validate(need(nrow(m) >= 2, "Enter at least 2 departments with their centroids."))
      check_row_names(m[, "Department"], "department")
    })
    observeEvent(departments(), {
      dep <- departments()
      if (!identical(colnames(flow$values()), dep)) flow$set(resize_grid(flow$values(), length(dep), dep), dep)
    })
    observeEvent(input$example, { centroids$set(ex$centroids); flow$set(ex$flow, colnames(ex$flow)) })
    observeEvent(input$clear, {
      centroids$set(resize_grid(matrix("", 0, 0), 4, colnames(ex$centroids)))
      dep <- colnames(flow$values()); flow$set(resize_grid(matrix("", 0, 0), length(dep), dep), dep)
    })

    result <- reactive({
      dep <- departments()
      req(identical(colnames(flow$values()), dep))
      m <- drop_empty_rows(centroids$values())
      xy <- grid_numbers(m[, c("x", "y"), drop = FALSE], "Centroid", dep, min = -Inf)
      f <- grid_numbers(flow$values(), "Flow", dep, blank = 0)
      diag(f) <- 0
      validate(need(any(f > 0), "Enter the flow between the departments."))
      c(list(dep = dep, flow = f), pairwise_exchange_solve(xy, f))
    })

    pair_name <- function(r, it, k) paste(r$dep[it$pairs[k, 1]], "-", r$dep[it$pairs[k, 2]])
    swaps <- function(r) unlist(lapply(r$iterations, function(it) if (!is.na(it$applied)) pair_name(r, it, it$applied)))
    output$summary <- render_summary(result, function(r) {
      s <- swaps(r)
      if (length(s) == 0) return(paste0("No exchange reduces the cost: keep the layout, its cost is ", num_text(r$cost), "."))
      paste0("Exchange ", paste(s, collapse = ", then "), "; the cost falls from ", num_text(r$start), " to ", num_text(r$cost),
             " (", num_text(100 * (1 - r$cost / r$start), 1), "% lower).")
    })
    output$kpis <- renderUI({
      r <- quiet(result)
      div(class = "kpi-row", kpi_tile("Starting cost", num_text(r$start)), kpi_tile("Final cost", num_text(r$cost)),
          kpi_tile("Cost reduction", num_text(r$start - r$cost)), kpi_tile("Exchanges applied", length(swaps(r))))
    })

    output$plot <- renderPlot(on_stage({
      r <- quiet(result)
      par(mfrow = if (plot_is_narrow()) c(2, 1) else c(1, 2))
      draw <- function(xy, title) {
        map_frame(r$first[, 1], r$first[, 2], main = title)
        moved <- rowSums(abs(xy - r$first)) > 0
        points(xy, pch = 21, cex = 4, col = NA, bg = ifelse(moved, app_colors$series[2], app_colors$series[1]))
        if (max(nchar(r$dep)) <= 3) text(xy, r$dep, col = app_colors$on_mark, font = 2, cex = 0.85, xpd = TRUE)
        else point_labels(xy[, 1], xy[, 2], short_name(r$dep), size = 4, cex = 0.85, font = 2, col = app_colors$ink)
      }
      draw(r$first, "Starting centroids"); draw(r$xy, "Final centroids (moved = orange)")
    }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE,
    height = function() if (isTRUE(session$clientData[[paste0("output_", session$ns("plot"), "_width")]] < 540)) 640 else 340)

    final_table <- function(r) data.frame(Department = r$dep, "Start x" = r$first[, 1], "Start y" = r$first[, 2],
                                          "Final x" = r$xy[, 1], "Final y" = r$xy[, 2], check.names = FALSE)
    output$final_table <- renderUI(result_table(final_table(quiet(result))))

    iteration_table <- function(r, it) {
      k <- seq_along(it$cost)
      data.frame(Exchange = vapply(k, function(i) pair_name(r, it, i), ""), Cost = it$cost, Change = ifelse(abs(it$cost - it$before) > 1e-12 * it$before, it$cost - it$before, 0),
                 Decision = ifelse(!is.na(it$applied) & k %in% it$applied, "best - applied", ""))
    }
    output$iterations <- renderUI({
      r <- quiet(result)
      lapply(seq_along(r$iterations), function(i) {
        it <- r$iterations[[i]]; t <- iteration_table(r, it)
        div(class = "step",
            p(class = "result-note", paste0("Iteration ", i, ": current cost ", num_text(it$before), ". ",
              if (is.na(it$applied)) "No exchange reduces the cost, so the search stops." else
                paste0("Best exchange ", pair_name(r, it, it$applied), " gives ", num_text(it$cost[it$applied]), "."))),
            result_table(t, marks = mark_rows(t, if (is.na(it$applied)) integer(0) else it$applied)))
      })
    })
    output$download <- download_excel("pairwise_exchange", function() {
      r <- result()
      list(Centroids = final_table(r),
           Iterations = do.call(rbind, lapply(seq_along(r$iterations), function(i)
             cbind(Iteration = i, iteration_table(r, r$iterations[[i]])))),
           Flow = data.frame("From / To" = r$dep, r$flow, check.names = FALSE))
    })
  })
}
