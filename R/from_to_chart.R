# =====================================================================
# Topic: Facility layout - from-to chart
# Nahmias, Chapter 10
#
#   n_ij  trips from department i to department j
#   d_ij  distance from department i to department j
#   c     cost of moving one trip over one unit of distance
#   Cost matrix:  C_ij = n_ij x d_ij x c
#   Row total = cost of everything that leaves a department,
#   column total = cost of everything that arrives, total cost = sum of all.
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------

# An empty distance is taken from the opposite direction (i -> j = j -> i).
from_to_fill_distance <- function(d) {
  gap <- is.na(d); d[gap] <- t(d)[gap]; d
}

from_to_cost <- function(trips, distance, unit_cost) {
  C <- trips * distance * unit_cost
  C[trips == 0] <- 0                         # no trips: the distance is not needed
  diag(C) <- 0
  C
}

# The k largest cells of the cost matrix (cells with an equal cost are all marked).
from_to_largest <- function(C, k) {
  v <- sort(C[C > 0], decreasing = TRUE)
  if (length(v) == 0 || k < 1) return(matrix(FALSE, nrow(C), ncol(C)))
  C >= v[min(k, length(v))] * (1 - 1e-12) & C > 0
}

from_to_example <- function() {
  dep <- c("A", "B", "C", "D")
  m <- function(v) matrix(v, 4, 4, byrow = TRUE, dimnames = list(NULL, dep))
  list(departments = dep, unit_cost = 1,
       trips = m(c("", "2", "7", "4",  "3", "", "5", "5",  "6", "7", "", "3",  "8", "2", "3", "")),
       distance = m(c("", "50", "35", "65",  "50", "", "85", "35",  "35", "85", "", "50",  "65", "35", "50", "")))
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
from_to_chart_ui <- function(id) {
  ns <- NS(id); ex <- from_to_example()
  tool_page(cols = c(1, 1),
    formula = c("\\(C_{ij} = n_{ij}\\; d_{ij}\\; c\\)", "Total cost \\(= \\sum_i \\sum_j C_{ij}\\)"),
    settings = list(
      set_card("Departments and cost", class = "set-wide",
      div(class = "data-actions", example_button(ns), clear_button(ns)),
      textInput(ns("dept_names"), "Departments (comma separated)", paste(ex$departments, collapse = ", "), updateOn = "blur"),
      numericInput(ns("trip_cost"), "Cost per trip per unit distance", ex$unit_cost, min = 0),
      numericInput(ns("top"), "Largest cells to highlight", 3, min = 0, step = 1)),
      set_card("Trips",
      grid_input_ui(ns("trips"), "Number of trips (from row to column)", add_rows = FALSE,
                    hint = "Empty = no trips. You can paste a block copied from Excel.")),
      set_card("Distance",
      grid_input_ui(ns("distance"), "Distance (from row to column)", add_rows = FALSE,
                    hint = "Empty = same distance as in the opposite direction."))
    ),
      stage(top = uiOutput(ns("summary")), kpis = uiOutput(ns("kpis"))),
      table_head("Cost matrix (trips x distance x unit cost)", excel_button(ns("download"))),
      uiOutput(ns("cost_table")),
      h4("Largest cells"),
      uiOutput(ns("top_table"))
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
from_to_chart_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ex <- from_to_example()
    trips <- grid_input_server("trips", ex$trips, ex$departments, diagonal = FALSE)
    distance <- grid_input_server("distance", ex$distance, ex$departments, diagonal = FALSE)
    departments <- reactive(parse_names(input$dept_names, "departments", 2))

    # new department names: both charts get the new rows and columns
    observeEvent(departments(), {
      dep <- departments()
      for (g in list(trips, distance)) if (!identical(colnames(g$values()), dep))
        g$set(resize_grid(g$values(), length(dep), dep), dep)
    })
    observeEvent(input$example, {
      trips$set(ex$trips, ex$departments); distance$set(ex$distance, ex$departments)
      updateTextInput(session, "dept_names", value = paste(ex$departments, collapse = ", "))
      updateNumericInput(session, "trip_cost", value = ex$unit_cost)
    })
    observeEvent(input$clear, {
      dep <- departments()
      for (g in list(trips, distance)) g$set(resize_grid(matrix("", 0, 0), length(dep), dep), dep)
    })

    result <- reactive({
      dep <- departments()
      req(identical(colnames(trips$values()), dep), identical(colnames(distance$values()), dep))
      n <- grid_numbers(trips$values(), "Trips", dep, blank = 0)
      d <- from_to_fill_distance(grid_numbers(distance$values(), "Distance", dep, blank = NA))
      validate(need(any(n > 0), "Enter the number of trips between the departments."))
      gap <- which(n > 0 & is.na(d), arr.ind = TRUE)
      if (nrow(gap) > 0) validate(paste0("The distance from ", dep[gap[1, 1]], " to ", dep[gap[1, 2]], " is missing."))
      C <- from_to_cost(n, d, check_number(input$trip_cost, "The cost per unit distance"))
      top <- check_whole(input$top, "The number of largest cells to highlight", 0, 1000)
      list(dep = dep, n = n, d = d, C = C, total = sum(C), top = from_to_largest(C, top))
    })

    output$summary <- render_summary(result, function(r) {
      if (r$total == 0) return("Total materials handling cost is 0: every trip stays inside one department or has the distance 0.")
      w <- which(r$C == max(r$C), arr.ind = TRUE)[1, ]
      paste0("Total materials handling cost is ", num_text(r$total), "; the largest part is ", r$dep[w[1]], " to ", r$dep[w[2]],
             " (", num_text(max(r$C)), ", ", num_text(100 * max(r$C) / r$total, 1), "% of the total).")
    })
    output$kpis <- renderUI({
      r <- quiet(result)
      div(class = "kpi-row",
          kpi_tile("Total cost", num_text(r$total)),
          kpi_tile("Total trips", num_text(sum(r$n) - sum(diag(r$n)))),
          kpi_tile("Largest row total", num_text(max(rowSums(r$C))), if (r$total > 0) paste("from", r$dep[which.max(rowSums(r$C))])),
          kpi_tile("Largest column total", num_text(max(colSums(r$C))), if (r$total > 0) paste("to", r$dep[which.max(colSums(r$C))])))
    })

    cost_table <- function(r) {
      cells <- rbind(r$C, colSums(r$C)); cells <- cbind(cells, rowSums(cells))
      out <- data.frame(c(r$dep, "Column total"), cells)
      names(out) <- c("From / To", r$dep, "Row total")        # by position: a department can have any name
      out
    }
    output$cost_table <- renderUI({
      r <- quiet(result); k <- length(r$dep)
      marks <- matrix("", k + 1, k + 2)
      marks[seq_len(k), seq_len(k) + 1][r$top] <- "hl"
      marks[k + 1, ] <- "total"; marks[, k + 2] <- "total"
      result_table(cost_table(r), marks = marks)
    })
    output$top_table <- renderUI({
      r <- quiet(result); w <- which(r$top, arr.ind = TRUE)
      if (nrow(w) == 0) return(helpText("No cell is highlighted."))
      w <- w[order(-r$C[w]), , drop = FALSE]
      result_table(data.frame(From = r$dep[w[, 1]], To = r$dep[w[, 2]], Trips = r$n[w], Distance = r$d[w], Cost = r$C[w],
                              "Share of total (%)" = 100 * r$C[w] / r$total, check.names = FALSE))
    })
    output$download <- download_excel("from_to_chart", function() {
      r <- result(); sheet <- function(m) data.frame("From / To" = r$dep, m, check.names = FALSE)
      list(`Cost matrix` = cost_table(r), Trips = sheet(r$n), Distances = sheet(r$d))
    })
  })
}
