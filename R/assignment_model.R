# =====================================================================
# Topic: Facility layout - assigning machines to locations
# Nahmias, Chapter 10 (assignment model, Hungarian method)
#
#   1. Subtract the smallest number of every row from that row.
#   2. Subtract the smallest number of every column from that column.
#   3. Draw the smallest number of lines that cover all zeros.
#      As many lines as rows: the zero-cost assignment is optimal.
#   4. Otherwise take the smallest uncovered number, subtract it from all
#      uncovered numbers, add it where two lines cross, go back to step 3.
#
#   M = machine not allowed in that location (kept as Inf in the code).
#   More locations than machines: dummy machines with cost 0 are added.
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------

# Largest number of independent zeros. Returns the column given to each row (0 = none).
hungarian_match <- function(zero) {
  n <- nrow(zero); row_of <- integer(n)
  for (i in seq_len(n)) {
    seen <- logical(n)
    try_row <- function(i) {
      for (j in which(zero[i, ])) if (!seen[j]) {
        seen[j] <<- TRUE
        if (row_of[j] == 0 || try_row(row_of[j])) { row_of[j] <<- i; return(TRUE) }
      }
      FALSE
    }
    try_row(i)
  }
  col_of <- integer(n)
  col_of[row_of[row_of > 0]] <- which(row_of > 0)
  col_of
}

# Smallest set of lines that covers all zeros (as many lines as matched zeros).
hungarian_lines <- function(zero, col_of) {
  n <- nrow(zero)
  rows <- col_of == 0; cols <- logical(n)            # start from the rows without an assignment
  repeat {
    new_cols <- cols | colSums(zero[rows, , drop = FALSE]) > 0
    new_rows <- rows | col_of %in% which(new_cols)
    if (identical(new_cols, cols) && identical(new_rows, rows)) break
    cols <- new_cols; rows <- new_rows
  }
  list(rows = !rows, cols = cols)
}

# C: square cost matrix, Inf = not allowed. Returns NULL if no assignment is possible.
hungarian_solve <- function(C) {
  n <- nrow(C); steps <- list()
  add <- function(title, X, rows = logical(n), cols = logical(n), col_of = integer(n))
    steps[[length(steps) + 1]] <<- list(title = title, X = X, rows = rows, cols = cols, col_of = col_of)
  if (any(apply(C, 1, min) == Inf) || any(apply(C, 2, min) == Inf)) return(NULL)
  row_min <- apply(C, 1, min); X <- C - row_min
  add("Step 1: subtract the smallest number of each row", X)
  col_min <- apply(X, 2, min)
  # Round-off such as 0.3 - 0.1 - 0.2 = 3e-17 becomes 0. It is judged for every cell from the
  # numbers used in that cell, so one very large cost does not hide the other differences.
  used <- outer(abs(row_min), abs(col_min), "+")
  tidy <- function(X) { X[abs(X) < 1e-13 * (abs(C) + used)] <- 0; X }
  X <- tidy(sweep(X, 2, col_min))
  add("Step 2: subtract the smallest number of each column", X)
  round_no <- 1
  repeat {
    zero <- X == 0
    col_of <- hungarian_match(zero)
    if (all(col_of > 0)) break
    l <- hungarian_lines(zero, col_of)
    theta <- min(X[!l$rows, !l$cols])
    if (!is.finite(theta)) return(NULL)
    add(paste0("Step 3, round ", round_no, ": ", sum(l$rows) + sum(l$cols), " lines cover all zeros, but ", n,
               " are needed; smallest uncovered number = ", num_text(theta)), X, l$rows, l$cols)
    X[!l$rows, !l$cols] <- X[!l$rows, !l$cols] - theta
    X[l$rows, l$cols] <- X[l$rows, l$cols] + theta
    used <- used + theta
    X <- tidy(X)
    add(paste0("Step 4, round ", round_no, ": subtract ", num_text(theta), " from the uncovered numbers, add it where lines cross"), X)
    round_no <- round_no + 1
  }
  add("Optimal: one zero is chosen in every row and column", X, col_of = col_of)
  list(col_of = col_of, cost = sum(C[cbind(seq_len(n), col_of)]), steps = steps)
}

# Adds dummy machines until the matrix is square.
assignment_square <- function(C) {
  extra <- ncol(C) - nrow(C)
  rbind(C, matrix(0, extra, ncol(C), dimnames = list(if (extra > 0) paste("Dummy", seq_len(extra)), NULL)))
}

assignment_example <- function() {
  loc <- c("A", "B", "C", "D")
  list(machines = c("Punch press", "Grinder", "Lathe", "Welding machine"), locations = loc,
       cost = matrix(c("94", "13", "62", "71",  "62", "19", "84", "96",  "75", "88", "18", "80",  "11", "M", "81", "21"),
                     4, 4, byrow = TRUE, dimnames = list(NULL, loc)))
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
assignment_model_ui <- function(id) {
  ns <- NS(id); ex <- assignment_example()
  tool_page(cols = c(1, 1.9),
    formula = c("\\(\\min \\sum_i \\sum_j c_{ij}\\, x_{ij}\\)", "Each machine gets one location; each location gets at most one machine."),
    settings = list(
      set_card("Machines and locations", class = "set-stack",
      div(class = "data-actions", example_button(ns), clear_button(ns)),
      textInput(ns("machine_names"), "Machines (comma separated)", paste(ex$machines, collapse = ", "), updateOn = "blur"),
      textInput(ns("location_names"), "Locations (comma separated)", paste(ex$locations, collapse = ", "), updateOn = "blur")),
      set_card("Costs",
      grid_input_ui(ns("cost"), "Cost of each machine in each location", add_rows = FALSE,
                    hint = "Type M where a machine is not allowed in a location. You can paste a block copied from Excel."))
    ),
      stage(top = uiOutput(ns("summary")), kpis = uiOutput(ns("kpis"))),
      table_head("Optimal assignment", excel_button(ns("download"))),
      uiOutput(ns("assign_table")),
      h4("Cost matrix used"),
      uiOutput(ns("matrix")),
      h4("Solution steps of the Hungarian method"),
      uiOutput(ns("steps"))
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
assignment_model_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ex <- assignment_example()
    # the row names are kept next to the table to know when it has been resized
    grid_rows <- reactiveVal(ex$machines)
    cost <- grid_input_server("cost", ex$cost, ex$machines)
    set_cost <- function(m, machines) { cost$set(m, machines); grid_rows(machines) }
    machines <- reactive(parse_names(input$machine_names, "machines"))
    locations <- reactive(parse_names(input$location_names, "locations"))

    observeEvent(list(machines(), locations()), {
      if (!identical(grid_rows(), machines()) || !identical(colnames(cost$values()), locations()))
        set_cost(resize_grid(cost$values(), length(machines()), locations()), machines())
    })
    observeEvent(input$example, {
      set_cost(ex$cost, ex$machines)
      updateTextInput(session, "machine_names", value = paste(ex$machines, collapse = ", "))
      updateTextInput(session, "location_names", value = paste(ex$locations, collapse = ", "))
    })
    observeEvent(input$clear, set_cost(resize_grid(matrix("", 0, 0), length(machines()), locations()), machines()))

    result <- reactive({
      mac <- machines(); loc <- locations()
      req(identical(grid_rows(), mac), identical(colnames(cost$values()), loc))
      validate(need(length(mac) <= length(loc),
                    paste0("There are ", length(mac), " machines but only ", length(loc), " locations. Add locations: every machine needs its own.")))
      C <- grid_numbers(cost$values(), "Cost", mac, M = TRUE)
      rownames(C) <- mac
      S <- assignment_square(C)
      sol <- hungarian_solve(S)
      validate(need(!is.null(sol), "No assignment is possible: too many machine-location pairs are marked as not allowed (M)."))
      list(C = S, sol = sol, loc = loc, dummies = nrow(S) - nrow(C),
           table = data.frame(Machine = rownames(S), Location = loc[sol$col_of], Cost = S[cbind(seq_len(nrow(S)), sol$col_of)]))
    })

    real <- function(r) r$table[seq_len(nrow(r$table) - r$dummies), ]
    output$summary <- render_summary(result, function(r) {
      t <- real(r)
      paste0("Assign ", paste0(t$Machine, " to ", t$Location, collapse = ", "), "; the total cost is ", num_text(r$sol$cost), ".")
    })
    output$kpis <- renderUI({
      r <- quiet(result)
      div(class = "kpi-row",
          kpi_tile("Total cost", num_text(r$sol$cost), "minimum"),
          kpi_tile("Machines", nrow(real(r))), kpi_tile("Locations", length(r$loc)),
          kpi_tile("Dummy machines", r$dummies, "added by the app"))
    })
    output$assign_table <- renderUI({
      r <- quiet(result); t <- r$table
      t$Note <- ifelse(startsWith(t$Machine, "Dummy ") & seq_len(nrow(t)) > nrow(t) - r$dummies, "location stays empty", "")
      result_table(rbind(t, data.frame(Machine = "Total", Location = "", Cost = r$sol$cost, Note = "")),
                   marks = mark_rows(t[c(seq_len(nrow(t)), 1), ], nrow(t) + 1, "total"))
    })

    # numbers as text; Inf is shown as M
    show_matrix <- function(X, rows) {
      txt <- matrix(ifelse(is.infinite(X), "M", vapply(X, num_text, "")), nrow(X), dimnames = list(NULL, colnames(X)))
      data.frame(Machine = rows, txt, check.names = FALSE)
    }
    output$matrix <- renderUI({
      r <- quiet(result); n <- nrow(r$C)
      marks <- matrix("", n, n + 1); marks[cbind(seq_len(n), r$sol$col_of + 1)] <- "best"
      result_table(show_matrix(r$C, rownames(r$C)), marks = marks)
    })
    output$steps <- renderUI({
      r <- quiet(result); n <- nrow(r$C)
      lapply(r$sol$steps, function(s) {
        marks <- matrix("", n, n + 1)
        for (i in seq_len(n)) for (j in seq_len(n)) marks[i, j + 1] <- paste(c(
          if (s$rows[i] && s$cols[j]) "cross" else if (s$rows[i] || s$cols[j]) "cover",
          if (s$col_of[i] == j) "best" else if (s$X[i, j] == 0) "zero"), collapse = " ")
        colnames(s$X) <- r$loc
        div(class = "step", p(class = "result-note", s$title), result_table(show_matrix(s$X, rownames(r$C)), marks = marks))
      })
    })
    output$download <- download_excel("assignment_model", function() {
      r <- result()
      steps <- do.call(rbind, lapply(r$sol$steps, function(s) {
        colnames(s$X) <- r$loc; cbind(Step = s$title, show_matrix(s$X, rownames(r$C)))
      }))
      list(Assignment = rbind(r$table, data.frame(Machine = "Total", Location = "", Cost = r$sol$cost)),
           `Cost matrix` = show_matrix(r$C, rownames(r$C)), Steps = steps)
    })
  })
}
