# =====================================================================
# Shared tools of the Inventory Planning modules
# Nahmias, Chapters 4 and 5
#
# Notation (every value is converted to units per YEAR before a calculation):
#   lambda  demand rate               K    fixed cost of one order / setup
#   c       unit cost                 h    holding cost per unit per year
#   I       interest rate per year    h = I x c  (or h is typed directly)
#   tau     lead time                 P    production rate
#
# Time units: 1 year = 12 months = 52 weeks = "working days per year" days.
#
# This file contains:
#   1) time units and whole-unit formatting
#   2) reading the item file (one row per item)
#   3) the item list shared by all Inventory Planning tabs
#   4) the common inputs (demand, holding cost, lead time)
# =====================================================================


# ---------------------------------------------------------------------
# 1) TIME UNITS
# ---------------------------------------------------------------------
time_units <- c("day", "week", "month", "year")

# How many of the time unit fit in one year.
per_year <- function(unit, work_days) c(day = work_days, week = 52, month = 12, year = 1)[[unit]]

# A length of time (in years) in a unit that is easy to read.
time_text <- function(years, work_days) {
  unit <- if (years >= 2) "year" else if (years * 52 >= 1) "week" else "day"
  value <- years * per_year(unit, work_days)
  value <- if (value >= 10) round(value) else if (value >= 0.1) round(value, 1) else signif(value, 2)
  paste0(if (value >= 1e-4) num_text(value, 5) else format(value), if (unit == "day") " working", " ", unit, if (value != 1) "s")
}

# Unit for the time axis of a plot that shows `years` years.
plot_time_unit <- function(years, work_days) {
  if (years > 3) "year" else if (years * 52 > 6) "week" else "day"
}
unit_axis_label <- function(unit) c(day = "Time (working days)", week = "Time (weeks)", month = "Time (months)", year = "Time (years)")[[unit]]


# ---------------------------------------------------------------------
# 2) ITEM FILE
# ---------------------------------------------------------------------
# Column names that are recognised (small letters, without spaces and signs).
item_columns <- list(
  item      = c("itemcode", "item", "code", "itemno", "itemname", "sku", "product", "part"),
  demand    = c("annualdemand", "demand", "yearlydemand", "demandperyear", "annualusage", "lambda"),
  unit_cost = c("unitcost", "cost", "costperunit", "purchasecost", "c"),
  order_cost = c("orderingcost", "ordercost", "setupcost", "fixedcost", "orderingsetupcost", "k"),
  hold_i    = c("interestrate", "interest", "holdingrate", "i"),
  hold_h    = c("holdingcost", "holdingcostperunitperyear", "h"),
  lead      = c("leadtime", "leadtimedays", "leadtimeday", "leadtimeweeks", "leadtimeweek", "leadtimemonths", "leadtimemonth", "leadtimeyears", "leadtimeyear"),
  prod_rate = c("annualproductionrate", "productionrate", "productionrateperyear", "p"),
  price     = c("sellingprice", "price", "salesprice"),
  salvage   = c("salvagevalue", "salvage"),
  mean      = c("meandemand", "mean", "periodmean"),
  sd        = c("standarddeviation", "stddev", "sd", "stdev", "standarddeviationofdemand"))

# Returns list(data = table with the names above, notes = what was wrong).
# Rows with a missing or negative demand or unit cost are left out and reported.
read_items <- function(df) {
  key <- gsub("[^a-z]", "", tolower(names(df)))
  out <- data.frame(row.names = seq_len(nrow(df)))
  notes <- attr(df, "notes")
  for (col in names(item_columns)) {
    j <- match(TRUE, key %in% item_columns[[col]])
    if (!is.na(j)) {
      out[[col]] <- if (col == "item") trimws(as_text(df[[j]])) else as_number(df[[j]])
      if (col == "lead") attr(out, "lead_unit") <- (Filter(function(u) grepl(u, key[j]), time_units))[1]
      if (col == "hold_i") {                                    # 25 and 25% -> 0.25
        rate <- out[[col]]; sign <- grepl("%", df[[j]], fixed = TRUE)
        percent <- sign | any(rate[!sign] >= 1, na.rm = TRUE)   # numbers that are all below 1 are shares: Excel stores 25% as 0.25
        out[[col]] <- ifelse(percent, rate / 100, rate)
        k <- which(!sign & rate > 0 & (rate < 1 & (percent | grepl("%", names(df)[j], fixed = TRUE)) | rate == 1))[1]
        if (!is.na(k)) notes <- c(notes, paste0("The interest rate ", number_text(rate[k]), " was read as ", number_text(100 * out[[col]][k]), "%."))
      }
    }
  }
  missing <- setdiff(c("item", "demand", "unit_cost"), names(out))
  if (length(missing) > 0) {
    label <- c(item = "Item code", demand = "Annual demand", unit_cost = "Unit cost")[missing]
    stop(paste0("The file needs the column(s): ", paste(label, collapse = ", "), "."))
  }
  lead_unit <- attr(out, "lead_unit")
  if (any(is_total(out$item))) notes <- c(notes, paste0("The row '", out$item[is_total(out$item)][1], "' is not an item and was left out."))
  blank <- is_total(out$item) | (is.na(out$item) | out$item == "") & is.na(out$demand) & is.na(out$unit_cost)
  bad <- !blank & (is.na(out$item) | out$item == "" | is.na(out$demand) | out$demand < 0 | is.na(out$unit_cost) | out$unit_cost < 0)
  for (i in which(bad)) {
    v <- function(x) if (is.na(x)) "missing or not a number" else if (x < 0) "negative" else "ok"
    notes <- c(notes, paste0("Row ", i, " (", if (is.na(out$item[i]) || out$item[i] == "") "no item code" else out$item[i], ") was left out: demand ",
                             v(out$demand[i]), ", unit cost ", v(out$unit_cost[i]), "."))
  }
  out <- out[!blank & !bad, , drop = FALSE]
  if (nrow(out) == 0) stop("No usable row: every item needs a code, an annual demand and a unit cost.")
  if (anyDuplicated(out$item)) {
    notes <- c(notes, paste0("Item code used more than once: ", paste(unique(out$item[duplicated(out$item)]), collapse = ", "), "."))
    out$item <- make.unique(out$item, sep = " #")
  }
  for (col in setdiff(names(out), c("item", "demand", "unit_cost"))) {
    low <- !is.na(out[[col]]) & out[[col]] < 0
    if (any(low)) {
      notes <- c(notes, paste0("Negative value in column '", names(df)[match(TRUE, key %in% item_columns[[col]])], "' ignored: ", paste(out$item[low], collapse = ", "), "."))
      out[[col]][low] <- NA
    }
  }
  rownames(out) <- NULL
  list(data = out, lead_unit = if (is.null(lead_unit) || is.na(lead_unit)) NULL else lead_unit, notes = notes)
}

# Built-in example (the same data is in data/inventory_items.xlsx and .csv).
example_items <- function() data.frame(
  "Item code" = paste0("IT-", 101:112),
  "Annual demand" = c(5000, 1500, 10000, 6000, 300, 4000, 700, 12000, 900, 2500, 450, 8000),
  "Unit cost" = c(40, 80, 6, 7, 95, 4.5, 20, 0.9, 9, 2.4, 11, 0.5),
  "Ordering cost" = c(120, 90, 75, 60, 90, 50, 60, 40, 45, 40, 45, 30),
  "Interest rate (%)" = 25,
  "Lead time (weeks)" = c(2, 3, 12, 2, 6, 2, 4, 1, 3, 2, 4, 3),
  "Annual production rate" = c(20000, 6000, 25000, 30000, 1500, 16000, 3500, 60000, 3600, 10000, 1800, 40000),
  check.names = FALSE)


# ---------------------------------------------------------------------
# 3) THE ITEM LIST SHARED BY ALL INVENTORY PLANNING TABS
# ---------------------------------------------------------------------
item_store <- function(session) {
  if (is.null(session$userData$items)) session$userData$items <- reactiveVal(NULL)
  session$userData$items
}

# `select`: FALSE on the ABC tab, which uses the whole list.
item_input_ui <- function(id, select = TRUE) {
  ns <- NS(id)
  tagList(
    h4("Item data (Excel or csv)"),
    fileInput(ns("items_file"), "Upload an item list (.xlsx, .xls or .csv)", accept = c(".xlsx", ".xls", ".csv")),
    div(class = "data-actions", example_button(ns), downloadLink(ns("template"), "Empty Excel template", class = "template-link")),
    if (select) selectInput(ns("item"), "Item", choices = c("(manual input)" = "")),
    uiOutput(ns("check"))
  )
}

# Calls on_select(row, lead_unit) when an item is chosen. Returns the shared list.
# auto: TRUE = the first item is chosen as soon as a list is loaded in any tab.
item_input_server <- function(id, on_select = NULL, auto = TRUE) {
  moduleServer(id, function(input, output, session) {
    store <- item_store(session)
    load <- function(expr) {
      res <- tryCatch(expr, error = function(e) e)
      if (inherits(res, "error")) showNotification(conditionMessage(res), type = "error", duration = 10) else store(res)
    }
    observeEvent(input$items_file, load(read_items(read_data_file(input$items_file$datapath, input$items_file$name))))
    observeEvent(input$example, load(read_items(example_items())))

    if (!is.null(on_select)) {
      observeEvent(store(), {
        it <- store()$data$item
        updateSelectInput(session, "item", choices = c("(manual input)" = "", it),
                          selected = if (isTruthy(input$item) && input$item %in% it) input$item else if (auto) it[1] else "")
      })
      observeEvent(list(input$item, store()), {
        req(input$item, store(), input$item %in% store()$data$item)
        on_select(as.list(store()$data[match(input$item, store()$data$item), ]), store()$lead_unit)
      })
    }
    output$check <- renderUI({
      s <- store(); if (is.null(s)) return(NULL)
      div(class = if (length(s$notes)) "data-check warn" else "data-check",
          div(icon(if (length(s$notes)) "triangle-exclamation" else "circle-check"), paste0(" ", count_text(nrow(s$data), "item"), " loaded")),
          if (length(s$notes)) tags$ul(lapply(s$notes, tags$li)))
    })
    output$template <- downloadHandler(
      filename = function() "inventory_items_template.xlsx",
      content = function(file) {
        empty <- example_items()[1:3, ]; empty[] <- lapply(empty, function(x) x[NA])
        writexl::write_xlsx(list(Items = empty, Instructions = data.frame(Instructions = c(
          "One row per item. Item code, Annual demand and Unit cost are required.",
          "The other columns are optional: if one is missing, the value on the screen is used.",
          "Interest rate: in percent per year. A column 'Holding cost' (per unit per year) can be used instead.",
          "Lead time: write the unit in the column name - (days), (weeks), (months) or (years).",
          "For the Newsvendor tab you can add: Selling price, Salvage value, Mean demand, Standard deviation."))), file)
      })
    store
  })
}


# ---------------------------------------------------------------------
# 4) COMMON INPUTS
# ---------------------------------------------------------------------
number_with_unit <- function(ns, id, label, value, unit) {
  fluidRow(class = "with-unit",
    column(7, numericInput(ns(id), label, value, min = 0)),
    column(5, selectInput(ns(paste0(id, "_unit")), "per", setNames(time_units, time_units), selected = unit)))
}
lead_time_ui <- function(ns, value, unit) {
  fluidRow(class = "with-unit",
    column(7, numericInput(ns("lead"), "Lead time \u03c4", value, min = 0)),
    column(5, selectInput(ns("lead_unit"), "in", setNames(time_units, paste0(time_units, "s")), selected = unit)))
}
work_days_ui <- function(ns) numericInput(ns("work_days"), "Working days per year", 250, min = 1, max = 366, step = 1)

holding_ui <- function(ns, h, i, c = NULL, mode = "ic") tagList(
  radioButtons(ns("hold_mode"), "Holding cost", c("I x c (interest rate x unit cost)" = "ic", "Enter h directly" = "h"), selected = mode),
  conditionalPanel("input.hold_mode == 'ic'", ns = ns,
    numericInput(ns("hold_i"), "Interest rate I (% per year)", i, min = 0),
    if (!is.null(c)) numericInput(ns("unit_cost"), "Unit cost c", c, min = 0)),
  conditionalPanel("input.hold_mode == 'h'", ns = ns,
    numericInput(ns("hold_h"), "Holding cost h (per unit per year)", h, min = 0)))

read_work_days <- function(input) {
  d <- check_number(input$work_days, "Working days per year")
  validate(need(d >= 1 && d <= 366, "Working days per year must be between 1 and 366."))
  d
}

# Every quantity is rounded up to whole units. If the next smaller whole quantity would be
# visibly cheaper, this sentence says so. cost: cost of an order quantity.
rounding_note <- function(exact, Q, cost, what = "would cost") {
  low <- floor(exact)
  if (low < 1 || low >= Q) return(NULL)
  a <- cost(low); b <- cost(Q)
  if (a < b && num_text(a) != num_text(b)) paste0(" Rounding down to ", units_text(low), " ", what, " ", num_text(a), " instead of ", num_text(b), ".")
}

# Holding cost per unit per year from the screen; `unit_cost` can be a vector.
read_holding <- function(input, unit_cost = NULL) {
  if (identical(input$hold_mode, "h")) return(check_number(input$hold_h, "The holding cost h"))
  i <- check_number(input$hold_i, "The interest rate I") / 100
  i * if (is.null(unit_cost)) check_number(input$unit_cost, "The unit cost c") else unit_cost
}

# Puts the values of the chosen item into the input boxes.
fill_item_inputs <- function(session, row, lead_unit = NULL) {
  has <- function(x) !is.null(x) && !is.na(x)
  updateNumericInput(session, "demand", value = row$demand)
  updateSelectInput(session, "demand_unit", selected = "year")
  if (has(row$unit_cost)) updateNumericInput(session, "unit_cost", value = row$unit_cost)
  if (has(row$order_cost)) updateNumericInput(session, "order_cost", value = row$order_cost)
  if (has(row$hold_h)) {
    updateNumericInput(session, "hold_h", value = row$hold_h); updateRadioButtons(session, "hold_mode", selected = "h")
  } else if (has(row$hold_i)) {
    updateNumericInput(session, "hold_i", value = 100 * row$hold_i); updateRadioButtons(session, "hold_mode", selected = "ic")
  }
  if (has(row$lead)) {
    updateNumericInput(session, "lead", value = row$lead)
    if (!is.null(lead_unit)) updateSelectInput(session, "lead_unit", selected = lead_unit)
  }
  missing <- c(if (!has(row$order_cost)) "ordering cost", if (!has(row$hold_h) && !has(row$hold_i)) "holding cost")
  if (length(missing) > 0)
    showNotification(paste0(row$item, " has no ", paste(missing, collapse = " and no "), " in the item list: check the value in its box."),
                     type = "warning", id = session$ns("missing_values"))
}

# One value per item: from the file, or - where the file has none - from the screen.
item_or_screen <- function(items, col, screen) {
  v <- if (is.null(items[[col]])) rep(NA_real_, nrow(items)) else items[[col]]
  if (anyNA(v)) v[is.na(v)] <- screen()
  v
}
# Note for every item: which values were missing in the file and come from the screen.
# cols: label = column name(s); a value is missing if all its columns are empty.
screen_values_note <- function(items, cols) {
  missing <- vapply(cols, function(cc) Reduce(`&`, lapply(cc, function(x) if (is.null(items[[x]])) rep(TRUE, nrow(items)) else is.na(items[[x]]))),
                    logical(nrow(items)))
  missing <- matrix(missing, nrow(items))
  apply(missing, 1, function(m) if (any(m)) paste("not in the list, taken from the screen:", paste(names(cols)[m], collapse = ", ")) else "")
}
item_holding <- function(items, input) {
  h <- if (is.null(items$hold_h)) rep(NA_real_, nrow(items)) else items$hold_h
  i <- if (is.null(items$hold_i)) rep(NA_real_, nrow(items)) else items$hold_i
  h[is.na(h)] <- (i * items$unit_cost)[is.na(h)]
  if (anyNA(h)) h[is.na(h)] <- (if (identical(input$hold_mode, "h")) rep(read_holding(input), nrow(items)) else read_holding(input, items$unit_cost))[is.na(h)]
  h
}
