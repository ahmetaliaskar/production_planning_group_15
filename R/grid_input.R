# =====================================================================
# Shared tools of the Facility Layout, Facility Location and Inventory
# Planning modules:
#   1) an editable table (type in the cells or paste a block from Excel)
#   2) checks that turn typed text into numbers, with clear warnings
#   3) result tables with highlighted cells, the one-sentence summary,
#      warnings and the Excel / csv downloads
# No planning method is calculated in this file.
# =====================================================================


# ---------------------------------------------------------------------
# 1) EDITABLE TABLE
# ---------------------------------------------------------------------
# The cells are kept as text (a character matrix with column names), so that
# the app can say exactly which cell is wrong.

grid_input_ui <- function(id, label, add_rows = TRUE, hint = NULL) {
  ns <- NS(id)
  div(class = "grid-block",
      tags$label(class = "control-label", label),
      uiOutput(ns("table")),
      if (add_rows) div(class = "grid-actions",
        actionLink(ns("add"), "+ Add row"), actionLink(ns("drop"), "- Remove last row")),
      if (!is.null(hint)) helpText(hint))
}

# value:      character matrix with column names (the starting content)
# row_labels: fixed names in front of the rows (NULL = none)
# diagonal:   FALSE = the diagonal cells of a square chart are closed
# Returns list(values = reactive with the matrix, set = function to replace it).
grid_input_server <- function(id, value, row_labels = NULL, diagonal = TRUE) {
  moduleServer(id, function(input, output, session) {
    shown   <- reactiveVal(list(value = value, rows = row_labels, version = 1))  # what is drawn
    current <- reactiveVal(value)                                                # what is typed

    set <- function(value, row_labels = NULL) {
      isolate(shown(list(value = value, rows = row_labels, version = shown()$version + 1)))
      current(value)
    }

    observeEvent(input$cells, {
      msg <- input$cells
      s <- shown()
      if (!identical(as.numeric(msg$version), as.numeric(s$version))) return()   # old table
      m <- do.call(rbind, lapply(msg$cells, function(r) as.character(unlist(r))))
      if (is.null(m) || ncol(m) != ncol(s$value)) return()
      colnames(m) <- colnames(s$value)
      if (isTRUE(msg$grow) && is.null(s$rows)) set(m) else if (nrow(m) == nrow(s$value)) current(m)
    })
    observeEvent(input$add, set(rbind(current(), ""), NULL))
    observeEvent(input$drop, if (nrow(current()) > 1) set(current()[-nrow(current()), , drop = FALSE], NULL))

    output$table <- renderUI({
      s <- shown(); m <- s$value
      cell <- function(i, j) {
        if (!diagonal && i == j) return(tags$td(class = "closed", "-", tags$input(type = "hidden", value = "")))
        where <- paste(if (is.null(s$rows)) paste("row", i) else s$rows[i], colnames(m)[j], sep = ", ")
        tags$td(tags$input(type = "text", value = m[i, j], autocomplete = "off", `aria-label` = where))
      }
      div(class = "grid-scroll",
          tags$table(class = "grid-input", `data-grid` = session$ns("cells"), `data-version` = s$version,
                     `data-grow` = if (is.null(s$rows)) "1" else "0",
            tags$thead(tags$tr(if (!is.null(s$rows)) tags$th(""), lapply(colnames(m), tags$th))),
            tags$tbody(lapply(seq_len(nrow(m)), function(i)
              tags$tr(if (!is.null(s$rows)) tags$th(s$rows[i]),
                      lapply(seq_len(ncol(m)), function(j) cell(i, j)))))))
    })

    list(values = reactive(current()), set = set)
  })
}

# A data frame as the text matrix of an editable table.
as_grid <- function(df) {
  m <- vapply(df, function(x) {
    x <- if (is.numeric(x)) format(x, trim = TRUE, scientific = FALSE, digits = 12, drop0trailing = TRUE) else as.character(x)
    ifelse(is.na(x) | x == "NA", "", x)
  }, character(nrow(df)))
  matrix(m, nrow = nrow(df), dimnames = list(NULL, names(df)))
}

# The same table with other row / column names; cells keep their position.
resize_grid <- function(m, n_row, col_names) {
  out <- matrix("", n_row, length(col_names), dimnames = list(NULL, col_names))
  r <- seq_len(min(n_row, nrow(m))); k <- seq_len(min(ncol(m), ncol(out)))
  out[r, k] <- m[r, k]
  out
}

# Browser side: sends the table after an edit; pastes blocks copied from Excel;
# Enter moves to the cell below.
grid_input_js <- function() {
  tags$script(HTML("
    (function () {
      function rowsOf(t) {
        return Array.prototype.map.call(t.tBodies[0].rows, function (r) {
          return Array.prototype.map.call(r.querySelectorAll('input'), function (i) { return i.value.trim(); });
        });
      }
      function send(t, cells, grow) {
        Shiny.setInputValue(t.dataset.grid, { version: +t.dataset.version, grow: grow, cells: cells }, { priority: 'event' });
      }
      function place(inp) {
        var tr = inp.closest('tr');
        return { r: Array.prototype.indexOf.call(tr.parentNode.rows, tr),
                 c: Array.prototype.indexOf.call(tr.querySelectorAll('input'), inp) };
      }
      document.addEventListener('change', function (e) {
        var t = e.target.closest && e.target.closest('table.grid-input');
        if (t) send(t, rowsOf(t), false);
      });
      document.addEventListener('keydown', function (e) {
        var t = e.key === 'Enter' && e.target.closest && e.target.closest('table.grid-input');
        if (!t) return;
        var p = place(e.target), next = t.tBodies[0].rows[p.r + 1];
        if (next) next.querySelectorAll('input')[p.c].focus(); else e.target.blur();
      });
      document.addEventListener('paste', function (e) {
        var t = e.target.closest && e.target.closest('table.grid-input');
        if (!t) return;
        var text = (e.clipboardData || window.clipboardData).getData('text').replace(/\\r/g, '').replace(/\\n+$/, '');
        if (!/[\\t\\n]/.test(text)) return;                     // one value: normal paste
        e.preventDefault();
        var p = place(e.target), cells = rowsOf(t), width = cells[0].length, grow = false;
        text.split('\\n').forEach(function (line, i) {
          var r = p.r + i;
          if (r >= cells.length) {
            if (t.dataset.grow !== '1') return;
            cells.push(new Array(width).fill('')); grow = true;
          }
          line.split('\\t').forEach(function (v, j) { if (p.c + j < width) cells[r][p.c + j] = v.trim(); });
        });
        if (!grow) Array.prototype.forEach.call(t.tBodies[0].rows, function (row, r) {
          row.querySelectorAll('input').forEach(function (inp, c) { if (inp.type !== 'hidden') inp.value = cells[r][c]; });
        });
        send(t, grow ? cells : rowsOf(t), grow);
      });
    })();
  "))
}


# ---------------------------------------------------------------------
# 2) CHECKS
# ---------------------------------------------------------------------

# Rows in which nothing was typed are ignored.
drop_empty_rows <- function(m) m[rowSums(m != "") > 0, , drop = FALSE]

# Turns the cells of an editable table into numbers.
# rows:  names of the rows used in the warnings;  blank: value of an empty cell
#        (NULL = an empty cell is an error);  min: smallest allowed value;
# M:     TRUE = the letter M is accepted ("not allowed") and becomes Inf.
grid_numbers <- function(m, what, rows = paste("row", seq_len(nrow(m))), blank = NULL, min = 0, M = FALSE) {
  x <- matrix(as_number(as.vector(m)), nrow(m), ncol(m), dimnames = list(NULL, colnames(m)))
  if (M) x[toupper(m) == "M"] <- Inf
  if (!is.null(blank)) x[m == ""] <- blank
  first <- function(bad) { w <- which(bad, arr.ind = TRUE)[1, ]; paste0(what, " - ", rows[w[1]], ", ", colnames(m)[w[2]]) }
  empty <- m == "" & is.null(blank)
  if (any(empty)) validate(paste0(first(empty), ": the value is missing."))
  text <- m != "" & is.na(x)
  if (any(text)) validate(paste0(first(text), ": '", m[text][1], "' is not a number."))
  low <- !is.na(x) & x < min
  if (any(low)) validate(paste0(first(low), ": the value cannot be ", if (min == 0) "negative." else paste0("below ", min, ".")))
  x
}

# One numeric box: missing, negative or zero values give a warning.
check_number <- function(x, label, zero_ok = FALSE) {
  if (is.null(x) || length(x) != 1 || is.na(x)) validate(paste0(label, " is missing."))
  if (x < 0) validate(paste0(label, " cannot be negative."))
  if (x == 0 && !zero_ok) validate(paste0(label, " must be larger than 0."))
  x
}

# "A, B, C" -> c("A", "B", "C")
parse_names <- function(text, what, at_least = 1) {
  x <- trimws(strsplit(if (is.null(text)) "" else text, ",")[[1]])
  x <- x[x != ""]
  validate(need(length(x) >= at_least, paste0("Enter at least ", at_least, " ", what, ", separated by commas.")),
           need(!anyDuplicated(x), paste0("Two ", what, " have the same name.")))
  x
}

# Names typed in the first column of a table.
check_row_names <- function(x, what) {
  validate(need(all(x != ""), paste0("Every ", what, " needs a name.")),
           need(!anyDuplicated(x), paste0("Two rows have the same ", what, " name.")))
  x
}

ceil_units <- function(x) ceiling(x - 1e-9)     # whole units, rounded up


# ---------------------------------------------------------------------
# 3) RESULTS
# ---------------------------------------------------------------------

# Result table. Numbers are rounded and right-aligned. `marks`: a matrix of
# css classes, one per cell ("" = none): hl, best, zero, cover, star, total.
result_table <- function(df, digits = 2, marks = NULL) {
  numeric_col <- vapply(df, is.numeric, logical(1))
  text <- lapply(df, function(x) if (is.numeric(x)) fmt_num(x, digits) else ifelse(is.na(x), "", as.character(x)))
  cls <- function(i, j) paste(if (numeric_col[j]) "num", if (!is.null(marks) && nzchar(marks[i, j])) paste0("m-", strsplit(marks[i, j], " ")[[1]], collapse = " "))
  div(class = "shiny-table-output",
      tags$table(class = "table shiny-table result-table",
        tags$thead(tags$tr(lapply(seq_along(df), function(j) tags$th(class = if (numeric_col[j]) "num", names(df)[j])))),
        tags$tbody(lapply(seq_len(nrow(df)), function(i)
          tags$tr(lapply(seq_along(df), function(j) tags$td(class = cls(i, j), text[[j]][i])))))))
}

# css class for whole rows, for result_table(marks = ...)
mark_rows <- function(df, rows, class = "best") {
  m <- matrix("", nrow(df), ncol(df)); m[rows, ] <- class; m
}

# Top of the results: the one-sentence summary, or the warning if an input is wrong.
# The other outputs use quiet(result) and stay empty while there is a warning.
render_summary <- function(result, sentence) {
  renderUI({
    r <- tryCatch(result(), error = function(e) e)
    if (inherits(r, "error")) {
      if (!nzchar(conditionMessage(r))) return(NULL)
      return(div(class = "input-warning", role = "alert", icon("triangle-exclamation"), span(conditionMessage(r))))
    }
    div(class = "policy-sentence", sentence(r))
  })
}
quiet <- function(result) tryCatch(result(), error = function(e) req(FALSE))

# Notes about the data (orange box); nothing when there is no note.
note_box <- function(notes) {
  if (length(notes) == 0) return(NULL)
  div(class = "data-check warn", div(icon("triangle-exclamation"), " Please note"), tags$ul(lapply(notes, tags$li)))
}

# Title of a table with its download buttons.
table_head <- function(title, ...) div(class = "table-head", h4(title), div(class = "head-buttons", ...))
excel_button <- function(id) downloadButton(id, "Download Excel", class = "btn-sm btn-outline-secondary")
csv_button   <- function(id) downloadButton(id, "Download csv", class = "btn-sm btn-outline-secondary")

download_excel <- function(name, sheets) downloadHandler(
  filename = function() paste0(name, ".xlsx"),
  content = function(file) writexl::write_xlsx(sheets(), file))
download_csv <- function(name, table) downloadHandler(
  filename = function() paste0(name, ".csv"),
  content = function(file) utils::write.csv(table(), file, row.names = FALSE, na = ""))

clear_button <- function(ns) actionLink(ns("clear"), "Clear the table", class = "template-link")

# Map used by the location and layout pages: equal scale on both axes.
# top: extra room for a legend, as a share of the height.
map_frame <- function(x, y, xlab = "x", ylab = "y", main = "", top = 0) {
  pad <- function(v) { r <- range(v); d <- max(diff(range(x)), diff(range(y)), 1) * 0.12; r + c(-d, d) }
  plot_setup()
  plot(NA, xlim = pad(x), ylim = pad(y) + c(0, top * diff(pad(y))), xlab = xlab, ylab = ylab, axes = FALSE, asp = 1)
  if (nzchar(main)) title(main = main, adj = 0, line = 1.6)
  u <- par("usr")
  abline(h = pretty(u[3:4]), v = pretty(u[1:2]), col = app_colors$grid, lwd = 0.8)
  axis(1, lwd = 0); axis(2, lwd = 0)
}
