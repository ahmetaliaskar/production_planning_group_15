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
    x <- if (is.numeric(x)) format(x, trim = TRUE, scientific = FALSE, digits = 12, drop0trailing = TRUE) else as_text(x)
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
  unclear <- matrix(is.na(decimal_sign(as.vector(m))) & number_form(",", "[.]", as.vector(m))$unclear, nrow(m), ncol(m))
  if (M) x[toupper(m) == "M"] <- Inf
  if (!is.null(blank)) x[m == ""] <- blank
  first <- function(bad) { w <- which(bad, arr.ind = TRUE)[1, ]; paste0(what, " - ", rows[w[1]], ", ", colnames(m)[w[2]]) }
  empty <- m == "" & is.null(blank)
  if (any(empty)) validate(paste0(first(empty), ": the value is missing."))
  text <- m != "" & is.na(x)
  if (any(text)) validate(paste0(first(text), ": '", m[text][1], "' is not a number."))
  if (any(unclear)) validate(paste0(first(unclear), ": '", m[unclear][1], "' can mean ", sub(",", "", m[unclear][1]), " or ",
                                    sub(",", ".", m[unclear][1]), ". Type it in one of these two ways."))
  high <- is.finite(x) & abs(x) > largest_number
  if (any(high)) validate(paste0(first(high), ": the number is too large."))
  low <- !is.na(x) & x < min
  if (any(low)) validate(paste0(first(low), ": the value cannot be ", if (min == 0) "negative." else paste0("below ", min, ".")))
  x
}

# One numeric box: missing, negative, zero or far too large values give a warning.
check_number <- function(x, label, zero_ok = FALSE) {
  if (is.null(x) || length(x) != 1 || is.na(x)) validate(paste0(label, " is missing."))
  if (abs(x) > largest_number) validate(paste0(label, " is too large."))
  if (x < 0) validate(paste0(label, " cannot be negative."))
  if (x == 0 && !zero_ok) validate(paste0(label, " must be larger than 0."))
  x
}

# "A, B, C" -> c("A", "B", "C")
parse_names <- function(text, what, at_least = 1) {
  x <- trimws(strsplit(if (is.null(text)) "" else text, ",")[[1]])
  x <- x[x != ""]
  validate(need(length(x) >= at_least, paste0("Enter ", if (at_least > 1) paste("at least", at_least) else "the", " ", what, ", separated by commas.")),
           need(!anyDuplicated(x), paste0("Two ", what, " have the same name.")))
  x
}

# Names typed in the first column of a table.
check_row_names <- function(x, what) {
  validate(need(all(x != ""), paste0("Every ", what, " needs a name.")),
           need(!anyDuplicated(x), paste0("Two rows have the same ", what, " name.")))
  x
}

# Whole units, rounded up. 100.0000000001 is 100: the last digits come from the calculation.
ceil_units <- function(x) ceiling(x - pmax(1e-9, 1e-12 * abs(x)))

# Smallest / largest values and ranks; two values that differ only in the last digits of
# the calculation are equal.
is_lowest <- function(v) v <= min(v) + 1e-12 * abs(min(v))
rank_lowest <- function(v) vapply(v, function(x) 1 + sum(v < x - 1e-12 * abs(x)), numeric(1))

# Runs action(value) only when the value is really different from the last one. A reactive
# also counts as changed when it is calculated again with the same result (e.g. the demand
# after another cost was typed); then the numbers typed by the user must stay.
on_change <- function(value, action) {
  last <- reactiveVal(NULL)
  observe({
    v <- tryCatch(value(), error = function(e) NULL)
    if (!is.null(v)) last(v)
  })
  observeEvent(last(), action(last()))
}


# ---------------------------------------------------------------------
# 3) RESULTS
# ---------------------------------------------------------------------

# Result table. Numbers are rounded and right-aligned. `marks`: a matrix of
# css classes, one per cell ("" = none): hl, best, zero, cover, star, total.
result_table <- function(df, digits = 2, marks = NULL) {
  numeric_col <- vapply(df, is.numeric, logical(1))
  # the cells are written column by column, because a list of thousands of items has many of them
  cells <- lapply(seq_along(df), function(j) {
    x <- df[[j]]
    text <- if (numeric_col[j]) num_text(x, digits) else htmltools::htmlEscape(ifelse(is.na(x), "", as.character(x)))
    mark <- if (is.null(marks)) "" else gsub("([^ ]+)", "m-\\1", marks[, j])
    paste0("<td class=\"", trimws(paste(if (numeric_col[j]) "num" else "", mark)), "\">", text, "</td>")
  })
  rows <- if (nrow(df) > 0) paste0("<tr>", do.call(paste0, cells), "</tr>", collapse = "\n")
  div(class = "shiny-table-output",
      tags$table(class = "table shiny-table result-table",
        tags$thead(tags$tr(lapply(seq_along(df), function(j) tags$th(class = if (numeric_col[j]) "num", names(df)[j])))),
        tags$tbody(HTML(rows))))
}

# css class for whole rows, for result_table(marks = ...)
mark_rows <- function(df, rows, class = "best") {
  m <- matrix("", nrow(df), ncol(df)); m[rows, ] <- class; m
}

# The warning at the top of the results. The outputs below it stop with the same
# message; the style sheet hides them, so the message is shown once.
warning_box <- function(e) {
  if (!nzchar(conditionMessage(e))) return(NULL)
  text <- if (inherits(e, "validation")) conditionMessage(e)
          else "This cannot be calculated for this data. Please check the numbers and the settings."
  div(class = "input-warning", role = "alert", icon("triangle-exclamation"), span(text))
}

# Top of the results: the one-sentence summary, or the warning if an input is wrong.
# The other outputs use quiet(result) and stay empty while there is a warning.
render_summary <- function(result, sentence) {
  renderUI({
    r <- tryCatch(result(), error = function(e) e)
    if (inherits(r, "error")) return(warning_box(r))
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
  d <- max(diff(range(x)), diff(range(y)))
  if (d <= 1e-9 * max(abs(c(x, y)))) d <- max(1, 0.01 * abs(c(x, y)))        # all points at one place
  pad <- function(v) range(v) + c(-0.12, 0.12) * d
  plot_setup()
  plot(NA, xlim = pad(x), ylim = pad(y) + c(0, top * diff(pad(y))), xlab = "", ylab = "", axes = FALSE, asp = 1)
  plot_xlab(xlab)
  if (nzchar(main)) plot_title(main)
  u <- par("usr")
  ticks <- function(from, to) { at <- pretty(c(from, to)); at[at >= from & at <= to] }
  h <- ticks(u[1], u[2]); v <- ticks(u[3], u[4])
  abline(h = v, v = h, col = app_colors$grid, lwd = 0.8)
  bottom_axis(h, axis_numbers(h), ticks = FALSE)
  axis(2, at = v, labels = axis_numbers(v), lwd = 0)
  plot_ylab(ylab, axis_numbers(v))
}

# Names next to the points of a chart. Each name takes the first free place around its
# point (above, below, right, left, then the corners), so that it covers no other name and
# no other point; if there is no place for a long name, it is cut. A name without a free
# place is left out: the tables show all of them.
# size: cex of the points; a point with the label "" only keeps its place free.
# taken: places of other texts in inches (left, right, bottom, top).
point_labels <- function(x, y, labels, size = 1, cex = 0.75, font = 1, col = app_colors$ink_2, below = FALSE, taken = NULL) {
  n <- length(x); labels <- as.character(labels)
  if (!any(nzchar(labels))) return(invisible(NULL))
  size <- rep_len(size, n); cex <- rep_len(cex, n); font <- rep_len(font, n); col <- rep_len(col, n)
  px <- grconvertX(x, "user", "inches"); py <- grconvertY(y, "user", "inches")
  r <- 0.19 * par("cin")[2] * size                                           # radius of a round point
  used <- rbind(cbind(px - r, px + r, py - r, py + r), taken)                # left, right, bottom, top
  u <- par("usr"); page <- c(grconvertX(u[1:2], "user", "inches"), grconvertY(u[3:4], "user", "inches"))
  covered <- function(b, other) sum(pmax(0, pmin(b[2], other[, 2]) - pmax(b[1], other[, 1])) * pmax(0, pmin(b[4], other[, 4]) - pmax(b[3], other[, 3])))
  side <- rbind(c(0, 1), c(0, -1), c(1, 0), c(-1, 0), c(1, 1), c(-1, 1), c(1, -1), c(-1, -1))
  if (below) side[1:2, ] <- side[2:1, ]
  free_place <- function(i, label) {
    w <- strwidth(label, "inches", cex[i], font[i]) / 2; h <- 1.2 * strheight(label, "inches", cex[i], font[i]) / 2
    for (k in seq_len(nrow(side))) {
      gap <- if (all(side[k, ] != 0)) 0.7 * r[i] + 0.02 else r[i] + 0.035
      cx <- px[i] + side[k, 1] * (gap + w); cy <- py[i] + side[k, 2] * (gap + h)
      b <- c(cx - w, cx + w, cy - h, cy + h)
      inside <- b[1] >= page[1] - 0.02 && b[2] <= page[2] + 0.02 && b[3] >= page[3] - 0.02 && b[4] <= page[4] + 0.02
      if (inside && covered(b, used[-i, , drop = FALSE]) < 0.01 * 4 * w * h) return(b)
    }
    NULL
  }
  for (i in which(nzchar(labels))) for (label in unique(c(labels[i], short_name(labels[i], 12)))) {
    b <- free_place(i, label)
    if (is.null(b)) next
    text(grconvertX(mean(b[1:2]), "inches", "user"), grconvertY(mean(b[3:4]), "inches", "user"), label, cex = cex[i], font = font[i], col = col[i], xpd = TRUE)
    used <- rbind(used, b)
    break
  }
}
