# =====================================================================
# Look and feel of the whole application
#   1) colors, the Bootstrap 5 theme (bslib) and the page CSS
#   2) helpers for base-R plots so that every chart looks the same
#   3) summary "tiles" (big numbers above the results)
#   4) the Home page
# No calculations are done in this file.
# =====================================================================


# ---------------------------------------------------------------------
# 1) COLORS, THEME AND CSS
# ---------------------------------------------------------------------
app_colors <- list(
  surface   = "#ffffff",
  page      = "#f4f6f9",
  # charts are drawn on a transparent background so they sit on the panel color
  # of both the light and the dark theme; text and lines use mid tones that
  # stay readable on either
  ink       = "#5a6576",   # chart titles
  ink_2     = "#6b7686",   # axis labels, actual demand line
  muted     = "#7d8796",   # axis numbers
  grid      = "#94a3b833",
  border    = "#94a3b855",
  navy      = "#0f1b2d",   # navigation bar
  plot_bg     = "transparent",
  on_mark     = "#ffffff",     # text on a colored mark
  bar_dim     = "#3b7de85c",   # bars that are not highlighted
  band_future = "#3b7de814",   # shaded future area
  band_test   = "#14a37f17",   # shaded hold-out area
  series    = c("#3b7de8", "#e8862a", "#14a37f", "#8b5cf6",
                "#e0507f", "#64748b", "#0ea5c0", "#dc5050")
)

app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bg = app_colors$page, fg = "#0f172a",
    primary = "#2563eb", secondary = "#64748b",
    base_font = bslib::font_collection("IBM Plex Sans", "-apple-system", "BlinkMacSystemFont", "Segoe UI",
                                       "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
    heading_font = bslib::font_collection("Manrope", "IBM Plex Sans", "Segoe UI", "sans-serif"),
    "border-radius" = "0.375rem",
    "font-size-base" = "0.875rem"
  )
}

app_css <- function() {
  tags$style(HTML(sprintf("
    body { background: %1$s; }
    .navbar { background: %2$s !important; box-shadow: 0 1px 0 rgba(0,0,0,.08); }
    .navbar .navbar-brand { font-weight: 700; letter-spacing: .2px; color: #fff !important; }
    .navbar .nav-link { color: rgba(255,255,255,.82) !important; }
    .navbar .nav-link:hover, .navbar .nav-link.active, .navbar .show > .nav-link { color: #fff !important; }
    .navbar .dropdown-menu { border: 1px solid %3$s; box-shadow: 0 8px 24px rgba(0,0,0,.10); }
    .dropdown-header { font-size: .72rem; text-transform: uppercase; letter-spacing: .06em; color: %4$s; }
    .container-fluid > .tab-content { padding: 18px 8px 40px; }

    /* settings of a method */
    .well { background: %5$s; border: 1px solid %3$s; border-radius: 12px;
            box-shadow: 0 1px 2px rgba(0,0,0,.04); padding: 18px; }
    .well h4 { font-size: .8rem; text-transform: uppercase; letter-spacing: .06em;
               color: %4$s; margin-top: 18px; }
    .well .help-block, .well .form-text { color: %4$s; font-size: .85rem; }
    .form-label, .control-label { font-weight: 600; font-size: .88rem; }

    /* results */
    .col-sm-8 > h4, .col-sm-8 h4 { font-size: .8rem; text-transform: uppercase; letter-spacing: .06em;
               color: %4$s; margin: 22px 0 8px; font-weight: 700; }
    .result-title { font-size: 1.25rem; font-weight: 700; color: %6$s; margin: 4px 0 12px; }
    .result-note { color: %4$s; font-size: .9rem; }
    .shiny-plot-output { background: %5$s; border: 1px solid %3$s; border-radius: 12px;
               overflow: hidden; box-sizing: border-box; }
    .shiny-table-output { overflow-x: auto; }
    table.shiny-table { background: %5$s; border: 1px solid %3$s; border-radius: 10px;
               border-collapse: separate; border-spacing: 0; overflow: hidden;
               font-size: .85rem; font-variant-numeric: tabular-nums; margin-bottom: 6px; }
    table.shiny-table thead th { background: #f1f1ee; color: %4$s; font-weight: 600;
               border-bottom: 1px solid %3$s !important; white-space: nowrap; }
    table.shiny-table td, table.shiny-table th { padding: 6px 12px !important; }
    table.shiny-table tbody tr:nth-child(even) { background: #fafaf8; }
    table.shiny-table tbody tr:hover { background: #eef4fc; }
    .shiny-output-error-validation { color: %4$s; background: %5$s; border: 1px dashed %3$s;
               border-radius: 10px; padding: 14px; }

    /* summary tiles */
    .kpi-row { display: flex; flex-wrap: wrap; gap: 12px; margin: 4px 0 14px; }
    .kpi { flex: 1 1 150px; background: %5$s; border: 1px solid %3$s; border-radius: 12px;
           padding: 12px 16px; }
    .kpi .kpi-label { font-size: .75rem; text-transform: uppercase; letter-spacing: .06em; color: %4$s; }
    .kpi .kpi-value { font-size: 1.45rem; font-weight: 700; color: %6$s;
           font-variant-numeric: tabular-nums; line-height: 1.3; }
    .kpi .kpi-sub { font-size: .8rem; color: %4$s; }
    .kpi .kpi-text { font-size: 1.1rem; line-height: 1.35; }

    .formula-box { background: #f3f7fd; border: 1px solid #d6e4f7; border-radius: 10px;
           padding: 10px 12px; margin-bottom: 14px; color: %6$s; font-size: .92rem; overflow-x: auto; }
    .formula-box > div + div { margin-top: 4px; }
    .data-actions { display: flex; align-items: center; justify-content: space-between; gap: 8px;
           flex-wrap: wrap; margin: -6px 0 14px; }
    .data-actions .example-btn { margin: 0; }
    .template-link { font-size: .82rem; }
    .data-check { font-size: .82rem; border-radius: 8px; padding: 8px 10px; margin: -4px 0 14px;
           background: #edf8f3; border: 1px solid #c7e9da; color: %6$s; }
    .data-check.warn { background: #fff7e6; border-color: #f3d9a4; }
    .data-check ul { margin: 4px 0 0; padding-left: 18px; }
    .help-icon { display: inline-flex; align-items: center; justify-content: center; width: 16px; height: 16px;
           margin-left: 6px; border-radius: 50%%; background: #e3ecf9; color: %7$s; font-size: .7rem;
           font-weight: 700; cursor: help; vertical-align: middle; }
    .help-icon:hover, .help-icon:focus { background: %7$s; color: #fff; outline: none; }
    .tooltip-inner { max-width: 280px; text-align: left; font-size: .8rem; }
    .table-head { display: flex; align-items: flex-end; justify-content: space-between; gap: 10px;
           margin: 22px 0 8px; }
    .table-head h4 { margin: 0 !important; }
    /* drag and drop: the settings of a page accept a dropped file */
    .shiny-input-container:has(input[type=file]) .form-control { border-style: dashed; }
    .shiny-input-container:has(input[type=file])::after {
           content: 'or drag and drop a file anywhere on this panel'; display: block;
           font-size: .78rem; color: %4$s; margin-top: 4px; }
    .well.drop-active { outline: 3px dashed %7$s; outline-offset: -6px; background: #eef4fc; }
    .empty-state { background: %5$s; border: 1px dashed #c9c8c2; border-radius: 12px;
           padding: 44px 24px; color: %4$s; text-align: center; margin-bottom: 14px; }
    .empty-state { cursor: pointer; transition: background .15s, border-color .15s; }
    .empty-state:hover { border-color: %7$s; background: #f7faff; }
    .empty-state.drop-active { border: 2px dashed %7$s; background: #eef4fc; }
    .empty-state .empty-icon { font-size: 1.8rem; color: %7$s; margin-bottom: 6px; }
    .empty-state .empty-title { font-weight: 700; color: %6$s; font-size: 1.05rem; margin-bottom: 4px; }
    .shiny-plot-output:not(:has(img)) { border: none; background: transparent; padding: 0; }
    .col-sm-8:has(.empty-state) > h4 { display: none; }

    /* home page */
    .hero { background: linear-gradient(135deg, %2$s 0%%, #1f5a96 100%%); color: #fff;
            border-radius: 16px; padding: 34px 32px; margin-bottom: 20px; }
    .hero h1 { font-weight: 800; font-size: 2rem; margin: 0 0 6px; }
    .hero p { color: rgba(255,255,255,.85); margin: 0; font-size: 1.02rem; }
    .home-card { background: %5$s; border: 1px solid %3$s; border-radius: 14px; padding: 20px 22px;
            height: calc(100%% - 16px); margin-bottom: 16px; }
    .home-card h3 { font-size: 1.05rem; font-weight: 700; margin: 0 0 4px; }
    .home-card .tag { display: inline-block; font-size: .72rem; font-weight: 600; color: %7$s;
            background: #e8f1fc; border-radius: 999px; padding: 2px 10px; margin-bottom: 10px; }
    .home-card ul { padding-left: 18px; margin: 0; color: %4$s; }
    .home-card li { margin: 2px 0; }
    .home-card.clickable { cursor: pointer; transition: border-color .15s, box-shadow .15s, transform .15s; }
    .home-card.clickable:hover { border-color: %7$s; box-shadow: 0 6px 18px rgba(20,54,92,.10); transform: translateY(-2px); }
    .home-card .card-arrow { float: right; color: %7$s; font-weight: 400; transition: transform .2s; }
    .home-card.open .card-arrow { transform: rotate(180deg); }
    .home-card .card-hint { font-size: .78rem; color: %7$s; margin-top: 10px; }
    .home-card.open .card-hint { display: none; }
    .home-modules { display: none; margin-top: 12px; border-top: 1px solid %3$s; padding-top: 10px; cursor: default; }
    .home-card.open .home-modules { display: block; }
    .module-group { margin-bottom: 8px; }
    .module-group-title { font-size: .7rem; text-transform: uppercase; letter-spacing: .06em; color: %4$s;
           margin-bottom: 4px; }
    .module-btn { border: 1px solid #cfe0f6; background: #f3f7fd; color: %2$s; border-radius: 999px;
           padding: 3px 11px; margin: 0 6px 6px 0; font-size: .82rem; font-weight: 600; cursor: pointer; }
    .module-btn:hover { background: %7$s; border-color: %7$s; color: #fff; }
    .member { display: inline-block; background: %5$s; border: 1px solid %3$s; border-radius: 999px;
            padding: 6px 14px; margin: 0 8px 8px 0; font-weight: 600; }
    @media (max-width: 767px) { .hero { padding: 24px 18px; } .hero h1 { font-size: 1.5rem; } }
  ", app_colors$page, app_colors$navy, app_colors$border, app_colors$ink_2,
     app_colors$surface, app_colors$ink, app_colors$series[1])))
}


# Home page: clicking a card opens its tab or shows its method buttons;
# a method button opens that tab (the same as choosing it in the menu).
app_nav_js <- function() {
  tags$script(HTML("
    (function () {
      function openTab(name) {
        var a = Array.prototype.find.call(document.querySelectorAll('.navbar a[data-value]'),
                                          function (x) { return x.getAttribute('data-value') === name; });
        if (!a) return;
        if (window.bootstrap && bootstrap.Tab) bootstrap.Tab.getOrCreateInstance(a).show(); else a.click();
        document.querySelectorAll('.navbar .dropdown-menu.show, .navbar .dropdown-toggle.show')
          .forEach(function (e) { e.classList.remove('show'); });
        window.scrollTo({ top: 0, behavior: 'smooth' });
      }
      if (window.Shiny && Shiny.addCustomMessageHandler) {
        Shiny.addCustomMessageHandler('open-tab', function (name) { openTab(name); });
      }
      document.addEventListener('click', function (e) {
        var btn = e.target.closest && e.target.closest('.module-btn[data-goto]');
        if (btn) { e.stopPropagation(); openTab(btn.getAttribute('data-goto')); return; }
        var card = e.target.closest && e.target.closest('.home-card.clickable');
        if (!card) return;
        if (card.classList.contains('expandable')) card.classList.toggle('open');
        else if (card.getAttribute('data-goto')) openTab(card.getAttribute('data-goto'));
      });
    })();
  "))
}

# Drag and drop: a file dropped anywhere on the settings (.well) of a page that has a
# file upload is given to that upload, exactly as if it had been chosen with
# "Browse...". Shiny itself already handles drops on the file box; those are
# left to Shiny. Files dropped elsewhere on the page are ignored instead of
# being opened by the browser.
app_dropzone_js <- function() {
  tags$script(HTML("
    (function () {
      // Where does a drop at this element go? -> {box: element to highlight, input: file input}
      function targetOf(el) {
        if (!el || !el.closest) return null;
        var card = el.closest('.empty-state[data-drop]');
        if (card) {
          var inp = card.classList.contains('empty-ap')
            ? document.getElementById('aggregate_data-file')
            : (card.closest('.tab-pane') || document).querySelector('input[type=file]');
          return inp ? { box: card, input: inp } : null;
        }
        var w = el.closest('.well');
        if (w && w.querySelector('input[type=file]')) return { box: w, input: w.querySelector('input[type=file]') };
        return null;
      }
      function clearActive() {
        document.querySelectorAll('.drop-active').forEach(function (b) { b.classList.remove('drop-active'); });
      }
      function hasFiles(e) {
        return e.dataTransfer && Array.prototype.indexOf.call(e.dataTransfer.types || [], 'Files') >= 0;
      }
      document.addEventListener('dragover', function (e) {
        if (!hasFiles(e)) return;
        e.preventDefault();
        clearActive();
        var t = targetOf(e.target);
        if (t) { t.box.classList.add('drop-active'); e.dataTransfer.dropEffect = 'copy'; }
        else { e.dataTransfer.dropEffect = 'none'; }
      });
      document.addEventListener('dragleave', function (e) {
        if (e.relatedTarget === null) clearActive();
      });
      document.addEventListener('drop', function (e) {
        if (!hasFiles(e)) return;
        e.preventDefault();
        clearActive();
        if (e.target.closest && e.target.closest('.input-group')) return;   // Shiny's own drop box
        var t = targetOf(e.target);
        if (!t || !e.dataTransfer.files.length) return;
        var input = t.input;
        var dt = new DataTransfer();
        var files = input.multiple ? e.dataTransfer.files : [e.dataTransfer.files[0]];
        Array.prototype.forEach.call(files, function (f) { dt.items.add(f); });
        input.files = dt.files;
        input.dispatchEvent(new Event('change', { bubbles: true }));
      });
      // Clicking the card opens the file chooser of its upload
      document.addEventListener('click', function (e) {
        var t = targetOf(e.target);
        if (t && t.box.classList.contains('empty-state')) t.input.click();
      });
    })();
  "))
}


# ---------------------------------------------------------------------
# 2) PLOT HELPERS (base R graphics)
# ---------------------------------------------------------------------

# Common settings: light axes, horizontal numbers, no box.
plot_setup <- function(mar = c(4, 4.6, 2.6, 1)) {
  par(mar = mar, las = 1, bty = "n", family = "sans",
      col.axis = app_colors$muted, col.lab = app_colors$ink_2, fg = "#94a3b866",
      cex.axis = 0.8, cex.lab = 0.85, mgp = c(2.8, 0.55, 0), tcl = -0.2,
      font.main = 2, cex.main = 0.95, col.main = app_colors$ink, font.lab = 1)
}

# TRUE on a phone or in a small window (the picture is less than 5.6 inches = 540 pixels wide).
plot_is_narrow <- function() par("din")[1] < 5.6

# Numbers of an axis: 12,500 / 25 M (millions) / 3 B (billions).
axis_numbers <- function(at) {
  top <- max(abs(at))
  if (top >= 1e13 || (top > 0 && top < 1e-4)) return(format(at, scientific = TRUE, digits = 3))
  unit <- if (top >= 1e10) 1e9 else if (top >= 1e7) 1e6 else 1
  paste0(format(at / unit, big.mark = ",", scientific = FALSE, trim = TRUE),
         if (unit == 1e9) " B" else if (unit == 1e6) " M")
}

# Title above the plot area; a title that does not fit is written smaller.
plot_title <- function(text, line = 1.6) {
  room <- grconvertX(1, "nfc", "user") - par("usr")[1]
  size <- par("cex.main") * min(1, 0.96 * room / strwidth(text, cex = par("cex.main"), font = 2))
  title(main = text, adj = 0, line = line, cex.main = size)
}

# Name of the horizontal axis, close to the axis so that it stays inside the picture.
plot_xlab <- function(text) title(xlab = text, line = 2.4)

# Name of the vertical axis, left of its numbers (long numbers need more room).
plot_ylab <- function(text, numbers) {
  line_height <- par("mai")[2] / par("mar")[2]                      # in inches
  wide <- max(strwidth(numbers, "inches", cex = par("cex.axis"))) / line_height
  title(ylab = text, line = min(par("mar")[2] - 1.1, max(par("mgp")[1], par("mgp")[2] + wide + 0.35)))
}

# Names or numbers below the horizontal axis: every one, or every 2nd, 3rd, ... if they would
# touch each other. Long names are cut; the ones at the two ends stay inside the picture.
bottom_axis <- function(at, labels, cex = par("cex.axis"), ticks = TRUE) {
  labels <- short_name(as.character(labels), 18)
  w <- strwidth(labels, cex = cex); edge <- grconvertX(0:1, "nfc", "user")
  x <- pmax(pmin(at, edge[2] - w / 2), edge[1] + w / 2)
  gap <- 0.8 * strwidth("m", cex = cex)
  for (step in seq_along(at)) {
    show <- seq(1, length(at), by = step)
    if (all(utils::head(x[show] + w[show] / 2, -1) + gap <= (x[show] - w[show] / 2)[-1])) break
  }
  if (ticks) axis(1, at = at, labels = FALSE, lwd = 0, lwd.ticks = 1)
  mtext(labels[show], side = 1, line = par("mgp")[2], at = x[show], cex = cex * par("cex"), col = par("col.axis"), las = 1)
}

# Empty plot with light horizontal grid lines.
plot_frame <- function(xlim, ylim, xlab = "", ylab = "", main = "", xaxt = "s") {
  plot(NA, xlim = xlim, ylim = ylim, xlab = "", ylab = "", axes = FALSE)
  plot_xlab(xlab)
  if (nzchar(main)) plot_title(main)
  y <- pretty(ylim); x <- pretty(xlim); x <- x[x >= par("usr")[1] & x <= par("usr")[2]]
  abline(h = y, col = app_colors$grid, lwd = 0.8)
  axis(2, at = y, lwd = 0, labels = axis_numbers(y))
  if (nzchar(ylab)) plot_ylab(ylab, axis_numbers(y))
  if (xaxt != "n") bottom_axis(x, axis_numbers(x))
  invisible(NULL)
}

# Legend in one row above the plot area. Entries that do not fit in one row get more
# rows, which go up into the top margin; a very long name is written smaller. If there are
# too many entries for the picture, the names are cut and the last entry is "+ 5 more".
# (stacked = TRUE: one entry per row, in the top-left corner)
plot_legend <- function(labels, cols, pch = NA, lty = 1, lwd = 2, stacked = FALSE) {
  u <- par("usr"); n <- length(labels)
  entries <- data.frame(label = labels, col = cols, pch = pch, lty = lty, lwd = lwd)
  first <- function(k) if (k == n) entries else rbind(entries[seq_len(k), ], list(paste("+", n - k, "more"), NA, NA, NA, NA))
  put <- function(e, rows, cex = 0.82, y = u[4], plot = TRUE) {
    k <- ceiling(nrow(e) / rows); column <- ceiling(seq_len(nrow(e)) / ceiling(nrow(e) / k))
    width <- tapply(strwidth(e$label, cex = cex), column, max) + strwidth("mm", cex = cex)
    legend(u[1], y, legend = e$label, col = e$col, pch = e$pch, lty = e$lty, lwd = e$lwd,
           ncol = k, cex = cex, text.width = as.vector(width),
           bty = if (stacked) "o" else "n", box.col = NA, bg = adjustcolor(app_colors$plot_bg, 0.92),
           text.col = app_colors$ink_2, x.intersp = 0.6, y.intersp = 1.1, seg.len = 1.6,
           xpd = TRUE, plot = plot)$rect
  }
  room <- grconvertX(1, "nfc", "user") - u[1]
  rows_of <- function(e) {
    rows <- if (stacked) nrow(e) else 1
    while (rows < nrow(e) && put(e, rows, plot = FALSE)$w > room) rows <- rows + 1
    rows
  }
  height <- function(e) put(e, rows_of(e), plot = FALSE)$h
  most <- grconvertY(1, "nfc", "user") - u[4] + 0.17 * (u[4] - u[3])      # the charts keep about this part free
  if (n > 6 && height(entries) > most) {
    entries$label <- short_name(entries$label, 14); k <- n
    while (k > 3 && height(first(k)) > most) k <- k - 1
    entries <- first(k)
  }
  rows <- rows_of(entries)
  cex <- 0.82 * min(1, room / put(entries, rows, plot = FALSE)$w)
  # on a wide screen there is room for the stacked legend inside the plot area
  up <- if (stacked && !plot_is_narrow()) 0 else put(entries, rows, cex, plot = FALSE)$h - put(entries, 1, cex, plot = FALSE)$h
  top <- min(u[4] + 0.02 * (u[4] - u[3]) + up, grconvertY(1, "nfc", "user"))
  put(entries, rows, cex, top)
  invisible(NULL)
}

# Text beside a vertical line at x: on its right side or, if there is no room, on its
# left side. The first of the labels that fits is written. Returns its place in inches.
text_beside <- function(x, y, labels, cex = 0.8, col = app_colors$ink_2) {
  gap <- 0.6 * strwidth("n", cex = cex)
  right <- grconvertX(1, "nfc", "user") - x - 2 * gap; left <- x - par("usr")[1] - 2 * gap
  fits <- strwidth(labels, cex = cex) <= max(right, left)
  label <- labels[if (any(fits)) which(fits)[1] else length(labels)]
  on_right <- strwidth(label, cex = cex) <= right || right >= left
  text(if (on_right) x + gap else x - gap, y, label, adj = c(if (on_right) 0 else 1, 0.3), cex = cex, col = col, xpd = TRUE)
  side <- grconvertX(x + (if (on_right) c(0, 1) else c(-1, 0)) * (gap + strwidth(label, cex = cex)), "user", "inches")
  invisible(c(side, grconvertY(y, "user", "inches") + c(-0.5, 1) * strheight(label, "inches", cex)))
}

# Text centred at x, moved sideways if it would leave the plot area.
text_inside <- function(x, y, label, cex = 0.8, ...) {
  u <- par("usr"); half <- strwidth(label, cex = cex, font = list(...)$font) / 2
  text(max(min(x, u[2] - half), u[1] + half), y, label, cex = cex, xpd = TRUE, ...)
}

# n colors for the parts of a chart: the series colors, then lighter and darker ones.
many_colors <- function(n) {
  mix <- function(with, share) {
    m <- (1 - share) * grDevices::col2rgb(app_colors$series) + share * as.vector(grDevices::col2rgb(with))
    grDevices::rgb(t(m), maxColorValue = 255)
  }
  rep_len(c(app_colors$series, mix("white", 0.55), mix("black", 0.45)), n)
}

# Long names typed by the user are cut in the charts (the tables show the whole name). The
# end stays, because names often differ there: "Production week number 16" -> "Production...er 16".
short_name <- function(x, max = 28) {
  end <- (max - 3) %/% 3; n <- nchar(x)
  ifelse(n > max, paste0(substr(x, 1, max - 3 - end), "...", substr(x, n - end + 1, n)), x)
}

# Horizontal bars, the first (best) one at the top in the strong color. In a narrow
# picture the names are above the bars, because the left margin would take all the width.
plot_ranking <- function(names, v, main, digits = 2) {
  n <- length(v); y <- n:1; at <- pretty(c(0, max(v))); narrow <- plot_is_narrow()
  bar <- if (narrow) c(-0.45, -0.1) else c(-0.35, 0.35)
  plot_setup(mar = if (narrow) c(3, 0.8, 2.6, 0.8) else c(3.5, 15, 2.6, 4))
  plot(NA, xlim = c(0, max(v) * if (narrow) 1.3 else 1.18), ylim = c(0.5, n + 0.5), axes = FALSE, xlab = "", ylab = "")
  plot_title(main, line = 1.2)
  abline(v = at, col = app_colors$grid)
  bottom_axis(at, axis_numbers(at))
  rect(0, y + bar[1], v, y + bar[2], col = c(app_colors$series[1], rep(app_colors$bar_dim, n - 1)), border = NA)
  if (narrow) text(0, y + 0.03, names, adj = c(0, 0), cex = 0.78, col = app_colors$ink_2)
  else axis(2, at = y, labels = names, lwd = 0, las = 1, cex.axis = 0.82)
  shown <- fmt_num(v, digits)                                       # 56,788,656,802 is written as 56.789 B if there is no room
  if (any(v + 1.1 * strwidth(shown, cex = 0.78) + strwidth("m") > grconvertX(1, "nfc", "user"))) shown <- axis_numbers(signif(v, 5))
  text(v, y + mean(bar), shown, pos = 4, cex = 0.78, col = app_colors$ink_2, xpd = TRUE)
}


# ---------------------------------------------------------------------
# 3) SUMMARY TILES
# ---------------------------------------------------------------------
# --len: number of characters, so that a long number is written smaller (see app_layout.R).
kpi_tile <- function(label, value, sub = NULL) {
  div(class = "kpi", style = paste0("--len:", max(nchar(value), 1)),
      div(class = "kpi-label", label),
      div(class = if (grepl("[A-Za-z]", value)) "kpi-value kpi-text" else "kpi-value", value),
      if (!is.null(sub)) div(class = "kpi-sub", sub))
}

# Formulas of the method; the page head shows them. Each element of `lines` is one line;
# \( ... \) inside a line is typeset by MathJax.
formula_box <- function(lines) {
  withMathJax(div(class = "formula-box", lapply(lines, function(l) div(HTML(l)))))
}

# Card shown before any data has been uploaded. It is also an upload area:
# a file dropped on it (or chosen after clicking it) goes to the file upload
# of the same tab, or - with aggregate = TRUE - to the 'Data and Costs' tab.
empty_state <- function(title, text, aggregate = FALSE) {
  div(class = paste("empty-state", if (aggregate) "empty-ap"), `data-drop` = "1",
      div(class = "empty-icon", icon("file-arrow-up")),
      div(class = "empty-title", title), div(text))
}

# "1 unit", "12 units", and the same for other words
count_text <- function(n, word) { v <- num_text(n); paste0(v, " ", word, if (v != "1") "s") }
units_text <- function(n) count_text(n, "unit")

fmt_num <- function(x, digits = 2) {
  if (length(x) == 0) return("-")
  out <- vapply(x, function(v) {
    if (is.na(v)) "-" else if (digits > 8) format(signif(v, 4))              # 1.2e-12: too long as a decimal number
    else format(round(v, digits), big.mark = ",", scientific = FALSE, trim = TRUE)
  }, character(1))
  unname(out)
}

# Rounded to `digits` decimals, but a small number keeps three digits: 0.00512, not 0.01.
# Numbers that are only round-off (compared with the largest one in x) become 0.
round_small <- function(x, digits = 2) {
  size <- max(0, abs(x[is.finite(x)]))
  small <- is.finite(x) & abs(x) < 10^(1 - digits) & abs(x) > 1e-12 * size
  ifelse(small, signif(x, 3), round(x, digits))
}

# The same as text, for the results of the layout, location and inventory tabs.
num_text <- function(x, digits = 2) {
  if (length(x) == 0) return("-")
  unname(vapply(round_small(x, digits), function(v) {
    if (is.na(v)) "-" else if (v != 0 && abs(v) < 1e-4) format(v, scientific = TRUE)
    else format(v, big.mark = ",", scientific = FALSE, trim = TRUE)
  }, character(1)))
}


# ---------------------------------------------------------------------
# 4) HOME PAGE
# ---------------------------------------------------------------------
# The modules shown on the Home page. To add a module, add one entry here:
#   key:     short id (used to pair a tile with its branch panel)
#   goto:    tab to open when the tile is clicked (a module without methods), or
#   modules: named list of groups -> c(button label = tab name); clicking the
#            tile opens a panel below the tiles with these buttons.
home_modules <- function() list(
  list(key = "forecasting", glyph = "<svg viewBox=\"0 0 32 32\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2.4\" stroke-linecap=\"round\" stroke-linejoin=\"round\"><path d=\"M4 22l4.5-5 4 3 5.5-8\"/><path d=\"M18 12l3.5-2.5 3 1.5 3.5-4\" stroke-dasharray=\"0.1 4.2\" stroke-width=\"3\"/><circle cx=\"18\" cy=\"12\" r=\"2.2\" fill=\"currentColor\"/><path d=\"M4 27h24\" opacity=\".55\"/></svg>", title = "Forecasting",
       items = list("Moving average, weighted moving average, exponential smoothing",
                    "Seasonal factors and seasonal decomposition",
                    "Holt's and Winters' methods",
                    "Box-Jenkins: AR, MA, ARMA, ARIMA"),
       modules = list(
         "Stationary series" = c("Moving Average" = "Moving Average",
                                 "Weighted MA" = "Weighted Moving Average",
                                 "Exponential Smoothing" = "Simple Exponential Smoothing",
                                 "Seasonal Factors" = "Seasonal Factors (Quick and Dirty)"),
         "Trend series" = c("Holt's Method" = "Holt's Method"),
         "Seasonal series" = c("Seasonal Decomposition" = "Seasonal Decomposition",
                               "Winters' Method" = "Winters' Method"),
         "Box-Jenkins" = c("AR" = "AR", "MA" = "MA", "ARMA" = "ARMA", "ARIMA" = "ARIMA"),
         "Comparison" = c("Compare Methods" = "Compare Methods")),
       icon_name = "chart-line", theme = "theme-forecast"),
  list(key = "aggregate", glyph = "<svg viewBox=\"0 0 32 32\" fill=\"none\" stroke=\"currentColor\" stroke-linecap=\"round\"><path d=\"M7 26v-9M13 26V11M19 26v-8M25 26V8\" stroke-width=\"3.6\"/><path d=\"M4 14.5h24\" stroke-width=\"1.8\" stroke-dasharray=\"2.5 2.5\" opacity=\".85\"/></svg>", title = "Aggregate Planning",
       items = list("Chase, level and mixed plans",
                    "Linear programming and the transportation method",
                    "Disaggregation with the square-root rule"),
       modules = list(
         "Start here" = c("Data and Costs" = "Data and Costs"),
         "Heuristic plans" = c("Chase Plan" = "Zero-Inventory (Chase) Plan",
                               "Level Plan" = "Constant-Workforce (Level) Plan",
                               "Mixed Plan" = "Mixed Plan"),
         "Optimization" = c("Linear Programming" = "Linear Programming",
                            "Transportation" = "Transportation Method"),
         "Disaggregation" = c("Square-Root Rule" = "Disaggregation (Square-Root Rule)"),
         "Comparison" = c("Compare Plans" = "Compare Plans")),
       icon_name = "industry", theme = "theme-plan"),
  list(key = "layout", glyph = "<svg viewBox=\"0 0 32 32\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2.4\" stroke-linecap=\"round\" stroke-linejoin=\"round\"><rect x=\"5\" y=\"5\" width=\"22\" height=\"22\" rx=\"2\"/><path d=\"M15 5v10M5 15h10M15 20v7M20 15h7\"/><circle cx=\"21\" cy=\"21\" r=\"1.4\" fill=\"currentColor\"/></svg>", title = "Facility Layout",
       items = list("From-to chart with the materials handling cost",
                    "Machines to locations with the Hungarian method",
                    "Pairwise exchange of departments (CRAFT idea)"),
       modules = list(
         "Methods" = c("From-To Chart" = "From-To Chart",
                       "Assignment Model" = "Assignment Model",
                       "Pairwise Exchange" = "Pairwise Exchange (CRAFT)")),
       icon_name = "table-cells-large", theme = "theme-layout"),
  list(key = "location", glyph = "<svg viewBox=\"0 0 32 32\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2.4\" stroke-linecap=\"round\" stroke-linejoin=\"round\"><path d=\"M16 27s8-7.4 8-13.6A8 8 0 0 0 8 13.4C8 19.6 16 27 16 27z\"/><circle cx=\"16\" cy=\"13.2\" r=\"2.8\" fill=\"currentColor\"/></svg>", title = "Facility Location",
       items = list("Weighted factor rating and break-even analysis",
                    "Load-distance score and centre of gravity",
                    "One new facility: rectilinear and Euclidean distance"),
       modules = list(
         "Compare candidate sites" = c("Factor Rating and Break-Even" = "Factor Rating and Break-Even",
                                       "Load-Distance" = "Load-Distance and Centre of Gravity"),
         "Find the best point" = c("Single New Facility" = "Single New Facility")),
       icon_name = "location-dot", theme = "theme-location"),
  list(key = "inventory", glyph = "<svg viewBox=\"0 0 32 32\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2.4\" stroke-linecap=\"round\" stroke-linejoin=\"round\"><path d=\"M5 5v22h22\"/><path d=\"M8.5 9l6 13V9l6 13V9l5 10.5\"/><path d=\"M8.5 18h17\" stroke-width=\"1.8\" stroke-dasharray=\"2 2.6\" opacity=\".8\"/></svg>", title = "Inventory Planning",
       items = list("ABC analysis of an item list",
                    "How much and when to order: EOQ, production lot size, quantity discount",
                    "Single period model (newsvendor)"),
       modules = list(
         "Item classes" = c("ABC Analysis" = "ABC Analysis"),
         "Known demand" = c("EOQ and Reorder Point" = "EOQ and Reorder Point",
                            "Production Lot Size" = "Production Lot Size (EPQ)",
                            "Quantity Discount" = "Quantity Discount"),
         "Uncertain demand" = c("Newsvendor" = "Single Period (Newsvendor)")),
       icon_name = "boxes-stacked", theme = "theme-inventory")
)

# Small tile of one module. A tile with methods opens / closes its branch panel;
# a tile without methods opens its tab directly.
home_tile <- function(m) {
  has_methods <- !is.null(m$modules)
  hint <- if (has_methods) "Click to see the methods" else "Click to open"
  div(class = paste("home-card module-tile clickable", m$theme, if (has_methods) "expandable"),
      `data-goto` = m$goto, `data-key` = m$key, tabindex = "0", role = "button",
      title = paste(c(unlist(m$items), hint), collapse = "\n"),
      div(class = "app-icon", if (!is.null(m$glyph)) HTML(m$glyph) else icon(m$icon_name)),
      h3(m$title),
      span(class = "visually-hidden", paste(c(unlist(m$items), hint), collapse = ". ")))
}

# Panel that branches out below the tiles when a module tile is opened.
module_branch <- function(m) {
  if (is.null(m$modules)) return(NULL)
  div(class = paste("module-branch", m$theme), `data-key` = m$key,
      div(class = "branch-head",
          h3(m$title),
          tags$ul(class = "branch-items", lapply(m$items, tags$li))),
      div(class = "home-modules",
          lapply(names(m$modules), function(g) div(class = "module-group",
            div(class = "module-group-title", g),
            div(class = "module-group-buttons",
                lapply(names(m$modules[[g]]), function(lbl)
                  tags$button(type = "button", class = "module-btn", `data-goto` = m$modules[[g]][[lbl]], lbl)))))))
}

home_ui <- function() {
  mods <- home_modules()
  fluidPage(
    div(class = "hero",
        h1("Production Planning"),
        p("Group 15 \u2014 tools for forecasting, aggregate planning, facility layout and location, and inventory planning, following Nahmias' Production and Operations Analysis."),
        div(class = "hero-chips",
            span(class = "hero-chip", icon("chart-line"), " 11 forecasting methods"),
            span(class = "hero-chip", icon("industry"), " 6 planning methods"),
            span(class = "hero-chip", icon("location-dot"), " 6 layout and location tools"),
            span(class = "hero-chip", icon("boxes-stacked"), " 5 inventory tools"),
            span(class = "hero-chip", icon("file-excel"), " Excel in & out"),
            span(class = "hero-chip", icon("flask"), " Hold-out testing"))),
    div(class = "module-hub",
        div(class = "module-grid", lapply(mods, home_tile)),
        lapply(mods, module_branch))
  )
}



# ---------------------------------------------------------------------
# 5) HOW TO USE AND GROUP MEMBERS
# ---------------------------------------------------------------------
how_to_ui <- function() {
  steps <- c("Choose a method from the menu (or click a module on the Home page).",
             "Have many files? Load them all (or a whole folder) once in 'Data Library', then pick a dataset in any tab.",
             "Upload an Excel (.xlsx) or .csv file and pick the data column.",
             "Enter the parameters or let the app search for the best values.",
             "Aggregate Planning: enter the data once in 'Data and Costs'; every plan uses it.",
             "Facility Layout and Facility Location: type in the tables or paste a block copied from Excel.",
             "Inventory Planning: upload an item list in any tab (all inventory tabs use it) or type the values of one item.")
  fluidPage(div(class = "info-page",
    div(class = "info-head", h2(class = "info-title", "How to use")),
    tags$ol(class = "steps", lapply(steps, tags$li))))
}

members_ui <- function() {
  members <- c("Ahmet Ali Askar", "Eren Yal\u00e7\u0131nkaya", "Bulut Sakall\u0131o\u011flu", "Bilal \u0130skender")
  initials <- vapply(strsplit(members, " "), function(w) paste0(substr(w[1], 1, 1), substr(w[length(w)], 1, 1)), "")
  fluidPage(div(class = "info-page",
    div(class = "info-head", h2(class = "info-title", "Group members")),
    div(class = "member-grid",
        lapply(seq_along(members), function(i)
          div(class = paste0("member-card m", i),
              div(class = "avatar", `aria-hidden` = "true", initials[i]),
              div(class = "member-name", members[i]))))))
}
