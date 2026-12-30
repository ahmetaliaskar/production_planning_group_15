# =====================================================================
# Topic: Facility location - load-distance score and centre of gravity
# Nahmias, Chapter 10 (gravity problem)
#
#   (a_i, b_i)  existing point i,   w_i  its load
#   Load-distance score of a site (x, y):  LD = sum of  w_i x d_i
#     rectilinear:  d_i = |x - a_i| + |y - b_i|
#     Euclidean:    d_i = sqrt( (x - a_i)^2 + (y - b_i)^2 )
#   Centre of gravity:  x = sum(w_i a_i) / sum(w_i),  y = sum(w_i b_i) / sum(w_i)
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS (also used by the Single New Facility tab)
# ---------------------------------------------------------------------
point_distance <- function(x, y, a, b, metric) {
  if (metric == "rectilinear") abs(x - a) + abs(y - b) else sqrt((x - a)^2 + (y - b)^2)
}
load_distance <- function(x, y, p, metric) sum(p$w * point_distance(x, y, p$a, p$b, metric))
centre_of_gravity <- function(p) c(x = sum(p$w * p$a), y = sum(p$w * p$b)) / sum(p$w)

# Reads the table of existing points.
read_points <- function(m) {
  m <- drop_empty_rows(m)
  validate(need(nrow(m) >= 1, "Enter the existing points with their loads."))
  nm <- check_row_names(m[, "Point"], "point")
  xy <- grid_numbers(m[, c("x", "y"), drop = FALSE], "Existing points", nm, min = -Inf)
  w <- grid_numbers(m[, "Load", drop = FALSE], "Existing points", nm)[, 1]
  validate(need(sum(w) > 0, "At least one load must be larger than 0."))
  data.frame(name = nm, a = xy[, 1], b = xy[, 2], w = w)
}

points_example <- function() as_grid(data.frame(
  Point = c("Business", "Education", "Engineering", "Humanities", "Law", "Science"),
  x = c(5, 8, 0, 6, 14, 10), y = c(13, 18, 0, 3, 20, 12), Load = c(31, 28, 19, 53, 32, 41)))
candidates_example <- function() as_grid(data.frame(Site = c("Site 1", "Site 2", "Site 3"), x = c(6, 9, 12), y = c(12, 10, 16)))

points_grid_ui <- function(ns) grid_input_ui(ns("points"), "Existing points and their loads", hint = "You can paste a block copied from Excel.")

# Existing points on a map; the size of a circle shows the load. The names are written
# after everything else is drawn (point_names), so that they can avoid the other marks.
point_size <- function(p) 1.2 + 2.6 * sqrt(p$w / max(p$w))
draw_points <- function(p, extra_x = NULL, extra_y = NULL) {
  map_frame(c(p$a, extra_x), c(p$b, extra_y), top = 0.18)
  points(p$a, p$b, pch = 21, cex = point_size(p), bg = adjustcolor(app_colors$series[1], 0.35), col = app_colors$series[1])
}
# extra: matrix with the x and y of the other marks, names: their names ("" = none).
point_names <- function(p, extra, names) {
  n <- nrow(p); k <- nrow(extra)
  point_labels(c(extra[, 1], p$a), c(extra[, 2], p$b), c(short_name(names), short_name(p$name)), size = c(rep(2, k), point_size(p)),
               cex = rep(c(0.8, 0.75), c(k, n)), font = rep(2:1, c(k, n)), col = rep(c(app_colors$series[3], app_colors$ink_2), c(k, n)))
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
load_distance_ui <- function(id) {
  ns <- NS(id)
  tool_page(cols = c(1, 1),
    formula = c("\\(LD = \\sum_i w_i\\, d_i\\)",
                    "Centre of gravity: \\(x^* = \\dfrac{\\sum w_i a_i}{\\sum w_i}, \\; y^* = \\dfrac{\\sum w_i b_i}{\\sum w_i}\\)"),
    settings = list(
      set_card("Existing points",
      div(class = "data-actions", example_button(ns), clear_button(ns)),
      points_grid_ui(ns)),
      set_card("Candidate sites",
      grid_input_ui(ns("sites"), "Name and coordinates of each site"),
      radioButtons(ns("metric"), "Distance", c("Rectilinear" = "rectilinear", "Euclidean" = "euclidean"), inline = TRUE))
    ),
      stage(top = uiOutput(ns("summary")), kpis = uiOutput(ns("kpis")), plot = plotOutput(ns("plot"), height = "380px")),
      table_head("Load-distance score of the candidate sites", excel_button(ns("download"))),
      uiOutput(ns("score_table")),
      h4("Load x distance for each point"),
      uiOutput(ns("detail_table"))
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
load_distance_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    pts <- grid_input_server("points", points_example())
    sites <- grid_input_server("sites", candidates_example())
    observeEvent(input$example, { pts$set(points_example()); sites$set(candidates_example()) })
    observeEvent(input$clear, {
      pts$set(resize_grid(matrix("", 0, 0), 5, colnames(points_example())))
      sites$set(resize_grid(matrix("", 0, 0), 3, colnames(candidates_example())))
    })

    result <- reactive({
      p <- read_points(pts$values())
      m <- drop_empty_rows(sites$values())
      validate(need(nrow(m) >= 1, "Enter at least one candidate site."))
      nm <- check_row_names(m[, "Site"], "site")
      s <- grid_numbers(m[, c("x", "y"), drop = FALSE], "Candidate sites", nm, min = -Inf)
      dist <- vapply(seq_along(nm), function(j) point_distance(s[j, 1], s[j, 2], p$a, p$b, input$metric), numeric(nrow(p)))
      dist <- matrix(dist, nrow(p))
      list(p = p, sites = nm, s = s, dist = dist, ld = colSums(dist * p$w), cog = centre_of_gravity(p), metric = input$metric)
    })

    output$summary <- render_summary(result, function(r) {
      best <- r$sites[is_lowest(r$ld)]
      paste0(paste(best, collapse = " or "), " has the lowest load-distance score, ", num_text(min(r$ld)), " (", r$metric,
             " distance); the centre of gravity is at (", fmt_num(r$cog[1], 3), ", ", fmt_num(r$cog[2], 3), ").")
    })
    output$kpis <- renderUI({
      r <- quiet(result)
      div(class = "kpi-row",
          kpi_tile("Best site", paste(r$sites[is_lowest(r$ld)], collapse = " or ")), kpi_tile("Lowest score", num_text(min(r$ld))),
          kpi_tile("Centre of gravity x", fmt_num(r$cog[1], 3)), kpi_tile("Centre of gravity y", fmt_num(r$cog[2], 3)))
    })
    output$plot <- renderPlot(on_stage({
      r <- quiet(result); best <- is_lowest(r$ld)
      draw_points(r$p, r$s[, 1], r$s[, 2])
      points(r$s, pch = 22, cex = 1.7, bg = ifelse(best, app_colors$series[3], "#ffffff"), col = app_colors$series[3], lwd = 1.6)
      points(r$cog[1], r$cog[2], pch = 4, cex = 1.7, lwd = 3, col = app_colors$series[2])
      point_names(r$p, rbind(r$s, r$cog), c(r$sites, ""))
      plot_legend(c("Existing point (size = load)", "Candidate (filled = best)", "Centre of gravity"),
                  app_colors$series[c(1, 3, 2)], pch = c(16, 15, 4), lty = NA)
    }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)

    score_table <- function(r) {
      o <- order(r$ld)
      data.frame(Rank = rank_lowest(r$ld)[o], Site = r$sites[o], x = r$s[o, 1], y = r$s[o, 2],
                 "Load-distance score" = r$ld[o], check.names = FALSE)
    }
    detail_table <- function(r) {
      out <- data.frame(Point = c(r$p$name, "Total"), Load = c(r$p$w, sum(r$p$w)))
      for (j in seq_along(r$sites)) {
        out[[paste("Distance to", r$sites[j])]] <- c(r$dist[, j], NA)
        out[[paste("Load x distance,", r$sites[j])]] <- c(r$dist[, j] * r$p$w, r$ld[j])
      }
      out
    }
    output$score_table <- renderUI({ t <- score_table(quiet(result)); result_table(t, marks = mark_rows(t, t$Rank == 1)) })
    output$detail_table <- renderUI({ t <- detail_table(quiet(result)); result_table(t, marks = mark_rows(t, nrow(t), "total")) })
    output$download <- download_excel("load_distance", function() {
      r <- result()
      list(Scores = score_table(r), Details = detail_table(r),
           `Centre of gravity` = data.frame(x = r$cog[1], y = r$cog[2]))
    })
  })
}
