# =====================================================================
# Topic: Facility location - weighted factor rating and break-even
#
#   Weighted factor rating:  score of a site = sum over factors of
#                            (weight x score of the site for that factor)
#     The weights must add up to 1 (or 100). If they do not, they are divided
#     by their sum and a note is shown.
#
#   Break-even:  total cost of a site  TC = F + v x V
#     F = fixed cost, v = variable cost per unit, V = volume
#     Two sites cost the same at the crossover volume  V = (F2 - F1) / (v1 - v2)
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------
factor_rating <- function(weights, scores) {
  w <- weights / sum(weights)
  weighted <- scores * w
  total <- colSums(weighted)
  list(w = w, weighted = weighted, total = total, rank = rank_lowest(-total))
}

# Crossover volume of every pair of sites (NA = the lines do not cross at V > 0).
break_even_crossovers <- function(F, v) {
  p <- t(utils::combn(length(F), 2))
  V <- (F[p[, 2]] - F[p[, 1]]) / (v[p[, 1]] - v[p[, 2]])
  V[!is.finite(V) | V <= 0] <- NA
  list(pairs = p, volume = V, cost = F[p[, 1]] + v[p[, 1]] * V)
}

# Cheapest site for every range of volumes: data frame site, from, to.
break_even_ranges <- function(F, v) {
  cuts <- if (length(F) > 1) break_even_crossovers(F, v)$volume else numeric(0)
  cuts <- sort(unique(c(0, cuts[!is.na(cuts)])))
  ends <- c(cuts[-1], Inf)
  middle <- ifelse(is.finite(ends), (cuts + ends) / 2, cuts + 1)
  sites <- lapply(middle, function(V) which(is_lowest(F + v * V)))           # more than one: equal cost lines
  keep <- c(TRUE, !mapply(identical, sites[-1], sites[-length(sites)]))
  from <- cuts[keep]
  data.frame(site = vapply(sites[keep], `[`, integer(1), 1), from = from, to = c(from[-1], Inf), sites = I(sites[keep]))
}

factor_example <- function() {
  sites <- c("Ankara", "Izmir", "Bursa")
  list(sites = sites,
       scores = as_grid(data.frame(Factor = c("Labor availability", "Transportation", "Proximity to customers", "Taxes and incentives", "Quality of life"),
                                   Weight = c(0.30, 0.25, 0.20, 0.15, 0.10),
                                   Ankara = c(85, 70, 80, 75, 80), Izmir = c(75, 90, 70, 65, 90), Bursa = c(80, 85, 90, 60, 70))),
       costs = as_grid(data.frame(Site = sites, "Fixed cost" = c(30000, 60000, 110000), "Variable cost" = c(75, 45, 25), check.names = FALSE)),
       volume = 2000)
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
factor_break_even_ui <- function(id) {
  ns <- NS(id); ex <- factor_example()
  tabsetPanel(type = "pills",
    tabPanel("Weighted factor rating", tool_page(cols = c(1, 2),
      formula = "Score of a site \\(= \\sum_k w_k\\, s_k\\), \\(\\quad \\sum_k w_k = 1\\)",
      settings = list(
        set_card("Candidate sites", class = "set-stack",
        div(class = "data-actions", example_button(ns), clear_button(ns)),
        textInput(ns("site_names"), "Names (comma separated)", paste(ex$sites, collapse = ", "), updateOn = "blur")),
        set_card("Factors and scores",
        grid_input_ui(ns("scores"), "Factors, weights and the score of each site",
                      hint = "The weights add up to 1 (or 100). Use the same scale for all scores, e.g. 0 - 100."))
      ),
        stage(top = tagList(uiOutput(ns("rating_summary")), uiOutput(ns("rating_note")))),
        h4("Ranking of the sites"), uiOutput(ns("rank_table")),
        table_head("Weighted scores (weight x score)", excel_button(ns("rating_download"))),
        uiOutput(ns("rating_table"))
      )),
    tabPanel("Break-even analysis", tool_page(cols = c(2, 1),
      formula = c("\\(TC_i = F_i + v_i\\, V\\)", "Crossover: \\(V = \\dfrac{F_2 - F_1}{v_1 - v_2}\\)"),
      settings = list(
        set_card("Costs",
        actionLink(ns("example_costs"), "Load example data", class = "template-link"),
        grid_input_ui(ns("costs"), "Fixed and variable cost of each site")),
        set_card("Volume",
        numericInput(ns("volume"), "Volume V (units)", ex$volume, min = 0))
      ),
        stage(top = uiOutput(ns("be_summary")), plot = plotOutput(ns("be_plot"), height = "360px")),
        h4("Total cost at the given volume"), uiOutput(ns("volume_table")),
        table_head("Cheapest site for each range of volumes", excel_button(ns("be_download"))),
        uiOutput(ns("range_table")),
        h4("Crossover volumes"), uiOutput(ns("cross_table"))
      ))
  )
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
factor_break_even_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ex <- factor_example()
    scores <- grid_input_server("scores", ex$scores)
    costs <- grid_input_server("costs", ex$costs)

    # ---- weighted factor rating ----
    sites <- reactive({
      s <- parse_names(input$site_names, "sites")
      validate(need(!any(s %in% c("Factor", "Weight")), "'Factor' and 'Weight' cannot be site names."))
      s
    })
    observeEvent(sites(), {
      cols <- c("Factor", "Weight", sites())
      if (!identical(colnames(scores$values()), cols)) scores$set(resize_grid(scores$values(), nrow(scores$values()), cols))
    })
    observeEvent(input$example, {
      scores$set(ex$scores); updateTextInput(session, "site_names", value = paste(ex$sites, collapse = ", "))
    })
    observeEvent(input$clear, scores$set(resize_grid(matrix("", 0, 0), 5, c("Factor", "Weight", sites()))))

    rating <- reactive({
      s <- sites(); m <- drop_empty_rows(scores$values())
      req(identical(colnames(m), c("Factor", "Weight", s)))
      validate(need(nrow(m) >= 1, "Enter the factors, their weights and the scores."))
      f <- check_row_names(m[, "Factor"], "factor")
      x <- grid_numbers(m[, -1, drop = FALSE], "Scores", f)
      validate(need(sum(x[, 1]) > 0, "At least one weight must be larger than 0."))
      total_w <- sum(x[, 1])
      c(list(factors = f, sites = s, weights = x[, 1], scores = x[, -1, drop = FALSE],
             note = if (min(abs(total_w - c(1, 100))) > 1e-6)
               paste0("The weights add up to ", num_text(total_w, 4), ", not 1 (or 100). They were divided by their sum.")),
        factor_rating(x[, 1], x[, -1, drop = FALSE]))
    })
    output$rating_summary <- render_summary(rating, function(r) {
      best <- r$sites[r$rank == 1]
      paste0(if (length(best) > 1) paste("Sites", paste(best, collapse = " and "), "are tied for the best score, ") else
        paste("Choose", best, "- it has the highest weighted score, "), num_text(max(r$total)), ".")
    })
    output$rating_note <- renderUI(note_box(quiet(rating)$note))
    rating_table <- function(r) {
      out <- data.frame(Factor = c(r$factors, "Total"), Weight = c(r$w, 1))
      for (j in seq_along(r$sites)) out[[r$sites[j]]] <- c(r$weighted[, j], r$total[j])
      out
    }
    rank_table <- function(r) {
      o <- order(r$rank)
      data.frame(Rank = r$rank[o], Site = r$sites[o], "Weighted score" = unname(r$total[o]), check.names = FALSE)
    }
    output$rating_table <- renderUI({
      t <- rating_table(quiet(rating)); result_table(t, 4, marks = mark_rows(t, nrow(t), "total"))
    })
    output$rank_table <- renderUI({
      t <- rank_table(quiet(rating)); result_table(t, 4, marks = mark_rows(t, t$Rank == 1))
    })
    output$rating_download <- download_excel("weighted_factor_rating", function() {
      r <- rating()
      list(Ranking = rank_table(r), `Weighted scores` = rating_table(r),
           Scores = data.frame(Factor = r$factors, Weight = r$weights, r$scores, check.names = FALSE))
    })

    # ---- break-even ----
    observeEvent(input$example_costs, { costs$set(ex$costs); updateNumericInput(session, "volume", value = ex$volume) })
    be <- reactive({
      m <- drop_empty_rows(costs$values())
      validate(need(nrow(m) >= 2, "Enter the costs of at least 2 sites."))
      s <- check_row_names(m[, "Site"], "site")
      x <- grid_numbers(m[, -1, drop = FALSE], "Costs", s)
      V <- check_number(input$volume, "The volume V", zero_ok = TRUE)
      list(sites = s, F = x[, 1], v = x[, 2], V = V, cost = x[, 1] + x[, 2] * V,
           cross = break_even_crossovers(x[, 1], x[, 2]), ranges = break_even_ranges(x[, 1], x[, 2]))
    })
    output$be_summary <- render_summary(be, function(r) {
      best <- r$sites[is_lowest(r$cost)]
      paste0("For a volume of ", units_text(r$V), " the cheapest site is ", paste(best, collapse = " or "),
             ", with a total cost of ", num_text(min(r$cost)), ".")
    })
    volume_table <- function(r) {
      o <- order(r$cost)
      data.frame(Site = r$sites, "Fixed cost" = r$F, "Variable cost" = r$v * r$V, "Total cost" = r$cost, check.names = FALSE)[o, ]
    }
    range_table <- function(r) data.frame("Volume from" = r$ranges$from, "Volume to" = ifelse(is.finite(r$ranges$to), num_text(r$ranges$to), "and above"),
                                          "Cheapest site" = vapply(r$ranges$sites, function(k) paste(r$sites[k], collapse = " or "), ""), check.names = FALSE)
    cross_table <- function(r) data.frame("Site 1" = r$sites[r$cross$pairs[, 1]], "Site 2" = r$sites[r$cross$pairs[, 2]],
                                          "Crossover volume" = r$cross$volume, "Total cost there" = r$cross$cost, check.names = FALSE)
    output$volume_table <- renderUI({
      r <- quiet(be); t <- volume_table(r); result_table(t, marks = mark_rows(t, is_lowest(t[["Total cost"]])))
    })
    output$range_table <- renderUI(result_table(range_table(quiet(be))))
    output$cross_table <- renderUI({
      r <- quiet(be)
      tagList(result_table(cross_table(r)), if (anyNA(r$cross$volume)) helpText("- = the two cost lines do not cross at a positive volume."))
    })
    output$be_plot <- renderPlot(on_stage({
      r <- quiet(be); n <- length(r$sites)
      cols <- many_colors(n)
      xmax <- 1.25 * max(r$V, r$cross$volume, 1, na.rm = TRUE)
      top <- max(r$F + r$v * xmax)
      plot_setup(mar = c(4, 6, 2.6, 1))
      plot_frame(c(0, xmax), c(0, top * 1.15), xlab = "Volume V (units)")
      title(ylab = "Total cost", line = 4.6)
      for (i in seq_len(n)) lines(c(0, xmax), r$F[i] + r$v[i] * c(0, xmax), col = cols[i], lwd = 2.2)
      abline(v = r$V, col = app_colors$ink_2, lty = 3)
      place <- text_beside(r$V, 0.03 * top, paste("V =", num_text(r$V)))
      points(r$cross$volume, r$cross$cost, pch = 21, bg = "#ffffff", col = app_colors$ink, cex = 1.2, lwd = 1.5)
      shown <- which(!is.na(r$cross$volume) & !duplicated(signif(cbind(r$cross$volume, r$cross$cost), 9)))
      shown <- shown[order(!r$cross$volume[shown] %in% r$ranges$from)]                                          # break-even points first
      if (length(shown)) point_labels(r$cross$volume[shown], r$cross$cost[shown], num_text(r$cross$volume[shown], 0), size = 1.2, below = TRUE, taken = place)
      best <- which.min(r$cost); points(r$V, r$cost[best], pch = 21, bg = cols[best], col = app_colors$ink, cex = 1.6)
      plot_legend(short_name(r$sites), cols)
    }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)
    output$be_download <- download_excel("break_even", function() {
      r <- be()
      list(`At the volume` = volume_table(r), `Cheapest site` = range_table(r), Crossovers = cross_table(r))
    })
  })
}
