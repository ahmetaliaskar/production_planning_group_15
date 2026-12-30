# =====================================================================
# Topic: Zero-inventory (chase) plan                    (heuristic plan)
# Nahmias, Chapter 3
#
# The workforce follows demand so that no inventory is carried:
#   W_t = (D'_t - I_{t-1}) / (K n_t)   (workers needed in period t; 0 if the
#                                       inventory already covers the demand)
#   H_t = max(W_t - W_{t-1}, 0),  F_t = max(W_{t-1} - W_t, 0)
# Without rounding I_t = 0, unless the starting inventory is larger than the
# first demand. Whole workers: W_t is rounded up; the extra units produced are
# carried as inventory and reduce the need of the next period.
# =====================================================================


# ---------------------------------------------------------------------
# 1) HELPER FUNCTIONS
# ---------------------------------------------------------------------
chase_plan_workers <- function(ap, round_up = FALSE) {
  per_worker <- ap$K * ap$days
  W <- numeric(length(ap$Dnet)); inv <- 0
  for (t in seq_along(W)) {
    W[t] <- max(0, ap$Dnet[t] - inv) / per_worker[t]
    if (round_up) W[t] <- whole_workers(W[t], per_worker[t])
    inv <- inv + per_worker[t] * W[t] - ap$Dnet[t]
  }
  W
}


# ---------------------------------------------------------------------
# 2) SCREEN (UI)
# ---------------------------------------------------------------------
chase_plan_ui <- function(id) {
  ns <- NS(id)
  ap_page(ns, c("\\(W_t = \\dfrac{D'_t - I_{t-1}}{K\\, n_t}\\)", "Hire and fire every period; production = net demand."),
          example = "chase")
}


# ---------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# ---------------------------------------------------------------------
chase_plan_server <- function(id, ap) {
  moduleServer(id, function(input, output, session) {
    ap_example_observe(input, session, "chase")
    result <- reactive({
      a <- ap_require(ap)
      r <- ap_with_rounding(ap_build_plan(a, chase_plan_workers(a)),
                            function() ap_build_plan(a, chase_plan_workers(a, round_up = TRUE)))
      r$title <- "Zero-inventory (chase) plan"
      r
    })
    render_ap_results(output, ap, result)
    result      # returned so that the Disaggregation tab can use this plan
  })
}
