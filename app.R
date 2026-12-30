library(shiny)

# allow larger uploads (a whole folder of Excel files)
options(shiny.maxRequestSize = 50 * 1024^2)

ui <- navbarPage("Group 15 - Production Planning",
                 theme = app_theme(),
                 collapsible = TRUE,                # phones: the menu opens with a button
                 header = tagList(app_css(), app_style_css(), app_dropzone_js(), app_help_js(), app_nav_js(), grid_input_js(),
                                  app_style_js(), app_layout_css(), app_layout_js()),
                 tabPanel("Home", home_ui()),
                 tabPanel("How to use", how_to_ui()),
                 tabPanel("Group members", members_ui()),
                 tabPanel("Data Library", data_library_ui("data_library")),
                 navbarMenu("Forecasting",
                   "Stationary series",
                   tabPanel("Moving Average", moving_average_ui("moving_average")),
                   tabPanel("Weighted Moving Average", weighted_moving_average_ui("weighted_moving_average")),
                   tabPanel("Simple Exponential Smoothing", exponential_smoothing_ui("exponential_smoothing")),
                   tabPanel("Seasonal Factors (Quick and Dirty)", seasonal_factors_ui("seasonal_factors")),
                   "----",
                   "Trend series",
                   tabPanel("Holt's Method", holt_ui("holt")),
                   "----",
                   "Seasonal series",
                   tabPanel("Seasonal Decomposition", seasonal_decomposition_ui("seasonal_decomposition")),
                   tabPanel("Winters' Method", winters_ui("winters")),
                   "----",
                   "Box-Jenkins",
                   tabPanel("AR", box_jenkins_ui("bj_ar", "AR")),
                   tabPanel("MA", box_jenkins_ui("bj_ma", "MA")),
                   tabPanel("ARMA", box_jenkins_ui("bj_arma", "ARMA")),
                   tabPanel("ARIMA", box_jenkins_ui("bj_arima", "ARIMA")),
                   "----",
                   tabPanel("Compare Methods", compare_methods_ui("compare_methods"))
                 ),
                 navbarMenu("Aggregate Planning",
                   tabPanel("Data and Costs", aggregate_data_ui("aggregate_data")),
                   "----",
                   "Heuristic plans",
                   tabPanel("Zero-Inventory (Chase) Plan", chase_plan_ui("chase_plan")),
                   tabPanel("Constant-Workforce (Level) Plan", level_plan_ui("level_plan")),
                   tabPanel("Mixed Plan", mixed_plan_ui("mixed_plan")),
                   "----",
                   "Optimization",
                   tabPanel("Linear Programming", lp_plan_ui("lp_plan")),
                   tabPanel("Transportation Method", transportation_plan_ui("transportation_plan")),
                   "----",
                   tabPanel("Disaggregation (Square-Root Rule)", disaggregation_ui("disaggregation")),
                   "----",
                   tabPanel("Compare Plans", compare_plans_ui("compare_plans"))
                 ),
                 navbarMenu("Facility Layout",
                   tabPanel("From-To Chart", from_to_chart_ui("from_to_chart")),
                   tabPanel("Assignment Model", assignment_model_ui("assignment_model")),
                   tabPanel("Pairwise Exchange (CRAFT)", pairwise_exchange_ui("pairwise_exchange"))
                 ),
                 navbarMenu("Facility Location",
                   tabPanel("Factor Rating and Break-Even", factor_break_even_ui("factor_break_even")),
                   tabPanel("Load-Distance and Centre of Gravity", load_distance_ui("load_distance")),
                   tabPanel("Single New Facility", single_facility_ui("single_facility"))
                 ),
                 navbarMenu("Inventory Planning",
                   tabPanel("ABC Analysis", abc_analysis_ui("abc_analysis")),
                   "----",
                   "Known demand",
                   tabPanel("EOQ and Reorder Point", eoq_ui("eoq")),
                   tabPanel("Production Lot Size (EPQ)", epq_ui("epq")),
                   tabPanel("Quantity Discount", quantity_discount_ui("quantity_discount")),
                   "----",
                   "Uncertain demand",
                   tabPanel("Single Period (Newsvendor)", newsvendor_ui("newsvendor"))
                 )
)

server <- function(input, output, session) {
  # the data library is shared by every tab of this browser session
  data_library_server("data_library")
  moving_average_server("moving_average")
  weighted_moving_average_server("weighted_moving_average")
  exponential_smoothing_server("exponential_smoothing")
  seasonal_factors_server("seasonal_factors")
  holt_server("holt")
  seasonal_decomposition_server("seasonal_decomposition")
  winters_server("winters")
  box_jenkins_server("bj_ar", "AR")
  box_jenkins_server("bj_ma", "MA")
  box_jenkins_server("bj_arma", "ARMA")
  box_jenkins_server("bj_arima", "ARIMA")
  compare_methods_server("compare_methods")

  # Aggregate planning: the data entered once in "Data and Costs" (ap)
  # is passed to every aggregate planning module
  ap <- aggregate_data_server("aggregate_data")
  chase <- chase_plan_server("chase_plan", ap)
  level <- level_plan_server("level_plan", ap)
  mixed <- mixed_plan_server("mixed_plan", ap)
  lp    <- lp_plan_server("lp_plan", ap)
  transport <- transportation_plan_server("transportation_plan", ap)
  disaggregation_server("disaggregation", ap,
                        plans = list("Zero-inventory (chase) plan" = chase,
                                     "Constant-workforce (level) plan" = level,
                                     "Mixed plan" = mixed,
                                     "Linear programming plan" = lp,
                                     "Transportation method" = transport))
  compare_plans_server("compare_plans", ap,
                       plans = list("Zero-inventory (chase) plan" = chase,
                                    "Constant-workforce (level) plan" = level,
                                    "Mixed plan" = mixed,
                                    "Linear programming plan" = lp,
                                    "Transportation method" = transport))

  # Facility layout and facility location
  from_to_chart_server("from_to_chart")
  assignment_model_server("assignment_model")
  pairwise_exchange_server("pairwise_exchange")
  factor_break_even_server("factor_break_even")
  load_distance_server("load_distance")
  single_facility_server("single_facility")

  # Inventory planning: an item list uploaded in one tab is used by all of them
  abc_analysis_server("abc_analysis")
  eoq_server("eoq")
  epq_server("epq")
  quantity_discount_server("quantity_discount")
  newsvendor_server("newsvendor")
}

shinyApp(ui, server)
