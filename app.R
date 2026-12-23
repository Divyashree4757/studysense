# =====================================================================
# app.R  -  Entry point of the Student Academic Performance Analysis System
#
# HOW TO RUN (in RStudio):
#   1. Open student-academic-performance.Rproj
#   2. Open this file and click "Run App" (or run: shiny::runApp())
#
# StudySense - Intelligent Student Academic Behaviour & Performance Analytics
# "Beyond Study Hours - Understanding How Students Actually Learn."
#
# The first run creates database/app.sqlite with demo accounts and the
# synthetic sample dataset automatically.
# =====================================================================

suppressPackageStartupMessages({
  library(shiny); library(bslib); library(plotly); library(DT)
  library(DBI); library(RSQLite); library(dplyr)
})

# ---- Load configuration, backend functions and page modules ------------
source("config/app_config.R", local = FALSE)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, local = FALSE)
for (f in list.files("modules", pattern = "\\.R$", full.names = TRUE)) source(f, local = FALSE)

options(shiny.maxRequestSize = APP_CONFIG$max_upload_mb * 1024^2,  # upload size limit
        shiny.sanitize.errors = TRUE)                                 # hide internal error details from users

# ---- Database: one shared connection for the app process -----------------
con <- db_connect()
bootstrap_database(con)
shiny::onStop(function() DBI::dbDisconnect(con))

# ---- UI ---------------------------------------------------------------------
ui <- bslib::page_fluid(
  theme = app_theme(), title = APP_CONFIG$app_name,
  shinyjs::useShinyjs(),
  tags$head(
    tags$link(rel = "icon", type = "image/svg+xml", href = "images/logo.svg"),
    tags$link(rel = "stylesheet", href = "css/style.css"),
    tags$script(src = "js/script.js"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")),
  uiOutput("app")
)

# Builds the logged-in interface, showing only pages the role may open
main_ui <- function(user) {
  allow <- function(page) page %in% ROLE_PAGES[[user$role]]
  panel <- function(page, title, icon_name, ui) if (allow(page)) bslib::nav_panel(title, ui, value = page, icon = icon(icon_name))
  analytics <- Filter(Negate(is.null), list(
    panel("eda", "Exploratory Analysis", "magnifying-glass-chart", mod_eda_ui("eda")),
    panel("visualization", "Visualizations", "chart-line", mod_visualization_ui("viz")),
    panel("correlation", "Correlation", "link", mod_correlation_ui("corr")),
    panel("statistics", "Statistical Analysis", "square-root-variable", mod_statistics_ui("stats")),
    panel("insights", "Insights", "lightbulb", mod_insights_ui("insights"))))
  lab <- Filter(Negate(is.null), list(
    panel("dna", "1. Study Pattern DNA", "dna", mod_study_dna_ui("dna")),
    panel("whatif", "2. What-If Simulator", "flask", mod_what_if_ui("whatif")),
    panel("factors", "3. Hidden Factor Detector", "magnifying-glass-chart", mod_factor_detector_ui("factors")),
    panel("anomalies", "4. Anomaly Detector", "satellite-dish", mod_anomaly_ui("anomalies")),
    panel("recommender", "5. Strategy Recommender", "compass", mod_recommender_ui("recommender")),
    panel("twin", "6. Digital Twin", "clone", mod_digital_twin_ui("twin")),
    panel("journey", "7. Academic Journey", "route", mod_journey_ui("journey")),
    panel("attendance", "8. 75% Attendance Guardian", "user-clock", mod_attendance_ui("attendance"))))
  items <- Filter(Negate(is.null), list(
    panel("dashboard", "Dashboard", "gauge-high", mod_dashboard_ui("dash")),
    panel("students", "Students", "users", mod_students_ui("students")),
    panel("datasets", "Datasets", "database", mod_datasets_ui("datasets")),
    if (length(analytics)) do.call(bslib::nav_menu, c(list(title = "Analytics", icon = icon("chart-pie")), analytics)),
    if (length(lab)) do.call(bslib::nav_menu, c(list(title = "StudySense Lab", icon = icon("wand-magic-sparkles")), lab)),
    panel("prediction", "Prediction", "brain", mod_prediction_ui("pred")),
    panel("reports", "Reports", "file-export", mod_reports_ui("reports")),
    panel("admin", "Admin", "user-shield", mod_admin_ui("admin")),
    bslib::nav_spacer(),
    bslib::nav_menu(title = user$full_name, icon = icon("circle-user"), align = "right",
      panel("profile", "My Profile", "user", mod_profile_ui("profile")),
      panel("about", "About & Help", "circle-question", mod_about_ui("about")),
      bslib::nav_item(actionLink("logout", "Log out", icon = icon("right-from-bracket"))))))
  do.call(bslib::navset_bar, c(items, list(
    id = "main_nav", selected = "dashboard", bg = COLORS$navy, inverse = TRUE, fluid = TRUE,
    title = tags$span(class = "nav-brand", tags$img(src = "images/logo.svg", height = 28), APP_CONFIG$app_short,
                      tags$span(class = "role-badge", user$role)),
    footer = tags$div(class = "app-footer", APP_CONFIG$app_name, " v", APP_CONFIG$version))))
}

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {
  screen   <- reactiveVal("landing")          # landing | login | register | app
  data_ver <- reactiveVal(0)                   # bumps whenever records change
  bump     <- function() data_ver(data_ver() + 1)

  landing_nav <- mod_landing_server("landing")
  auth <- mod_login_server("auth", con)
  user <- auth$user                            # NULL when logged out

  observeEvent(landing_nav(), screen(landing_nav()$page))
  observeEvent(auth$nav(), screen(auth$nav()$page))
  observeEvent(user(), { if (!is.null(user())) screen("app") }, ignoreNULL = FALSE)

  logout <- function() {
    if (!is.null(user())) log_activity(con, user()$user_id, "LOGOUT")
    user(NULL); screen("landing")
    session$reload()                            # clear every input and output of the session
  }
  observeEvent(input$logout, logout())

  output$app <- renderUI({
    s <- screen()
    if (s == "app" && !is.null(user())) return(main_ui(user()))
    switch(s, login = mod_login_ui("auth", "login"), register = mod_login_ui("auth", "register"),
           mod_landing_ui("landing"))
  })

  # Shared analysis data (re-read from the database when data_ver changes)
  # all_data     = the latest record of each student (used by every analysis)
  # history_data = every record, all semesters (Academic Journey, anomalies)
  history_data <- reactive({ req(user()); data_ver(); get_analysis_data(con) })
  all_data <- reactive({ d <- history_data(); if (nrow(d)) latest_records(d) else d })
  models <- reactive({
    d <- all_data(); validate(need(nrow(d) >= MIN_ROWS_FOR_MODEL, "Not enough records to train the prediction model."))
    train_models(d)
  })

  # Page modules (each checks the user's role on the server side)
  mod_dashboard_server("dash", con, user, all_data, data_ver)
  mod_students_server("students", con, user, data_ver, bump)
  mod_datasets_server("datasets", con, user, data_ver, bump)
  mod_eda_server("eda", con, user, all_data)
  mod_visualization_server("viz", con, user, all_data, data_ver)
  mod_correlation_server("corr", con, user, all_data)
  mod_statistics_server("stats", con, user, all_data)
  mod_insights_server("insights", con, user, all_data)
  mod_prediction_server("pred", con, user, all_data, data_ver, bump)
  mod_reports_server("reports", con, user, all_data)
  mod_profile_server("profile", con, user, logout)
  mod_admin_server("admin", con, user, data_ver, bump)

  # StudySense Lab features
  mod_study_dna_server("dna", con, user, all_data)
  mod_what_if_server("whatif", con, user, all_data, models)
  mod_factor_detector_server("factors", con, user, all_data)
  mod_anomaly_server("anomalies", con, user, all_data, history_data)
  mod_recommender_server("recommender", con, user, all_data, history_data, models)
  mod_digital_twin_server("twin", con, user, all_data, models)
  mod_journey_server("journey", con, user, all_data, history_data)
  mod_attendance_server("attendance", con, user, all_data)
}

shinyApp(ui, server)
