# =====================================================================
# modules/mod_landing.R  -  Page 1: Public landing page
# =====================================================================

mod_landing_ui <- function(id) {
  ns <- shiny::NS(id)
  feature <- function(icon_name, title, text) shiny::div(class = "col-md-4 col-sm-6",
    shiny::div(class = "feature-card", shiny::div(class = "feature-icon", shiny::icon(icon_name)),
               shiny::h5(title), shiny::p(text)))
  step <- function(n, title, text) shiny::div(class = "col-md-3 col-sm-6",
    shiny::div(class = "step-card", shiny::div(class = "step-num", n), shiny::h6(title), shiny::p(text)))

  shiny::div(class = "landing",
    # Navigation bar
    shiny::tags$nav(class = "landing-nav",
      shiny::div(class = "brand", shiny::img(src = "images/logo.svg", height = 34), APP_CONFIG$app_short),
      shiny::div(class = "nav-links",
        shiny::tags$a(href = "#features", "Features"), shiny::tags$a(href = "#how", "How it works"),
        shiny::tags$a(href = "#benefits", "Benefits"),
        shiny::actionButton(ns("nav_login"), "Login", class = "btn-light btn-sm"))),

    # Hero section
    shiny::div(class = "hero",
      shiny::div(class = "hero-inner",
        shiny::span(class = "hero-badge", shiny::icon("graduation-cap"), " 5th Semester Mini-Project | R Shiny"),
        shiny::h1(APP_CONFIG$app_short, ": Intelligent Student Academic Behaviour & Performance Analytics"),
        shiny::h4(class = "hero-tag", APP_CONFIG$tagline),
        shiny::p(class = "lead", "A data analytics web application that explores how study hours, attendance, sleep,",
                 "assignment completion and previous results relate to examination scores, using",
                 "statistics, interactive charts and predictive models."),
        shiny::div(class = "hero-buttons",
          shiny::actionButton(ns("get_started"), "Get Started", icon = shiny::icon("arrow-right"), class = "btn-lg btn-light"),
          shiny::actionButton(ns("hero_login"), "Login", icon = shiny::icon("right-to-bracket"), class = "btn-lg btn-outline-light")))),

    shiny::div(class = "container py-5",
      # Introduction & objectives
      shiny::div(class = "row g-4 align-items-center mb-5",
        shiny::div(class = "col-lg-6",
          shiny::h2(class = "section-title", "About the project"),
          shiny::p("Students often ask: does studying longer actually lead to better marks? This system answers that",
                   "question with data. Teachers upload student records, the system cleans them, calculates statistics,",
                   "tests the relationship with a hypothesis test and regression, and presents the results in an",
                   "interactive dashboard.")),
        shiny::div(class = "col-lg-6",
          shiny::div(class = "objective-box",
            shiny::h5(shiny::icon("bullseye"), " Main objectives"),
            shiny::tags$ol(
              shiny::tags$li("Measure the relationship between study hours and academic scores."),
              shiny::tags$li("Identify other factors (attendance, sleep, assignments) linked to performance."),
              shiny::tags$li("Test the relationship statistically at the 5% significance level."),
              shiny::tags$li("Predict expected scores and flag students who may need support."),
              shiny::tags$li("Provide clear dashboards and downloadable reports."))))),

      # Features
      shiny::h2(id = "features", class = "section-title text-center", "Key features"),
      shiny::div(class = "row g-4 mb-5",
        feature("upload", "Dataset management", "Upload CSV or Excel files, validate columns and ranges, and clean the data automatically."),
        feature("chart-line", "Interactive charts", "Ten Plotly charts with zoom, hover details, filters and PNG download."),
        feature("square-root-variable", "Statistical analysis", "Pearson & Spearman correlation, hypothesis testing and linear regression with diagnostics."),
        feature("brain", "Score prediction", "Linear Regression and Random Forest models evaluated with RMSE, MAE and R-squared."),
        feature("file-pdf", "Reports", "Generate PDF, HTML, CSV and Excel reports from live data."),
        feature("user-shield", "Secure roles", "Hashed passwords and separate access for administrators, teachers and students.")),

      # StudySense Lab
      shiny::h2(class = "section-title text-center", "StudySense Lab: 8 intelligent features"),
      shiny::div(class = "row g-4 mb-5",
        feature("dna", "1. Study Pattern DNA", "K-Means clustering finds each student's learning profile from six behaviour signals."),
        feature("flask", "2. What-If Simulator", "Change study habits and see how the model's estimated score responds."),
        feature("magnifying-glass-chart", "3. Hidden Factor Detector", "Partial correlation reveals which habits matter once the others are held constant."),
        feature("satellite-dish", "4. Anomaly Detector", "Residual analysis and outlier tests flag unusual learning patterns for review."),
        feature("compass", "5. Strategy Recommender", "Personal, prioritised study advice with the reason behind every suggestion."),
        feature("clone", "6. Academic Digital Twin", "A virtual copy of your academic self to test scenarios safely."),
        feature("route", "7. Academic Journey", "Semester-by-semester growth, trends and consistency from real records."),
        feature("user-clock", "8. 75% Attendance Guardian", "Exactly how many classes to attend, and how many you can safely miss.")),

      # How it works
      shiny::h2(id = "how", class = "section-title text-center", "How the system works"),
      shiny::div(class = "row g-4 mb-5",
        step(1, "Collect", "Upload a dataset or add student records."),
        step(2, "Clean", "Fix missing, duplicate and invalid values."),
        step(3, "Analyse", "Explore statistics, correlations and regression."),
        step(4, "Act", "Predict scores, read insights and export reports.")),

      # Benefits
      shiny::h2(id = "benefits", class = "section-title text-center", "Benefits"),
      shiny::div(class = "row g-4 mb-4",
        feature("chalkboard-user", "For teachers", "Spot students who need support early, based on evidence."),
        feature("user-graduate", "For students", "See how your habits compare with the class and estimate your score."),
        feature("building-columns", "For institutions", "Make data-driven decisions about attendance and study policies."))),

    shiny::tags$footer(class = "landing-footer",
      shiny::p(shiny::strong(APP_CONFIG$app_name), " | Built with R & Shiny | v", APP_CONFIG$version),
      shiny::p(class = "small", "Department of Information Science and Engineering - Mini-Project"))
  )
}

# Returns a reactive that fires "login" or "register" when buttons are clicked
mod_landing_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    go <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$get_started, go(list(page = "register", t = Sys.time())))
    shiny::observeEvent(input$hero_login,  go(list(page = "login", t = Sys.time())))
    shiny::observeEvent(input$nav_login,   go(list(page = "login", t = Sys.time())))
    go
  })
}
