# =====================================================================
# config/app_config.R
# Central settings for the whole application.
# Change values here instead of searching through the code.
# Secrets (passwords, database credentials) are NOT stored here:
# they are read from environment variables (see .Renviron.example).
# =====================================================================

APP_CONFIG <- list(
  app_name    = "StudySense - Intelligent Student Academic Behaviour & Performance Analytics",
  app_short   = "StudySense",
  tagline     = "Beyond Study Hours - Understanding How Students Actually Learn.",
  version     = "1.0.0",

  # ---- Demo mode ----------------------------------------------------------
  # TRUE shows one-click demo login buttons on the login page.
  # Set DEMO_MODE=false in .Renviron (or the hosting dashboard) for real use.
  demo_mode   = tolower(Sys.getenv("DEMO_MODE", "true")) %in% c("true", "1", "yes"),

  # ---- Database -------------------------------------------------------
  # DB_DRIVER = "sqlite" (default, local) or "postgres" (cloud)
  db_driver   = Sys.getenv("DB_DRIVER", "sqlite"),
  sqlite_path = Sys.getenv("DB_PATH", "database/app.sqlite"),

  # ---- Uploads ----------------------------------------------------------
  max_upload_mb      = 5,
  allowed_extensions = c("csv", "xlsx", "xls"),

  # ---- Security -----------------------------------------------------------
  min_password_length = 8,
  max_login_attempts  = 5,     # per browser session
  lockout_seconds     = 60,

  # ---- Analysis -------------------------------------------------------------
  alpha       = 0.05,          # significance level for hypothesis tests
  random_seed = 2026,
  train_ratio = 0.8
)

# Required dataset columns and their valid ranges ---------------------------
REQUIRED_COLUMNS <- c("Student_ID", "Gender", "Study_Hours", "Attendance",
                      "Sleep_Hours", "Assignment_Completion",
                      "Previous_Scores", "Academic_Performance")

NUMERIC_RANGES <- list(
  Study_Hours           = c(0, 16),    # hours of self-study per day
  Attendance            = c(0, 100),   # percent
  Sleep_Hours           = c(0, 14),    # hours per night
  Assignment_Completion = c(0, 100),   # percent of assignments submitted
  Previous_Scores       = c(0, 100),   # previous exam score (out of 100)
  Academic_Performance  = c(0, 100)    # current exam score (out of 100)
)

# Optional columns (used by the StudySense features when present)
OPTIONAL_RANGES <- list(
  Study_Days = c(0, 7),   # days per week with self-study (study consistency)
  Semester   = c(1, 8)    # semester the record belongs to
)
OPTIONAL_COLUMNS <- c("Name", "Department", "Semester", "Study_Days")

# Attendance rule
MIN_ATTENDANCE <- 0.75    # 75% minimum attendance requirement

VALID_GENDERS <- c("Male", "Female", "Other")

# Friendly labels used in charts and tables
VAR_LABELS <- c(
  Study_Hours           = "Study Hours (per day)",
  Attendance            = "Attendance (%)",
  Sleep_Hours           = "Sleep Hours",
  Assignment_Completion = "Assignment Completion (%)",
  Previous_Scores       = "Previous Score",
  Academic_Performance  = "Academic Score",
  Study_Days            = "Study Days / Week",
  Semester              = "Semester"
)
PREDICTORS <- c("Study_Hours", "Attendance", "Sleep_Hours",
                "Assignment_Completion", "Previous_Scores")

# Performance categories (used for the pie chart and insights)
SCORE_BANDS <- list(breaks = c(-Inf, 55, 70, 85, Inf),
                    labels = c("Needs Support (<55)", "Average (55-69)",
                               "Good (70-84)", "Excellent (85+)"))

# Theme colours
COLORS <- list(navy = "#1E3A8A", blue = "#2563EB", purple = "#7C3AED",
               light = "#F8FAFC", green = "#059669", amber = "#D97706",
               red = "#DC2626", grey = "#64748B")
PALETTE <- c("#2563EB", "#7C3AED", "#0EA5E9", "#059669", "#D97706", "#DC2626")

# The StudySense feature pages
STUDYSENSE_PAGES <- c("dna", "whatif", "factors", "anomalies", "recommender",
                      "twin", "journey", "attendance")

# Role permissions: which pages each role may open -------------------------
ROLE_PAGES <- list(
  admin   = c("dashboard", "students", "datasets", "eda", "visualization",
              "correlation", "statistics", "prediction", "insights",
              "reports", "profile", "admin", "about", STUDYSENSE_PAGES),
  teacher = c("dashboard", "students", "datasets", "eda", "visualization",
              "correlation", "statistics", "prediction", "insights",
              "reports", "profile", "about", STUDYSENSE_PAGES),
  student = c("dashboard", "prediction", "reports", "profile", "about",
              "dna", "whatif", "recommender", "twin", "journey", "attendance")
)
