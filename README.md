# StudySense - Intelligent Student Academic Behaviour & Performance Analytics

*"Beyond Study Hours - Understanding How Students Actually Learn."*

**Project title:** Relationship Between Study Hours and Academic Performance
**Type:** 5th-semester Information Science and Engineering mini-project
**Stack:** R, Shiny, bslib (Bootstrap 5), Plotly, SQLite, sodium, caret / randomForest

A web application that analyses how study hours, attendance, sleep, assignment completion and previous scores relate to examination performance. It includes login with three roles, student and dataset management, data cleaning, 10 interactive charts, correlation and hypothesis testing, regression, score prediction, automatic insights, an admin panel and PDF/HTML/Excel/CSV reports.

> The bundled dataset (`data/sample_students.csv`) is **synthetic** (computer-generated) and is labelled as such inside the app. Upload real data to draw real conclusions.

---

## 1. Quick start (Windows / macOS / Linux)

| Step | Where | What to do |
|---|---|---|
| 1 | Browser | Install **R** (4.3 or newer) from https://cran.r-project.org, then **RStudio Desktop** from https://posit.co/download/rstudio-desktop |
| 2 | File explorer | Unzip this project, for example to `Documents/student-academic-performance` |
| 3 | File explorer | Double-click **`student-academic-performance.Rproj`**. RStudio opens with the project folder as the working directory |
| 4 | RStudio Console | `source("scripts/install_packages.R")`  (run once; takes 5-15 minutes) |
| 5 | RStudio | Open `app.R` and click **Run App**, or type `shiny::runApp()` in the Console |
| 6 | Browser | The app opens. Log in with a demo account below |

On first start the app creates `database/app.sqlite`, the demo accounts and loads the 150 synthetic records.

### Demo accounts

| Role | Name | Email | Password | Dashboard |
|---|---|---|---|---|
| Administrator | System Administrator | admin@studyscope.edu | Admin@123 | System overview: users by role, logins, activity chart, activity log, academic snapshot |
| Teacher 1 | Prof. Ananya Sharma | teacher1@studyscope.edu | Teacher@123 | Class analytics with filters, charts, insights, students needing support |
| Teacher 2 | Prof. Rahul Verma | teacher2@studyscope.edu | Teacher@123 | Same class analytics view |
| Student 1 | (name of record STU001) | student1@studyscope.edu | Student@123 | Personal: own scores vs class average, percentile, own records |
| Student 2 | (name of record STU002) | student2@studyscope.edu | Student@123 | Personal: own scores vs class average, percentile, own records |

Missing demo accounts are created automatically every time the app starts. Existing accounts are never changed.

To set your own passwords: copy `.Renviron.example` to `.Renviron`, edit it, run `source("scripts/seed_database.R")` and restart the app. **Do this before deploying.**

### Useful commands (RStudio Console, inside the project)

```r
source("scripts/install_packages.R")      # install packages (once)
shiny::runApp()                           # run the app
testthat::test_dir("tests/testthat")      # run the 31 automated tests
source("scripts/seed_database.R")         # reset the database to the demo state
source("scripts/generate_sample_data.R")  # regenerate the synthetic CSV files
renv::init()                              # (optional) lock package versions into renv.lock
```

---

## StudySense Lab: the 8 signature features

Open them from the **StudySense Lab** menu.

| # | Feature | What it does | Method | Roles |
|---|---|---|---|---|
| 1 | Study Pattern DNA | Groups students into learning profiles (Consistent Performer, Irregular Learner, ...) and shows each student's profile | K-Means (k = 3-6) on 6 standardised signals, silhouette + elbow, PCA map | All (students see their own) |
| 2 | What-If Simulator | Change habits and see the estimated score respond | Trained linear regression; gauge, before/after, sensitivity curve | All |
| 3 | Hidden Factor Detector | Which habits matter once others are held constant; curved effects | Pearson, Spearman, partial correlation, standardised betas, quadratic test | Admin, Teacher |
| 4 | Anomaly Detector | Flags unusual behaviour/performance combinations with reason, severity, suggestion | Regression residuals, Mahalanobis distance, percentile rules, semester drops | Admin, Teacher |
| 5 | Strategy Recommender | Personal, prioritised advice with the reason and estimated effect; history | Rule engine on the student's own numbers vs class benchmarks + model coefficients | All |
| 6 | Academic Digital Twin | Real profile beside an editable virtual copy; profile, score, goal seeker, saved scenarios | Regression + K-Means profile prediction | All |
| 7 | Academic Journey | Semester-by-semester growth, trend, consistency, downloadable progress report | Real semester records only (never invented) | All |
| 8 | 75% Attendance Guardian | Subject-wise attendance, classes you must attend to reach 75%, classes you can safely miss, semester planner, tips; teachers mark attendance | Exact arithmetic: x = ceil((0.75H - A) / 0.25), y = floor(A / 0.75 - H) | All (teachers edit) |

Data used by the features (all **synthetic** for the demo): `data/sample_students.csv` (semester 5, plus `Study_Days_Per_Week`), `data/sample_history.csv` (semesters 1-4) and `data/sample_attendance.csv` (5 subjects per student). Uploaded files may include optional `Semester` and `Study_Days_Per_Week` columns.

All analyses use each student's **latest** record; the Academic Journey and the sudden-drop check use the full history.

## 2. Folder structure

```
student-academic-performance/
├── app.R                          Entry point: loads files, builds UI, connects modules
├── student-academic-performance.Rproj
├── config/app_config.R            Settings: limits, valid ranges, colours, role permissions
├── R/                             Backend logic (no UI code)
│   ├── database.R                 Connection, schema creation, parameterized CRUD queries
│   ├── bootstrap.R                First-run setup: demo users + sample data
│   ├── authentication.R           Register, login, hashing (sodium), roles, lockout
│   ├── validation.R               Email, file type/size/signature, columns, ranges
│   ├── data_import.R              CSV/Excel reading, column-name standardising, type detection
│   ├── data_cleaning.R            Missing values, duplicates, invalid values, IQR outliers, log
│   ├── data_processing.R          Descriptive statistics, KPIs, grouping, filters
│   ├── correlation.R              Pearson/Spearman, matrix, strength wording
│   ├── statistical_analysis.R     Hypothesis test (H0/H1), Welch t-test, p-value formatting
│   ├── regression.R               Simple & multiple regression, CIs, VIF, residuals
│   ├── prediction.R               80/20 split, Linear vs Random Forest, RMSE/MAE/R-squared
│   ├── insights.R                 Data-driven insights, at-risk and unusual students
│   ├── report_generation.R        PDF (no LaTeX needed), HTML, Excel, CSV reports
│   ├── study_dna.R                Feature 1: K-Means learning profiles
│   ├── digital_twin.R             Features 2 & 6: simulation, sensitivity, goal seek
│   ├── factor_detector.R          Feature 3: partial correlation, betas, curved effects
│   ├── anomaly_detector.R         Feature 4: residual, Mahalanobis, rule and drop checks
│   ├── recommender.R              Feature 5: personalised recommendation engine
│   ├── academic_journey.R         Feature 7: semester trends and consistency
│   └── attendance_tracker.R       Feature 8: 75% attendance arithmetic and tips
│   └── ui_helpers.R               Theme, KPI cards, chart styling, shared filters
├── modules/                       One Shiny module per page (UI + server)
│   ├── mod_landing.R  mod_login.R  mod_dashboard.R  mod_students.R  mod_datasets.R
│   ├── mod_eda.R  mod_visualization.R  mod_correlation.R  mod_statistics.R
│   ├── mod_prediction.R  mod_insights.R  mod_reports.R  mod_profile.R  mod_admin.R  mod_about.R
│   └── mod_study_dna.R  mod_what_if.R  mod_factor_detector.R  mod_anomaly.R  mod_recommender.R
│       mod_digital_twin.R  mod_journey.R  mod_attendance.R        (StudySense Lab)
├── www/                           css/style.css, js/script.js, images/logo.svg
├── data/                          sample_students.csv (clean) + sample_students_raw.csv (with errors)
├── database/                      schema.sql (SQLite), schema_postgres.sql (cloud); app.sqlite is created here
├── reports/templates/             analysis_report.Rmd (HTML report template)
├── scripts/                       install_packages.R, generate_sample_data.R, seed_database.R
├── tests/testthat/                test-backend.R (21 tests) + test-studysense.R (10 tests)
├── docs/                          architecture.md, user_manual.md, deployment.md, test_cases.md
├── .Renviron.example              Template for secrets (copy to .Renviron)
└── .gitignore                     Keeps secrets and the database out of GitHub
```

## 3. Roles

| Page | Admin | Teacher | Student |
|---|:-:|:-:|:-:|
| Dashboard | Yes | Yes | Own data + class comparison |
| Students, Datasets, EDA, Visualizations, Correlation, Statistics, Insights | Yes | Yes | - |
| Prediction, Reports, Profile, About | Yes | Yes | Yes (own report only) |
| Admin panel | Yes | - | - |

Students cannot see other students' individual records (privacy). Every permission is also checked on the server, not only hidden in the menu.

## 4. Documentation

- `docs/architecture.md`: architecture, data flow, database design
- `docs/user_manual.md`: how to use each page
- `docs/deployment.md`: GitHub and cloud deployment, including persistent storage
- `docs/test_cases.md`: test case table with results

## 5. Known limitations

- The sample data is synthetic; any results from it describe the generator's built-in relationships, not real students.
- Correlation and regression show association, not causation.
- SQLite is for local use. Free cloud hosts reset local files, so deployment needs the PostgreSQL option (see `docs/deployment.md`). The PostgreSQL code path is written but has not yet been tested against a live cloud database.
- Session security relies on Shiny's server-side sessions; there is no "remember me" or e-mail password reset.
# studysense
