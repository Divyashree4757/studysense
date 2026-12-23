# =====================================================================
# modules/mod_about.R  -  Page 15: About & help
# =====================================================================

mod_about_ui <- function(id) {
  ns <- shiny::NS(id)
  faq <- function(q, a) bslib::accordion_panel(q, shiny::p(a))
  shiny::tagList(
    page_header("About & Help", "Project information and user guide", "circle-question"),
    bslib::layout_columns(col_widths = c(6, 6),
      ui_card("Project overview", full_screen = FALSE,
        shiny::p(shiny::strong(APP_CONFIG$app_name), " analyses how students' study hours, attendance, sleep, assignment completion and previous scores relate to their examination performance."),
        shiny::h6("Problem statement"),
        shiny::p("Institutions collect student data but rarely analyse it systematically. Without evidence, it is hard to know whether study time is really linked to better results, which other habits matter, and which students need support."),
        shiny::h6("Objectives"),
        shiny::tags$ol(shiny::tags$li("Measure the relationship between study hours and academic scores."),
                       shiny::tags$li("Identify other factors linked to performance."),
                       shiny::tags$li("Test the relationship statistically (alpha = 0.05)."),
                       shiny::tags$li("Predict expected scores with Linear Regression and Random Forest."),
                       shiny::tags$li("Provide dashboards, insights and reports."))),
      ui_card("Methodology", full_screen = FALSE,
        shiny::tags$ol(
          shiny::tags$li(shiny::strong("Data collection: "), "CSV/Excel upload or manual entry."),
          shiny::tags$li(shiny::strong("Cleaning: "), "missing values, duplicates, invalid values, IQR outliers."),
          shiny::tags$li(shiny::strong("EDA: "), "mean, median, mode, SD, variance, distributions."),
          shiny::tags$li(shiny::strong("Correlation: "), "Pearson and Spearman coefficients with p-values."),
          shiny::tags$li(shiny::strong("Hypothesis test: "), "Pearson correlation t-test, H0: rho = 0."),
          shiny::tags$li(shiny::strong("Regression: "), "simple & multiple linear regression, R-squared, CIs, residual diagnostics, VIF."),
          shiny::tags$li(shiny::strong("Prediction: "), "80/20 train/test split, RMSE, MAE, R-squared."),
          shiny::tags$li(shiny::strong("Reporting: "), "PDF, HTML, Excel, CSV.")),
        shiny::h6("Technology stack"),
        shiny::p(class = "small", "R, Shiny, bslib (Bootstrap 5), Plotly, ggplot2, DT, dplyr, tidyr, readr, readxl, psych, broom, car, caret, randomForest, SQLite (DBI/RSQLite), sodium, rmarkdown, writexl, testthat."))),
    bslib::layout_columns(col_widths = c(6, 6),
      ui_card("User instructions", full_screen = FALSE,
        shiny::tags$ol(
          shiny::tags$li("Log in with your account (teachers/admins see all pages)."),
          shiny::tags$li("Dataset Management: upload a CSV, check the Validation tab, click Clean data, then Save to database."),
          shiny::tags$li("Dashboard & Visualization: use the filters on the left to focus on a group."),
          shiny::tags$li("Correlation & Statistics: read the plain-language explanation under each result."),
          shiny::tags$li("Prediction: move the sliders and click Predict score."),
          shiny::tags$li("Reports: choose a type and format, then download."))),
      ui_card("Frequently asked questions", full_screen = FALSE,
        bslib::accordion(open = FALSE,
          faq("Does more study time cause higher marks?", "Not necessarily. The analysis shows association (things that occur together). Other factors such as prior knowledge or motivation may explain both."),
          faq("What file format should I upload?", "A CSV or Excel file with the columns Student_ID, Gender, Study_Hours, Attendance, Sleep_Hours, Assignment_Completion, Previous_Scores, Academic_Performance. Download the template on the Dataset page."),
          faq("Is the sample data real?", "No. The bundled sample dataset is synthetic (computer-generated) and is labelled as such. Upload real data for real conclusions."),
          faq("How accurate are predictions?", "See the RMSE on the Prediction page: it is the typical size of the error in marks on students the model has not seen."),
          faq("How are passwords stored?", "Only as salted Argon2 hashes created with the sodium package. Nobody, including administrators, can read them."),
          faq("I forgot my password.", "Ask an administrator to reset it from the Admin Panel, then change it from My Profile.")))),
    ui_card("Contact & help", full_screen = FALSE,
      shiny::p("For access requests or problems, contact the system administrator or your project guide."),
      shiny::p(class = "small text-muted", paste("Version", APP_CONFIG$version, "| Department of Information Science and Engineering"))))
}
