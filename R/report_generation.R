# =====================================================================
# R/report_generation.R  -  Module H: Reports (PDF, HTML, CSV, Excel)
# PDF is drawn with R's built-in pdf() device + gridExtra, so it works
# WITHOUT installing LaTeX. HTML uses an R Markdown template.
# =====================================================================

REPORT_TYPES <- c("Full Analysis Report" = "full",
                  "Dataset Summary"      = "dataset",
                  "Statistical Analysis" = "statistical",
                  "Correlation Report"   = "correlation",
                  "Regression Report"    = "regression",
                  "Prediction Summary"   = "prediction",
                  "Student Performance Report" = "student")

# ---- Tables used by every format --------------------------------------
report_tables <- function(df, type, student_id = NULL, con = NULL, user_id = NULL) {
  tabs <- list()
  rnd <- function(d) { d[] <- lapply(d, function(x) if (is.numeric(x)) round(x, 3) else x); d }
  if (type == "student") {
    st <- df[df$Student_ID == student_id, ]
    tabs$Student_Records <- st[, c("Student_ID", "Name", "Gender", names(NUMERIC_RANGES))]
    cls <- colMeans(df[, names(NUMERIC_RANGES)])
    tabs$Comparison <- data.frame(Measure = unname(VAR_LABELS[names(cls)]),
                                  Student = round(colMeans(st[, names(NUMERIC_RANGES), drop = FALSE]), 2),
                                  Class_Average = round(cls, 2), row.names = NULL)
    return(tabs)
  }
  if (type %in% c("full", "dataset")) {
    k <- dashboard_kpis(df)
    tabs$Overview <- data.frame(Measure = c("Students", "Records", "Average study hours", "Average score",
                                            "Highest score", "Lowest score", "Average attendance (%)",
                                            "Average sleep hours", "Average assignment completion (%)"),
                                Value = round(unlist(k[c("students", "records", "avg_study", "avg_score", "max_score",
                                                         "min_score", "avg_att", "avg_sleep", "avg_assign")]), 2))
    tabs$Descriptive_Statistics <- rnd(descriptive_stats(df))
    tabs$Study_Hour_Groups <- as.data.frame(group_by_study_hours(df))
    tabs$Gender_Summary <- as.data.frame(group_by_gender(df))
  }
  if (type == "dataset") tabs$Data <- df[, c("Student_ID", "Name", "Gender", names(NUMERIC_RANGES))]
  if (type %in% c("full", "statistical", "correlation")) {
    tabs$Pearson_Correlation  <- correlation_with_target(df, "pearson")
    tabs$Spearman_Correlation <- correlation_with_target(df, "spearman")
    m <- round(correlation_matrix(df), 3)
    tabs$Correlation_Matrix <- data.frame(Variable = rownames(m), m, check.names = FALSE, row.names = NULL)
  }
  if (type %in% c("full", "statistical")) {
    h <- hypothesis_test_study_hours(df)
    tabs$Hypothesis_Test <- data.frame(
      Item = c("H0", "H1", "n", "Pearson r", "t statistic", "Degrees of freedom", "p-value",
               "95% CI lower", "95% CI upper", "Decision", "Conclusion"),
      Value = c("No significant relationship between study hours and academic performance",
                "A significant relationship exists", h$n, round(h$r, 4), round(h$t_statistic, 3), h$df,
                format.pval(h$p_value, digits = 4), round(h$ci_low, 4), round(h$ci_high, 4),
                h$decision, h$conclusion))
  }
  if (type %in% c("full", "statistical", "regression")) {
    ms <- fit_simple_regression(df); mm <- fit_multiple_regression(df)
    tabs$Simple_Regression <- regression_table(ms)
    tabs$Multiple_Regression <- regression_table(mm)
    s1 <- regression_summary(ms); s2 <- regression_summary(mm)
    tabs$Model_Fit <- data.frame(Model = c("Simple (Study_Hours)", "Multiple (5 predictors)"),
      R_squared = round(c(s1$r_squared, s2$r_squared), 4),
      Adj_R_squared = round(c(s1$adj_r_squared, s2$adj_r_squared), 4),
      F_p_value = signif(c(s1$p_value, s2$p_value), 4), Residual_SE = round(c(s1$sigma, s2$sigma), 3),
      Equation = c(regression_equation(ms), regression_equation(mm)))
    tabs$VIF <- regression_vif(mm)
  }
  if (type %in% c("full", "prediction")) {
    mods <- tryCatch(train_models(df), error = function(e) NULL)
    if (!is.null(mods)) {
      tabs$Model_Evaluation <- mods$metrics
      tabs$Variable_Importance <- variable_importance(mods)
    }
    if (!is.null(con) && !is.null(user_id))
      tabs$Saved_Predictions <- db_query(con,
        "SELECT prediction_id, student_id, model_type, study_hours, attendance, sleep_hours,
                assignment_completion, previous_scores, ROUND(predicted_score, 2) AS predicted_score, created_at
         FROM predictions WHERE user_id = ? ORDER BY prediction_id DESC LIMIT 50", list(as.integer(user_id)))
  }
  if (type == "full") tabs$Insights <- generate_insights(df)[, c("Category", "Insight")]
  tabs
}

# ---- CSV (zip of all tables if more than one) / Excel ---------------------------
write_excel_report <- function(tabs, file) {
  names(tabs) <- substr(names(tabs), 1, 31)                    # Excel sheet name limit
  writexl::write_xlsx(tabs, file)
}

write_csv_report <- function(tabs, file) {
  # One CSV: tables stacked with a title line, readable in Excel
  con <- file(file, "w"); on.exit(close(con))
  for (n in names(tabs)) {
    writeLines(paste0("# ", gsub("_", " ", n)), con)
    utils::write.csv(tabs[[n]], con, row.names = FALSE)
    writeLines("", con)
  }
}

# ---- Charts for PDF/HTML --------------------------------------------------------------
report_plots <- function(df, type, student_id = NULL) {
  th <- ggplot2::theme_minimal(base_size = 11)
  p <- list()
  if (type == "student") {
    t <- report_tables(df, "student", student_id)$Comparison
    long <- tidyr::pivot_longer(t, c("Student", "Class_Average"), names_to = "Who", values_to = "Value")
    p$comparison <- ggplot2::ggplot(long, ggplot2::aes(Measure, Value, fill = Who)) +
      ggplot2::geom_col(position = "dodge") + ggplot2::coord_flip() +
      ggplot2::scale_fill_manual(values = c(COLORS$grey, COLORS$blue)) +
      ggplot2::labs(title = "Student vs class average", x = NULL, y = NULL) + th
    return(p)
  }
  p$scatter <- ggplot2::ggplot(df, ggplot2::aes(Study_Hours, Academic_Performance)) +
    ggplot2::geom_point(colour = COLORS$blue, alpha = .7) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, colour = COLORS$purple) +
    ggplot2::labs(title = "Study hours vs academic score (with regression line)",
                  x = VAR_LABELS[["Study_Hours"]], y = VAR_LABELS[["Academic_Performance"]]) + th
  if (type %in% c("full", "dataset")) {
    p$hist <- ggplot2::ggplot(df, ggplot2::aes(Study_Hours)) +
      ggplot2::geom_histogram(bins = 15, fill = COLORS$blue, colour = "white") +
      ggplot2::labs(title = "Distribution of study hours", x = VAR_LABELS[["Study_Hours"]], y = "Students") + th
    p$bar <- ggplot2::ggplot(group_by_study_hours(df), ggplot2::aes(Study_Group, Avg_Score)) +
      ggplot2::geom_col(fill = COLORS$purple) + ggplot2::geom_text(ggplot2::aes(label = Avg_Score), vjust = -.4) +
      ggplot2::labs(title = "Average score by study-hour group", x = NULL, y = "Average score") + th
  }
  if (type %in% c("full", "correlation", "statistical")) {
    m <- correlation_matrix(df); d <- as.data.frame(as.table(m))
    p$heat <- ggplot2::ggplot(d, ggplot2::aes(Var1, Var2, fill = Freq)) + ggplot2::geom_tile() +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", Freq)), size = 3) +
      ggplot2::scale_fill_gradient2(low = COLORS$red, mid = "white", high = COLORS$blue, limits = c(-1, 1)) +
      ggplot2::labs(title = "Pearson correlation matrix", x = NULL, y = NULL, fill = "r") + th +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 35, hjust = 1))
  }
  if (type %in% c("full", "regression", "statistical")) {
    rd <- residual_data(fit_multiple_regression(df))
    p$resid <- ggplot2::ggplot(rd, ggplot2::aes(Fitted, Residual)) + ggplot2::geom_point(colour = COLORS$blue, alpha = .7) +
      ggplot2::geom_hline(yintercept = 0, linetype = 2) +
      ggplot2::labs(title = "Residuals vs fitted (multiple regression)") + th
  }
  p
}

# ---- PDF ---------------------------------------------------------------------------------------
write_pdf_report <- function(df, type, file, author = "", student_id = NULL, con = NULL, user_id = NULL) {
  tabs  <- report_tables(df, type, student_id, con, user_id)
  plots <- report_plots(df, type, student_id)
  title <- names(REPORT_TYPES)[REPORT_TYPES == type]
  grDevices::pdf(file, width = 8.27, height = 11.69)          # A4 portrait
  on.exit(grDevices::dev.off())

  # Cover page
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = COLORS$navy, col = NA), y = .85, height = .3)
  grid::grid.text(APP_CONFIG$app_name, y = .9, gp = grid::gpar(col = "white", fontsize = 18, fontface = "bold"))
  grid::grid.text(title, y = .8, gp = grid::gpar(col = "white", fontsize = 15))
  info <- c(paste("Generated:", format(Sys.time(), "%d %b %Y, %H:%M")),
            paste("Prepared by:", author),
            paste("Records analysed:", nrow(df)),
            if (!is.null(student_id)) paste("Student ID:", student_id),
            "", "Note: Results describe associations in this dataset.",
            "They do not prove that one factor causes another.")
  grid::grid.text(info, y = seq(.6, by = -.035, length.out = length(info)), x = .1, just = "left",
                  gp = grid::gpar(fontsize = 11))

  # Tables (long tables are split across pages)
  for (n in names(tabs)) {
    t <- tabs[[n]]; if (is.null(t) || !nrow(t)) next
    t[] <- lapply(t, function(x) if (is.numeric(x)) signif(x, 5) else
             vapply(strwrap_cell(x), identity, character(1)))
    chunks <- split(seq_len(nrow(t)), ceiling(seq_len(nrow(t)) / 30))
    for (ch in chunks) {
      grid::grid.newpage()
      grid::grid.text(gsub("_", " ", n), y = .96, gp = grid::gpar(fontsize = 14, fontface = "bold", col = COLORS$navy))
      g <- gridExtra::tableGrob(t[ch, , drop = FALSE], rows = NULL,
             theme = gridExtra::ttheme_minimal(base_size = if (ncol(t) > 7) 6.5 else 8,
                                               colhead = list(fg_params = list(col = COLORS$navy, fontface = "bold"))))
      grid::pushViewport(grid::viewport(y = .48, height = .88, width = .95))
      grid::grid.draw(g); grid::popViewport()
    }
  }
  for (pl in plots) print(pl)
  invisible(file)
}

strwrap_cell <- function(x, width = 60) {
  vapply(as.character(x), function(s) paste(strwrap(s, width), collapse = "\n"), character(1), USE.NAMES = FALSE)
}

# ---- HTML (R Markdown template, with a plain fallback) -------------------------------------------
write_html_report <- function(df, type, file, author = "", student_id = NULL, con = NULL, user_id = NULL) {
  tabs  <- report_tables(df, type, student_id, con, user_id)
  plots <- report_plots(df, type, student_id)
  title <- names(REPORT_TYPES)[REPORT_TYPES == type]
  tmpl  <- file.path("reports", "templates", "analysis_report.Rmd")
  if (rmarkdown::pandoc_available() && file.exists(tmpl)) {
    work <- tempfile("rpt"); dir.create(work)
    file.copy(tmpl, work)
    out <- rmarkdown::render(file.path(work, basename(tmpl)), output_file = "report.html",
             params = list(title = title, author = author, tabs = tabs, plots = plots, n = nrow(df)),
             envir = new.env(), quiet = TRUE)
    file.copy(out, file, overwrite = TRUE)
  } else {
    # Fallback without pandoc: tables only
    body <- lapply(names(tabs), function(n) htmltools::tagList(
      htmltools::h2(gsub("_", " ", n)),
      htmltools::HTML(knitr::kable(tabs[[n]], format = "html", table.attr = "class='tbl'"))))
    page <- htmltools::tags$html(htmltools::tags$head(htmltools::tags$title(title),
      htmltools::tags$style("body{font-family:Arial;margin:40px;color:#0f172a}h1{color:#1E3A8A}
        .tbl{border-collapse:collapse;margin-bottom:20px}.tbl td,.tbl th{border:1px solid #cbd5e1;padding:4px 8px}")),
      htmltools::tags$body(htmltools::h1(title), htmltools::p(paste("Prepared by", author, "-", Sys.Date())), body))
    htmltools::save_html(page, file)
  }
  invisible(file)
}
