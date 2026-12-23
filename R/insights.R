# =====================================================================
# R/insights.R  -  Automatic insights calculated from the actual data.
# Every sentence below is built from a number computed at run time;
# nothing is hard-coded, and no causal claims are made.
# =====================================================================

generate_insights <- function(df, alpha = APP_CONFIG$alpha) {
  if (nrow(df) < 10) return(data.frame(Category = "Data", Icon = "circle-info",
                          Insight = "At least 10 records are needed to generate insights."))
  ins <- list()
  add <- function(cat, icon, txt) ins[[length(ins) + 1]] <<- data.frame(Category = cat, Icon = icon, Insight = txt)

  # Correlations
  cr <- correlation_with_target(df, "pearson")
  top <- cr[which.max(abs(cr$Coefficient)), ]
  add("Correlation", "link", sprintf("%s has the strongest relationship with academic score (r = %.2f, %s %s).",
      top$Variable, top$Coefficient, tolower(top$Strength), tolower(top$Direction)))
  sh <- cr[cr$Variable == VAR_LABELS[["Study_Hours"]], ]
  add("Study hours", "clock", sprintf("Study hours vs score: r = %.2f (p %s). %s",
      sh$Coefficient, fmt_p(as.numeric(sh$P_Value)),
      if (sh$Significant == "Yes") "The relationship is statistically significant."
      else "The relationship is not statistically significant."))
  weak <- cr[cr$Significant == "No", "Variable"]
  if (length(weak)) add("Correlation", "circle-minus",
      paste("No significant linear relationship with score was found for:", paste(weak, collapse = ", "), "."))

  # Study-hour groups
  g <- group_by_study_hours(df)
  if (nrow(g) >= 2) {
    lo <- g[1, ]; hi <- g[nrow(g), ]
    add("Study hours", "chart-column", sprintf("Students studying %s average %.1f marks vs %.1f for those studying %s (difference %.1f).",
        hi$Study_Group, hi$Avg_Score, lo$Avg_Score, lo$Study_Group, hi$Avg_Score - lo$Avg_Score))
  }
  # Attendance
  low_att <- df$Attendance < 75
  if (any(low_att) && any(!low_att))
    add("Attendance", "calendar-check", sprintf("%d records (%.0f%%) have attendance below 75%%; their average score is %.1f vs %.1f for others.",
        sum(low_att), 100 * mean(low_att), mean(df$Academic_Performance[low_att]),
        mean(df$Academic_Performance[!low_att])))
  # Sleep
  ok_sleep <- df$Sleep_Hours >= 7 & df$Sleep_Hours <= 9
  if (any(ok_sleep) && any(!ok_sleep))
    add("Sleep", "bed", sprintf("Students sleeping 7-9 hours average %.1f marks; others average %.1f.",
        mean(df$Academic_Performance[ok_sleep]), mean(df$Academic_Performance[!ok_sleep])))
  # Distribution
  cats <- table(performance_category(df$Academic_Performance))
  add("Performance", "chart-pie", sprintf("Score distribution: %s.",
      paste(sprintf("%s %d (%.0f%%)", names(cats), as.integer(cats), 100 * as.integer(cats) / sum(cats)), collapse = "; ")))
  # Support
  need <- sum(df$Academic_Performance < 55)
  add("Support", "life-ring", sprintf("%d student record(s) score below 55 and may need academic support.", need))
  # Unusual patterns (large regression residuals)
  un <- unusual_students(df)
  if (nrow(un)) add("Unusual", "triangle-exclamation",
      sprintf("%d record(s) score much higher or lower than their study habits predict (|standardised residual| > 2).", nrow(un)))
  do.call(rbind, ins)
}

students_needing_support <- function(df, threshold = 55) {
  out <- df[df$Academic_Performance < threshold | df$Attendance < 60,
            c("Student_ID", "Name", "Study_Hours", "Attendance", "Assignment_Completion", "Academic_Performance")]
  out$Reason <- ifelse(out$Academic_Performance < threshold & out$Attendance < 60, "Low score & low attendance",
                ifelse(out$Academic_Performance < threshold, "Low score", "Low attendance"))
  out[order(out$Academic_Performance), ]
}

unusual_students <- function(df) {
  if (nrow(df) < 10) return(df[0, ])
  m <- fit_multiple_regression(df)
  sr <- stats::rstandard(m)
  idx <- which(abs(sr) > 2)
  out <- df[idx, c("Student_ID", "Name", "Study_Hours", "Attendance", "Academic_Performance")]
  out$Expected_Score <- round(stats::fitted(m)[idx], 1)
  out$Pattern <- ifelse(sr[idx] > 0, "Scored much higher than expected", "Scored much lower than expected")
  out
}
