# =====================================================================
# R/anomaly_detector.R  -  Feature 4: Academic Anomaly Detector
# Flags unusual combinations of behaviour and performance using:
#   1. regression residuals (actual score far from the model's estimate)
#   2. Mahalanobis distance (unusual combination of all habits)
#   3. rule checks built on class percentiles (effort vs result)
#   4. semester history (sudden drops)
# Anomalies are prompts for a conversation, not judgements.
# =====================================================================

SEVERITY_LEVELS <- c("Low", "Medium", "High")

detect_anomalies <- function(latest, history = NULL) {
  d <- latest[stats::complete.cases(latest[, c(PREDICTORS, "Academic_Performance")]), ]
  if (nrow(d) < 20) stop("At least 20 students are needed to detect anomalies.")
  out <- list()
  add <- function(i, type, reason, sev, suggestion, metric) {
    out[[length(out) + 1]] <<- data.frame(Student_ID = d$Student_ID[i], Name = d$Name[i], Type = type,
      Reason = reason, Severity = sev, Metric = round(metric, 2), Suggestion = suggestion, stringsAsFactors = FALSE)
  }
  m <- stats::lm(Academic_Performance ~ Study_Hours + Attendance + Sleep_Hours + Assignment_Completion + Previous_Scores, d)
  fit <- stats::fitted(m); sr <- stats::rstandard(m)
  q <- function(x, p) stats::quantile(x, p, na.rm = TRUE)

  # 1. Score far from what the habits predict
  for (i in which(abs(sr) > 2)) {
    sev <- if (abs(sr[i]) > 3) "High" else if (abs(sr[i]) > 2.5) "Medium" else "Low"
    if (sr[i] < 0) add(i, "Lower than predicted",
      sprintf("Scored %.0f; the model expected about %.0f from their habits (%.1f standard errors below).", d$Academic_Performance[i], fit[i], abs(sr[i])),
      sev, "Check for exam stress, health issues or gaps in understanding; a one-to-one review is advised.", sr[i])
    else add(i, "Higher than predicted",
      sprintf("Scored %.0f; the model expected about %.0f (%.1f standard errors above).", d$Academic_Performance[i], fit[i], sr[i]),
      "Low", "Positive outlier: their study methods may be worth sharing with classmates.", sr[i])
  }
  # 2. High effort, low result
  hi_h <- q(d$Study_Hours, .75); lo_s <- q(d$Academic_Performance, .25)
  for (i in which(d$Study_Hours >= hi_h & d$Academic_Performance <= lo_s))
    add(i, "High effort, low score",
      sprintf("Studies %.1f h/day (top 25%%) but scored %.0f (bottom 25%%).", d$Study_Hours[i], d$Academic_Performance[i]),
      if (d$Academic_Performance[i] < 50) "High" else "Medium",
      "Review study technique: active recall and practice questions instead of re-reading.", d$Study_Hours[i])
  # 3. High attendance, low result
  for (i in which(d$Attendance >= 90 & d$Academic_Performance < 55))
    add(i, "High attendance, low score",
      sprintf("Attends %.0f%% of classes but scored %.0f.", d$Attendance[i], d$Academic_Performance[i]),
      "Medium", "Attendance is good; focus on in-class participation, notes and asking doubts.", d$Attendance[i])
  # 4. Irregular / cramming pattern
  if ("Study_Days" %in% names(d) && any(!is.na(d$Study_Days)))
    for (i in which(!is.na(d$Study_Days) & d$Study_Days <= 2 & d$Study_Hours >= stats::median(d$Study_Hours)))
      add(i, "Irregular study pattern",
        sprintf("Studies only %.0f day(s) a week but %.1f h on those days, a cramming pattern.", d$Study_Days[i], d$Study_Hours[i]),
        "Low", "Spread the same hours over more days: short daily sessions improve retention.", d$Study_Days[i])
  # 5. Unusual overall combination (Mahalanobis distance, chi-square p < 0.01)
  X <- as.matrix(d[, c(PREDICTORS, "Academic_Performance")])
  md <- stats::mahalanobis(X, colMeans(X), stats::cov(X))
  cut <- stats::qchisq(0.99, ncol(X))
  for (i in which(md > cut))
    add(i, "Unusual habit combination",
      sprintf("This combination of habits and score is rare in the class (Mahalanobis distance %.1f; threshold %.1f).", md[i], cut),
      "Low", "Look at the student profile as a whole; the pattern may have a simple explanation.", md[i])
  # 6. Sudden drop between the last two semesters, beyond the class-wide change
  if (!is.null(history) && nrow(history) && "Semester" %in% names(history)) {
    h <- history[!is.na(history$Semester), ]
    sem_avg <- tapply(h$Academic_Performance, h$Semester, mean)
    for (sid in unique(h$Student_ID)) {
      s <- h[h$Student_ID == sid, ]; s <- s[order(s$Semester), ]
      if (nrow(s) < 2) next
      a1 <- s$Academic_Performance[nrow(s) - 1]; a2 <- s$Academic_Performance[nrow(s)]
      s1 <- s$Semester[nrow(s) - 1]; s2 <- s$Semester[nrow(s)]
      class_change <- sem_avg[[as.character(s2)]] - sem_avg[[as.character(s1)]]
      rel_drop <- (a1 - a2) + class_change          # drop beyond what the whole class saw
      i <- match(sid, d$Student_ID)
      if (!is.na(i) && a1 - a2 >= 10 && rel_drop >= 15)
        add(i, "Sudden drop",
          sprintf("Score fell %.0f marks from semester %d (%.0f) to semester %d (%.0f); the class average changed by %+.1f.",
                  a1 - a2, s1, a1, s2, a2, class_change),
          if (rel_drop >= 25) "High" else "Medium",
          "Talk to the student early: a sudden fall often has a cause outside studying.", a1 - a2)
    }
  }
  if (!length(out)) return(data.frame(Student_ID = character(), Name = character(), Type = character(), Reason = character(),
                                      Severity = character(), Metric = numeric(), Suggestion = character()))
  a <- do.call(rbind, out)
  a$Severity <- factor(a$Severity, SEVERITY_LEVELS)
  a <- a[order(-as.integer(a$Severity), a$Student_ID), ]
  rownames(a) <- NULL
  attr(a, "fitted") <- data.frame(Student_ID = d$Student_ID, Name = d$Name, Actual = d$Academic_Performance,
                                  Expected = fit, Std_Residual = sr)
  a
}
