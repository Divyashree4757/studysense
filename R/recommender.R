# =====================================================================
# R/recommender.R  -  Feature 5: Personalized Learning Strategy Recommender
# Rule-based engine driven by each student's own numbers, compared with
# class benchmarks. Every recommendation carries its reason, a priority
# and (where a regression coefficient exists) an estimated score effect.
# =====================================================================

#' @param s      one student's latest record (1-row data frame)
#' @param class  latest records of the whole class
#' @param models trained models from train_models()
#' @param hist   this student's semester history (optional)
#' @param att    this student's subject attendance (optional, from get_attendance)
generate_recommendations <- function(s, class, models = NULL, hist = NULL, att = NULL) {
  recs <- list()
  cf <- if (!is.null(models)) stats::coef(models$lm) else NULL
  gain <- function(var, target) {
    if (is.null(cf) || is.na(cf[var])) return(NA_real_)
    round(cf[[var]] * (target - s[[var]]), 1)
  }
  add <- function(priority, area, icon, rec, why, g = NA_real_) {
    recs[[length(recs) + 1]] <<- data.frame(Priority = priority, Area = area, Icon = icon, Recommendation = rec,
                                            Why = why, Est_Gain = g, stringsAsFactors = FALSE)
  }
  med <- function(v) stats::median(class[[v]], na.rm = TRUE)
  q75 <- function(v) stats::quantile(class[[v]], .75, na.rm = TRUE)

  # Attendance
  if (s$Attendance < 75) add("High", "Attendance", "calendar-xmark",
    "Attend every class until you are back above 75%; use the Attendance Guardian to see exactly how many.",
    sprintf("Your attendance is %.0f%%, below the 75%% minimum (class median %.0f%%). Students below 75%% average %.0f marks in this class.",
            s$Attendance, med("Attendance"), mean(class$Academic_Performance[class$Attendance < 75])), gain("Attendance", 80))
  else if (s$Attendance < med("Attendance")) add("Medium", "Attendance", "calendar-check",
    "Improve classroom participation: aim to miss no more than one class per subject per month.",
    sprintf("Attendance %.0f%% is below the class median of %.0f%%.", s$Attendance, med("Attendance")), gain("Attendance", med("Attendance")))
  # Subject-level shortage
  if (!is.null(att) && nrow(att) && any(att$percent < 75)) {
    w <- att[which.min(att$percent), ]
    add("High", "Subject attendance", "triangle-exclamation",
      sprintf("Do not miss any %s class: attend the next %d in a row to reach 75%%.", w$subject, w$must_attend),
      sprintf("%s attendance is %.0f%% (%d of %d classes).", w$subject, w$percent, w$classes_attended, w$classes_held))
  }
  # Study consistency
  if (!is.null(s$Study_Days) && !is.na(s$Study_Days) && s$Study_Days <= 3) add(
    if (s$Study_Days <= 2) "High" else "Medium", "Study consistency", "calendar-days",
    sprintf("Follow a fixed timetable: study on at least 5 days a week, about %.1f h a day instead of %.1f h on %.0f days.",
            max(0.5, s$Study_Hours * s$Study_Days / 5), s$Study_Hours, s$Study_Days),
    sprintf("You study on only %.0f day(s) a week (class median %.0f). Spaced practice is linked to better retention than cramming.",
            s$Study_Days, med("Study_Days")))
  # Effort vs result
  if (s$Study_Hours >= q75("Study_Hours") && s$Academic_Performance < med("Academic_Performance")) add("High", "Study technique", "brain",
    "Change how you study, not how long: use active recall, past papers and explaining topics aloud instead of re-reading.",
    sprintf("You study %.1f h/day (top 25%% of the class) but score %.0f, below the class median of %.0f.",
            s$Study_Hours, s$Academic_Performance, med("Academic_Performance")))
  else if (s$Study_Hours < med("Study_Hours")) add(
    if (s$Study_Hours < 2) "High" else "Medium", "Study time", "clock",
    sprintf("Add about %.1f h of focused study per day (target %.1f h).", med("Study_Hours") - s$Study_Hours, med("Study_Hours")),
    sprintf("You study %.1f h/day; the class median is %.1f h.", s$Study_Hours, med("Study_Hours")), gain("Study_Hours", med("Study_Hours")))
  # Assignments
  if (s$Assignment_Completion < 70) add("High", "Assignments", "list-check",
    "Prioritise tasks: list assignments by due date every Monday and finish the nearest one first.",
    sprintf("You complete %.0f%% of assignments (class median %.0f%%).", s$Assignment_Completion, med("Assignment_Completion")),
    gain("Assignment_Completion", 85))
  else if (s$Assignment_Completion < med("Assignment_Completion")) add("Low", "Assignments", "list-check",
    "Use a simple task list so no assignment is missed.",
    sprintf("Assignment completion %.0f%% is slightly below the class median (%.0f%%).", s$Assignment_Completion, med("Assignment_Completion")))
  # Sleep
  if (s$Sleep_Hours < 6.5 || s$Sleep_Hours > 9) add(
    if (s$Sleep_Hours < 5.5) "High" else "Medium", "Sleep", "bed",
    "Keep a consistent sleep schedule of 7-8 hours, with the same bedtime every night, especially before exams.",
    sprintf("You sleep %.1f h. In this class, students sleeping 7-9 h average %.0f marks vs %.0f for others.", s$Sleep_Hours,
            mean(class$Academic_Performance[class$Sleep_Hours >= 7 & class$Sleep_Hours <= 9]),
            mean(class$Academic_Performance[!(class$Sleep_Hours >= 7 & class$Sleep_Hours <= 9)])))
  # Foundations
  if (s$Previous_Scores < 50) add("Medium", "Foundations", "book-open",
    "Revise the basics from earlier semesters; ask a teacher which prerequisite topics to review first.",
    sprintf("Your previous score was %.0f, which suggests gaps that later subjects build on.", s$Previous_Scores))
  # Trend from history
  if (!is.null(hist) && nrow(hist) >= 2) {
    h <- hist[order(hist$Semester), ]; ch <- h$Academic_Performance[nrow(h)] - h$Academic_Performance[nrow(h) - 1]
    if (ch <= -8) add("High", "Recent decline", "arrow-trend-down",
      "Meet your mentor this week to find what changed this semester and plan recovery.",
      sprintf("Your score dropped %.0f marks since the previous semester.", -ch))
    else if (ch >= 8) add("Low", "Keep momentum", "arrow-trend-up",
      "Keep the routine that improved your score; note what you changed so you can repeat it.",
      sprintf("Your score improved %.0f marks since the previous semester.", ch))
  }
  if (!length(recs)) add("Low", "Maintain", "thumbs-up",
    "Your habits are at or above the class benchmarks: keep your routine and help a classmate.",
    "No habit falls below the class median or the recommended ranges.")
  r <- do.call(rbind, recs)
  r$Priority <- factor(r$Priority, c("High", "Medium", "Low"))
  r <- r[order(r$Priority, -ifelse(is.na(r$Est_Gain), 0, r$Est_Gain)), ]
  rownames(r) <- NULL
  r
}

save_recommendations <- function(con, student_id, user_id, recs) {
  for (i in seq_len(nrow(recs))) db_execute(con,
    "INSERT INTO recommendation_history (student_id, generated_by, priority, area, recommendation, reason, created_at)
     VALUES (?, ?, ?, ?, ?, ?, ?)",
    list(student_id, as.integer(user_id), as.character(recs$Priority[i]), recs$Area[i], recs$Recommendation[i], recs$Why[i], now_text()))
}

get_recommendation_history <- function(con, student_id) {
  db_query(con, "SELECT created_at, priority, area, recommendation FROM recommendation_history
                 WHERE student_id = ? ORDER BY rec_id DESC LIMIT 200", list(student_id))
}
