# =====================================================================
# R/academic_journey.R  -  Feature 7: Academic Journey & Performance Evolution
# Works only with records that really exist: a student with fewer than
# two semesters of records gets a message, never invented history.
# =====================================================================

student_history <- function(hist_all, student_id) {
  h <- hist_all[hist_all$Student_ID == student_id & !is.na(hist_all$Semester), ]
  h <- h[order(h$Semester, h$record_id), ]
  h[!duplicated(h$Semester, fromLast = TRUE), ]          # one record per semester (latest entry)
}

journey_summary <- function(h) {
  if (nrow(h) < 2) return(NULL)
  sc <- h$Academic_Performance; n <- length(sc)
  ch <- diff(sc)
  slope <- unname(stats::coef(stats::lm(sc ~ h$Semester))[2])
  list(
    semesters = nrow(h), first = sc[1], latest = sc[n],
    change = sc[n] - sc[1], improvement_pct = 100 * (sc[n] - sc[1]) / sc[1],
    avg_change = slope, best_sem = h$Semester[which.max(sc)], best = max(sc),
    worst_sem = h$Semester[which.min(sc)], worst = min(sc),
    sd = stats::sd(sc), cv = 100 * stats::sd(sc) / mean(sc),
    consistency = dplyr::case_when(stats::sd(sc) < 3 ~ "Very consistent", stats::sd(sc) < 6 ~ "Consistent",
                                   stats::sd(sc) < 10 ~ "Variable", TRUE ~ "Highly variable"),
    trend = dplyr::case_when(slope >= 1.5 ~ "Improving", slope <= -1.5 ~ "Declining", TRUE ~ "Stable"),
    steps = data.frame(From = h$Semester[-n], To = h$Semester[-1], Change = ch,
                       Pattern = ifelse(ch >= 3, "Improved", ifelse(ch <= -3, "Declined", "Stable"))),
    study_change = h$Study_Hours[n] - h$Study_Hours[1],
    att_change = h$Attendance[n] - h$Attendance[1])
}

journey_narrative <- function(s, name) {
  if (is.null(s)) return("Not enough history: at least two semesters of records are needed. No past records are invented.")
  paste0(
    sprintf("%s has %d semesters of records. The score moved from %.0f to %.0f (%+.0f marks, %+.1f%%), a %s trend of about %+.1f marks per semester. ",
            name, s$semesters, s$first, s$latest, s$change, s$improvement_pct, tolower(s$trend), s$avg_change),
    sprintf("Best: semester %d (%.0f); lowest: semester %d (%.0f). Performance is %s (standard deviation %.1f marks). ",
            s$best_sem, s$best, s$worst_sem, s$worst, tolower(s$consistency), s$sd),
    sprintf("Over the same period, study time changed by %+.1f h/day and attendance by %+.1f points.", s$study_change, s$att_change))
}

class_journey <- function(hist_all) {
  h <- hist_all[!is.na(hist_all$Semester), ]
  if (!nrow(h)) return(NULL)
  h |> dplyr::group_by(Semester) |>
    dplyr::summarise(Students = dplyr::n_distinct(Student_ID), Avg_Score = mean(Academic_Performance),
                     Avg_Study = mean(Study_Hours), Avg_Attendance = mean(Attendance), .groups = "drop")
}
