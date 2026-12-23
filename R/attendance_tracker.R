# =====================================================================
# R/attendance_tracker.R  -  Feature 8: 75% Attendance Guardian
# Subject-wise attendance against the 75% minimum requirement:
#   - current percentage and status per subject
#   - classes that MUST be attended to reach 75%
#   - classes that CAN be missed while staying at or above 75%
#   - a planner for the remaining classes of the semester
# =====================================================================

# ---- Core arithmetic (pure functions, unit-tested) ------------------------

#' Classes to attend in a row (attending every one) to reach the requirement.
#' Solves (A + x) / (H + x) >= r  ->  x >= (r*H - A) / (1 - r)
classes_needed <- function(held, attended, req = MIN_ATTENDANCE) {
  x <- ceiling((req * held - attended) / (1 - req) - 1e-9)
  pmax(0L, as.integer(x))
}

#' Classes that can be missed in a row and still stay at or above the requirement.
#' Solves A / (H + y) >= r  ->  y <= A / r - H
classes_can_skip <- function(held, attended, req = MIN_ATTENDANCE) {
  y <- floor(attended / req - held + 1e-9)
  pmax(0L, as.integer(y))
}

#' Given N upcoming classes, the minimum to attend to finish at or above the requirement.
plan_remaining <- function(held, attended, upcoming, req = MIN_ATTENDANCE) {
  need <- ceiling(req * (held + upcoming) - attended - 1e-9)
  need <- max(0, need)
  list(must_attend = min(need, upcoming), can_miss = max(0, upcoming - need),
       feasible = need <= upcoming,
       best_possible = 100 * (attended + upcoming) / max(1, held + upcoming),
       final_if_all = 100 * (attended + upcoming) / max(1, held + upcoming))
}

attendance_status <- function(pct) {
  dplyr::case_when(is.na(pct) ~ "No classes yet",
                   pct >= 80 ~ "Safe",
                   pct >= 75 ~ "Borderline",
                   pct >= 65 ~ "Shortage",
                   TRUE ~ "Critical shortage")
}

status_color <- function(status) {
  unname(c("Safe" = COLORS$green, "Borderline" = COLORS$amber, "Shortage" = COLORS$red,
           "Critical shortage" = "#7F1D1D", "No classes yet" = COLORS$grey)[status])
}

# ---- Database ----------------------------------------------------------------
import_attendance <- function(con, df) {
  df <- df[df$Student_ID %in% db_query(con, "SELECT student_id FROM students")$student_id, ]
  if (!nrow(df)) return(invisible(0))
  DBI::dbWithTransaction(con, {
    for (i in seq_len(nrow(df))) db_execute(con,
      "INSERT INTO attendance_subjects (student_id, subject, classes_held, classes_attended, updated_at)
       VALUES (?, ?, ?, ?, ?)",
      list(df$Student_ID[i], df$Subject[i], as.integer(df$Classes_Held[i]),
           as.integer(df$Classes_Attended[i]), now_text()))
  })
  invisible(nrow(df))
}

get_attendance <- function(con, student_id) {
  d <- db_query(con, "SELECT attendance_id, subject, classes_held, classes_attended, updated_at
                      FROM attendance_subjects WHERE student_id = ? ORDER BY subject", list(student_id))
  if (!nrow(d)) return(d)
  d$percent   <- ifelse(d$classes_held > 0, 100 * d$classes_attended / d$classes_held, NA)
  d$status    <- attendance_status(d$percent)
  d$must_attend <- classes_needed(d$classes_held, d$classes_attended)
  d$can_skip    <- classes_can_skip(d$classes_held, d$classes_attended)
  d
}

attendance_overview <- function(con) {
  d <- db_query(con, "SELECT a.student_id, s.full_name, SUM(a.classes_held) AS held,
                             SUM(a.classes_attended) AS attended,
                             MIN(CASE WHEN a.classes_held > 0 THEN 100.0 * a.classes_attended / a.classes_held END) AS lowest_subject
                      FROM attendance_subjects a JOIN students s ON s.student_id = a.student_id
                      GROUP BY a.student_id, s.full_name ORDER BY a.student_id")
  if (!nrow(d)) return(d)
  d$overall <- 100 * d$attended / pmax(1, d$held)
  d$status  <- attendance_status(pmin(d$overall, d$lowest_subject))
  d
}

save_attendance <- function(con, student_id, subject, held, attended) {
  subject <- sanitize_text(subject, 60)
  if (!nzchar(subject)) stop("Subject name is required.")
  if (is.na(held) || is.na(attended) || held < 0 || attended < 0) stop("Counts must be 0 or more.")
  if (attended > held) stop("Classes attended cannot be more than classes held.")
  ex <- db_query(con, "SELECT attendance_id FROM attendance_subjects WHERE student_id = ? AND subject = ?",
                 list(student_id, subject))
  if (nrow(ex)) db_execute(con, "UPDATE attendance_subjects SET classes_held = ?, classes_attended = ?, updated_at = ?
                                 WHERE attendance_id = ?", list(as.integer(held), as.integer(attended), now_text(), ex$attendance_id[1]))
  else db_execute(con, "INSERT INTO attendance_subjects (student_id, subject, classes_held, classes_attended, updated_at)
                        VALUES (?, ?, ?, ?, ?)", list(student_id, subject, as.integer(held), as.integer(attended), now_text()))
}

# Mark one class: present = TRUE adds to held and attended, FALSE to held only
mark_class <- function(con, attendance_id, present) {
  db_execute(con, paste("UPDATE attendance_subjects SET classes_held = classes_held + 1,",
                        if (present) "classes_attended = classes_attended + 1," else "",
                        "updated_at = ? WHERE attendance_id = ?"), list(now_text(), as.integer(attendance_id)))
}

# ---- Personal guidance ---------------------------------------------------------
attendance_tips <- function(att) {
  if (!nrow(att)) return(character(0))
  tips <- character(0)
  worst <- att[which.min(att$percent), ]
  short <- att[att$percent < 75, ]
  if (nrow(short)) {
    tips <- c(tips, sprintf("Priority: attend every %s class. You need %d more consecutive classes to reach 75%%.",
                            worst$subject, worst$must_attend))
    if (nrow(short) > 1) tips <- c(tips, sprintf("%d subjects are below 75%%: %s. Plan your week around these first.",
                                                 nrow(short), paste(short$subject, collapse = ", ")))
    tips <- c(tips, "Speak to the subject teacher early if you had medical or genuine reasons for absence; ask about the condonation process.")
  }
  border <- att[att$percent >= 75 & att$percent < 80, ]
  if (nrow(border)) tips <- c(tips, sprintf("Borderline in %s: one or two absences can push you below 75%%. Avoid missing these.",
                                            paste(border$subject, collapse = ", ")))
  safe <- att[att$percent >= 80, ]
  if (nrow(safe)) tips <- c(tips, sprintf("Safe in %s. Keep a buffer: missing classes now leaves no room for illness later.",
                                          paste(safe$subject, collapse = ", ")))
  c(tips,
    "Keep your timetable on your phone with reminders 15 minutes before each class.",
    "Check this tracker every week, not only before exams, so shortages are caught early.",
    "Labs usually have fewer sessions, so each absence lowers the percentage more: protect lab attendance.")
}
