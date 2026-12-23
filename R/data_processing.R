# =====================================================================
# R/data_processing.R  -  Module D: Descriptive statistics and grouping
# =====================================================================

stat_mode <- function(x) {
  x <- x[!is.na(x)]; if (!length(x)) return(NA)
  tb <- table(x); m <- names(tb)[tb == max(tb)]
  if (length(m) == length(tb) && length(tb) > 1) return(NA)   # no repeated value
  as.numeric(m[1])
}

# One row per numeric variable with all summary statistics
descriptive_stats <- function(df, cols = names(NUMERIC_RANGES)) {
  do.call(rbind, lapply(cols, function(col) {
    x <- df[[col]]
    data.frame(Variable = VAR_LABELS[[col]], N = sum(!is.na(x)),
               Mean = mean(x, na.rm = TRUE), Median = stats::median(x, na.rm = TRUE),
               Mode = stat_mode(x), Min = min(x, na.rm = TRUE), Max = max(x, na.rm = TRUE),
               SD = stats::sd(x, na.rm = TRUE), Variance = stats::var(x, na.rm = TRUE),
               Skewness = psych::skew(x, na.rm = TRUE), row.names = NULL)
  }))
}

# KPI values for the dashboard - always calculated from data, never typed in
dashboard_kpis <- function(df) {
  if (!nrow(df)) return(list(students = 0, records = 0, avg_study = NA, avg_score = NA,
                             max_score = NA, min_score = NA, avg_att = NA, avg_sleep = NA, avg_assign = NA))
  list(students   = length(unique(df$Student_ID)),
       records    = nrow(df),
       avg_study  = mean(df$Study_Hours),
       avg_score  = mean(df$Academic_Performance),
       max_score  = max(df$Academic_Performance),
       min_score  = min(df$Academic_Performance),
       avg_att    = mean(df$Attendance),
       avg_sleep  = mean(df$Sleep_Hours),
       avg_assign = mean(df$Assignment_Completion))
}

study_group <- function(hours) {
  cut(hours, breaks = c(-Inf, 2, 4, 6, Inf),
      labels = c("0-2 hrs", "2-4 hrs", "4-6 hrs", "6+ hrs"), right = FALSE)
}

performance_category <- function(score) {
  cut(score, breaks = SCORE_BANDS$breaks, labels = SCORE_BANDS$labels, right = FALSE)
}

# Average score for each study-hour group
group_by_study_hours <- function(df) {
  df |>
    dplyr::mutate(Study_Group = study_group(Study_Hours)) |>
    dplyr::group_by(Study_Group, .drop = FALSE) |>
    dplyr::summarise(Students = dplyr::n(),
                     Avg_Score = round(mean(Academic_Performance), 2),
                     Avg_Attendance = round(mean(Attendance), 2), .groups = "drop") |>
    dplyr::filter(Students > 0)
}

group_by_gender <- function(df) {
  df |>
    dplyr::group_by(Gender) |>
    dplyr::summarise(Students = dplyr::n(),
                     Avg_Study_Hours = round(mean(Study_Hours), 2),
                     Avg_Score = round(mean(Academic_Performance), 2),
                     Avg_Attendance = round(mean(Attendance), 2), .groups = "drop")
}

attendance_groups <- function(df) {
  df |>
    dplyr::mutate(Attendance_Group = cut(Attendance, c(-Inf, 75, 90, Inf),
                  labels = c("Below 75%", "75-89%", "90%+"), right = FALSE)) |>
    dplyr::group_by(Attendance_Group) |>
    dplyr::summarise(Students = dplyr::n(), Avg_Score = round(mean(Academic_Performance), 2),
                     .groups = "drop")
}

# Apply dashboard / chart filters
apply_filters <- function(df, gender = NULL, study_range = NULL, dataset_id = NULL) {
  if (!nrow(df)) return(df)
  if (length(gender) && !"All" %in% gender) df <- df[df$Gender %in% gender, ]
  if (length(study_range) == 2)
    df <- df[df$Study_Hours >= study_range[1] & df$Study_Hours <= study_range[2], ]
  if (!is.null(dataset_id) && !identical(dataset_id, "all") && nzchar(dataset_id))
    df <- df[!is.na(df$dataset_id) & df$dataset_id == as.integer(dataset_id), ]
  df
}
