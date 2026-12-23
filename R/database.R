# =====================================================================
# R/database.R  -  Module G: Database operations
# All SQL goes through these helpers. Every query uses "?" placeholders
# (parameterized queries), so user input is never pasted into SQL text.
# This is what protects the app from SQL injection.
# =====================================================================

library(DBI)

# ---- Connection --------------------------------------------------------
db_connect <- function(config = APP_CONFIG) {
  if (identical(config$db_driver, "postgres")) {
    # Cloud database (e.g. Neon / Supabase). Credentials come from
    # environment variables, never from the code.
    if (!requireNamespace("RPostgres", quietly = TRUE))
      stop("DB_DRIVER=postgres but package 'RPostgres' is not installed.")
    con <- DBI::dbConnect(RPostgres::Postgres(),
      host     = Sys.getenv("PGHOST"),
      port     = as.integer(Sys.getenv("PGPORT", "5432")),
      dbname   = Sys.getenv("PGDATABASE"),
      user     = Sys.getenv("PGUSER"),
      password = Sys.getenv("PGPASSWORD"),
      sslmode  = Sys.getenv("PGSSLMODE", "require"))
  } else {
    dir.create(dirname(config$sqlite_path), showWarnings = FALSE, recursive = TRUE)
    con <- DBI::dbConnect(RSQLite::SQLite(), config$sqlite_path)
    DBI::dbExecute(con, "PRAGMA foreign_keys = ON;")   # enforce FK rules
    DBI::dbExecute(con, "PRAGMA journal_mode = WAL;")   # safer concurrent use
  }
  con
}

is_postgres <- function(con) inherits(con, "PqConnection")

# Convert "?" placeholders to "$1, $2 ..." for PostgreSQL
.prep_sql <- function(con, sql) {
  if (!is_postgres(con)) return(sql)
  i <- 0
  while (grepl("?", sql, fixed = TRUE)) {
    i <- i + 1
    sql <- sub("?", paste0("$", i), sql, fixed = TRUE)
  }
  sql
}

# Run a SELECT and return a data frame
db_query <- function(con, sql, params = list()) {
  sql <- .prep_sql(con, sql)
  if (length(params)) DBI::dbGetQuery(con, sql, params = unname(params))
  else DBI::dbGetQuery(con, sql)
}

# Run INSERT / UPDATE / DELETE and return number of affected rows
db_execute <- function(con, sql, params = list()) {
  sql <- .prep_sql(con, sql)
  if (length(params)) DBI::dbExecute(con, sql, params = unname(params))
  else DBI::dbExecute(con, sql)
}

# Insert one row from a named list and return the new primary key
db_insert <- function(con, table, values, id_col) {
  stopifnot(table %in% DB_TABLES)                          # whitelist table names
  stopifnot(all(grepl("^[a-z_]+$", names(values))))       # safe column names
  cols <- paste(names(values), collapse = ", ")
  ph   <- paste(rep("?", length(values)), collapse = ", ")
  sql  <- sprintf("INSERT INTO %s (%s) VALUES (%s)", table, cols, ph)
  if (is_postgres(con)) {
    res <- db_query(con, paste(sql, "RETURNING", id_col), values)
    return(res[[1]][1])
  }
  db_execute(con, sql, values)
  db_query(con, "SELECT last_insert_rowid() AS id")$id[1]
}

DB_TABLES <- c("users", "students", "uploaded_datasets", "academic_records",
               "analysis_history", "predictions", "activity_log",
               "attendance_subjects", "recommendation_history", "twin_scenarios")

# ---- Schema creation -----------------------------------------------------
db_init <- function(con, schema_dir = "database") {
  file <- if (is_postgres(con)) "schema_postgres.sql" else "schema.sql"
  sql  <- paste(readLines(file.path(schema_dir, file), warn = FALSE), collapse = "\n")
  sql  <- gsub("--[^\n]*", "", sql)                 # strip comments
  stmts <- trimws(strsplit(sql, ";")[[1]])
  # Upgrade older databases: add the StudySense columns if they are missing
  if (!is_postgres(con)) {
    cols <- DBI::dbGetQuery(con, "PRAGMA table_info(academic_records)")$name
    if (length(cols) && !"semester" %in% cols)
      DBI::dbExecute(con, "ALTER TABLE academic_records ADD COLUMN semester INTEGER")
    if (length(cols) && !"study_days" %in% cols)
      DBI::dbExecute(con, "ALTER TABLE academic_records ADD COLUMN study_days REAL")
  }
  for (s in stmts[nzchar(stmts)]) DBI::dbExecute(con, s)
  invisible(TRUE)
}

now_text <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")

# ---- Activity log ----------------------------------------------------------
log_activity <- function(con, user_id, action, details = NA_character_) {
  try(db_execute(con,
    "INSERT INTO activity_log (user_id, action, details, created_at) VALUES (?, ?, ?, ?)",
    list(if (is.null(user_id)) NA_integer_ else as.integer(user_id),
         action, as.character(details), now_text())), silent = TRUE)
}

save_analysis <- function(con, user_id, type, summary_list, dataset_id = NA_integer_) {
  db_execute(con,
    "INSERT INTO analysis_history (user_id, dataset_id, analysis_type, summary, created_at)
     VALUES (?, ?, ?, ?, ?)",
    list(as.integer(user_id), as.integer(dataset_id), type,
         as.character(jsonlite::toJSON(summary_list, auto_unbox = TRUE, digits = 4)),
         now_text()))
}

# ---- Students & academic records (CRUD) --------------------------------------

# Full analysis dataset: one row per academic record, with student info.
# Column names match the CSV format (Student_ID, Study_Hours, ...).
get_analysis_data <- function(con, dataset_id = NULL, student_id = NULL, latest_only = FALSE) {
  sql <- "SELECT r.record_id, s.student_id AS Student_ID, s.full_name AS Name,
                 s.gender AS Gender, s.department AS Department,
                 r.study_hours AS Study_Hours, r.attendance AS Attendance,
                 r.sleep_hours AS Sleep_Hours,
                 r.assignment_completion AS Assignment_Completion,
                 r.previous_scores AS Previous_Scores,
                 r.academic_performance AS Academic_Performance,
                 r.semester AS Semester, r.study_days AS Study_Days,
                 r.dataset_id, r.recorded_at
          FROM academic_records r JOIN students s ON s.student_id = r.student_id
          WHERE 1 = 1"
  params <- list()
  if (!is.null(dataset_id) && !is.na(dataset_id)) {
    sql <- paste(sql, "AND r.dataset_id = ?"); params <- c(params, as.integer(dataset_id))
  }
  if (!is.null(student_id)) {
    sql <- paste(sql, "AND r.student_id = ?"); params <- c(params, student_id)
  }
  d <- db_query(con, paste(sql, "ORDER BY r.record_id"), params)
  if (latest_only && nrow(d)) d <- latest_records(d)
  d
}

# Keep each student's most recent record: highest semester, then newest
# record_id. A record without a semester counts as the current one.
latest_records <- function(d) {
  sem <- ifelse(is.na(d$Semester), 99, d$Semester)
  d <- d[order(d$Student_ID, sem, d$record_id), ]
  d <- d[!duplicated(d$Student_ID, fromLast = TRUE), ]
  rownames(d) <- NULL
  d
}

get_students <- function(con) {
  db_query(con,
    "SELECT s.student_id, s.full_name, s.gender, s.department, s.semester,
            COUNT(r.record_id) AS n_records,
            ROUND(AVG(r.academic_performance), 1) AS avg_score,
            ROUND(AVG(r.study_hours), 2) AS avg_study_hours,
            CASE WHEN s.user_id IS NULL THEN 'No' ELSE 'Yes' END AS has_account
     FROM students s LEFT JOIN academic_records r ON r.student_id = s.student_id
     GROUP BY s.student_id, s.full_name, s.gender, s.department, s.semester, s.user_id
     ORDER BY s.student_id")
}

get_student <- function(con, student_id) {
  db_query(con, "SELECT * FROM students WHERE student_id = ?", list(student_id))
}

student_exists <- function(con, student_id) nrow(get_student(con, student_id)) > 0

add_student <- function(con, student_id, full_name, gender, department = NA, semester = NA) {
  db_execute(con,
    "INSERT INTO students (student_id, full_name, gender, department, semester, created_at)
     VALUES (?, ?, ?, ?, ?, ?)",
    list(student_id, full_name, gender, as.character(department),
         as.integer(semester), now_text()))
}

update_student <- function(con, student_id, full_name, gender, department, semester) {
  db_execute(con,
    "UPDATE students SET full_name = ?, gender = ?, department = ?, semester = ?
     WHERE student_id = ?",
    list(full_name, gender, as.character(department), as.integer(semester), student_id))
}

delete_student <- function(con, student_id) {
  # academic_records are deleted automatically (ON DELETE CASCADE)
  db_execute(con, "DELETE FROM academic_records WHERE student_id = ?", list(student_id))
  db_execute(con, "DELETE FROM students WHERE student_id = ?", list(student_id))
}

add_record <- function(con, student_id, rec, dataset_id = NA_integer_) {
  opt <- function(x, as_fun) if (is.null(x) || length(x) == 0 || is.na(x)) as_fun(NA) else as_fun(x)
  db_execute(con,
    "INSERT INTO academic_records (student_id, dataset_id, study_hours, attendance,
       sleep_hours, assignment_completion, previous_scores, academic_performance,
       semester, study_days, recorded_at)
     VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    list(student_id, as.integer(dataset_id), rec$Study_Hours, rec$Attendance,
         rec$Sleep_Hours, rec$Assignment_Completion, rec$Previous_Scores,
         rec$Academic_Performance, opt(rec$Semester, as.integer),
         opt(rec$Study_Days, as.numeric), now_text()))
}

update_record <- function(con, record_id, rec) {
  db_execute(con,
    "UPDATE academic_records SET study_hours = ?, attendance = ?, sleep_hours = ?,
       assignment_completion = ?, previous_scores = ?, academic_performance = ?
     WHERE record_id = ?",
    list(rec$Study_Hours, rec$Attendance, rec$Sleep_Hours, rec$Assignment_Completion,
         rec$Previous_Scores, rec$Academic_Performance, as.integer(record_id)))
}

delete_record <- function(con, record_id) {
  db_execute(con, "DELETE FROM academic_records WHERE record_id = ?", list(as.integer(record_id)))
}

# Import a CLEANED data frame (CSV column names) into the database
# inside a transaction: either everything is saved or nothing is.
import_dataset_to_db <- function(con, df, file_name, user_id, stats, is_synthetic = FALSE) {
  DBI::dbWithTransaction(con, {
    ds_id <- db_insert(con, "uploaded_datasets", list(
      file_name = file_name, uploaded_by = as.integer(user_id),
      n_rows = stats$n_rows, n_cols = stats$n_cols,
      n_missing = stats$n_missing, n_duplicates = stats$n_duplicates,
      is_cleaned = 1L, is_synthetic = as.integer(is_synthetic),
      uploaded_at = now_text()), "dataset_id")
    for (i in seq_len(nrow(df))) {
      row <- df[i, ]
      sid <- as.character(row$Student_ID)
      if (!student_exists(con, sid)) {
        nm <- if ("Name" %in% names(df) && !is.na(row$Name) && nzchar(row$Name))
                as.character(row$Name) else paste("Student", sid)
        add_student(con, sid, nm, as.character(row$Gender))
      }
      add_record(con, sid, row, ds_id)
    }
    ds_id
  })
}

get_datasets <- function(con) {
  db_query(con,
    "SELECT d.dataset_id, d.file_name, u.full_name AS uploaded_by, d.n_rows, d.n_cols,
            d.n_missing, d.n_duplicates,
            CASE WHEN d.is_synthetic = 1 THEN 'Synthetic' ELSE 'Uploaded' END AS source,
            (SELECT COUNT(*) FROM academic_records r WHERE r.dataset_id = d.dataset_id) AS records_in_db,
            d.uploaded_at
     FROM uploaded_datasets d LEFT JOIN users u ON u.user_id = d.uploaded_by
     ORDER BY d.dataset_id DESC")
}

delete_dataset <- function(con, dataset_id, delete_records = TRUE) {
  DBI::dbWithTransaction(con, {
    if (delete_records)
      db_execute(con, "DELETE FROM academic_records WHERE dataset_id = ?", list(as.integer(dataset_id)))
    db_execute(con, "DELETE FROM uploaded_datasets WHERE dataset_id = ?", list(as.integer(dataset_id)))
    # remove students left without any record and without a login account
    db_execute(con, "DELETE FROM students WHERE user_id IS NULL AND student_id NOT IN
                     (SELECT DISTINCT student_id FROM academic_records)")
  })
}

get_table_counts <- function(con) {
  data.frame(table = DB_TABLES,
             rows = vapply(DB_TABLES, function(t)
               as.integer(db_query(con, paste0("SELECT COUNT(*) AS n FROM ", t))$n), integer(1)),
             row.names = NULL)
}
