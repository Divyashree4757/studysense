# =====================================================================
# tests/testthat/test-backend.R
# Run all tests from the project folder in the RStudio Console:
#   testthat::test_dir("tests/testthat")
# =====================================================================

library(testthat)
root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
old <- setwd(root)
source("config/app_config.R")
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

# Use a temporary database so tests never touch database/app.sqlite
con <- db_connect(modifyList(APP_CONFIG, list(sqlite_path = tempfile(fileext = ".sqlite"))))
bootstrap_database(con)
df <- get_analysis_data(con, latest_only = TRUE)   # latest record per student

# ---------------- Database ----------------
test_that("DB-01 bootstrap creates all tables with demo data", {
  counts <- get_table_counts(con)
  expect_setequal(counts$table, DB_TABLES)
  expect_equal(counts$rows[counts$table == "users"], 5)
  expect_equal(counts$rows[counts$table == "academic_records"], 750)   # 150 students x 5 semesters
})
test_that("DB-02 CRUD on students works", {
  add_student(con, "TST001", "Test Student", "Female", "ISE", 5)
  expect_true(student_exists(con, "TST001"))
  update_student(con, "TST001", "Renamed", "Female", "ISE", 6)
  expect_equal(get_student(con, "TST001")$full_name, "Renamed")
  delete_student(con, "TST001")
  expect_false(student_exists(con, "TST001"))
})
test_that("DB-03 CHECK constraint rejects impossible values", {
  add_student(con, "TST002", "X", "Male")
  bad <- list(Study_Hours = 30, Attendance = 80, Sleep_Hours = 7, Assignment_Completion = 80,
              Previous_Scores = 60, Academic_Performance = 60)
  expect_error(add_record(con, "TST002", bad))
  delete_student(con, "TST002")
})

test_that("DB-04 demo accounts: 1 admin, 2 teachers, 2 linked students", {
  roles <- db_query(con, "SELECT role, COUNT(*) AS n FROM users GROUP BY role")
  expect_equal(roles$n[roles$role == "admin"], 1)
  expect_equal(roles$n[roles$role == "teacher"], 2)
  expect_equal(roles$n[roles$role == "student"], 2)
  expect_equal(login_user(con, "student1@studyscope.edu", "Student@123")$user$student_id, "STU001")
  expect_equal(login_user(con, "student2@studyscope.edu", "Student@123")$user$student_id, "STU002")
  ensure_demo_accounts(con)                                  # running again adds no duplicates
  expect_equal(db_query(con, "SELECT COUNT(*) AS n FROM users")$n, 5)
})

# ---------------- Security ----------------
test_that("SEC-01 passwords are hashed, never stored in plain text", {
  u <- get_user_by_email(con, "admin@studyscope.edu")
  expect_false(u$password_hash == "Admin@123")
  expect_true(verify_password(u$password_hash, "Admin@123"))
  expect_false(verify_password(u$password_hash, "wrong"))
})
test_that("SEC-02 login accepts correct and rejects wrong credentials", {
  expect_true(login_user(con, "teacher1@studyscope.edu", "Teacher@123")$ok)
  r <- login_user(con, "teacher1@studyscope.edu", "nope")
  expect_false(r$ok); expect_equal(r$message, "Invalid email or password.")
})
test_that("SEC-03 SQL injection text is treated as plain data", {
  r <- login_user(con, "' OR '1'='1", "' OR '1'='1")
  expect_false(r$ok)
  expect_equal(nrow(get_user_by_email(con, "x' OR 1=1 --")), 0)
})
test_that("SEC-04 weak passwords and duplicate emails are rejected", {
  expect_false(register_user(con, "A", "a@b.com", "short")$ok)
  expect_false(register_user(con, "A", "admin@studyscope.edu", "Valid1234")$ok)
  expect_false(register_user(con, "A", "not-an-email", "Valid1234")$ok)
})
test_that("SEC-05 role permissions", {
  expect_true(can_access(list(role = "admin"), "admin"))
  expect_false(can_access(list(role = "teacher"), "admin"))
  expect_false(can_access(list(role = "student"), "students"))
  expect_true(can_access(list(role = "student"), "prediction"))
})
test_that("SEC-06 upload validation blocks bad files", {
  expect_length(validate_upload_file("data.csv", 1000), 0)
  expect_gt(length(validate_upload_file("virus.exe", 1000)), 0)
  expect_gt(length(validate_upload_file("big.csv", 10 * 1024^2)), 0)
})

# ---------------- Import & cleaning ----------------
test_that("DATA-01 raw sample is read and validated", {
  raw <- read_dataset("data/sample_students_raw.csv", "sample_students_raw.csv")
  expect_true(validate_columns(raw)$ok)
  expect_equal(profile_dataset(raw)$n_duplicates, 5)
})
test_that("DATA-02 cleaning removes duplicates and invalid values", {
  raw <- read_dataset("data/sample_students_raw.csv", "sample_students_raw.csv")
  cl <- clean_dataset(raw)
  expect_equal(sum(duplicated(cl$data)), 0)
  for (col in names(NUMERIC_RANGES)) {
    expect_false(anyNA(cl$data[[col]]))
    expect_true(all(cl$data[[col]] >= NUMERIC_RANGES[[col]][1] & cl$data[[col]] <= NUMERIC_RANGES[[col]][2]))
  }
  expect_true(all(cl$data$Gender %in% VALID_GENDERS))
})
test_that("DATA-03 column aliases are standardised", {
  d <- standardise_columns(data.frame(student_id = 1, hours_studied = 2, exam_score = 3))
  expect_equal(names(d), c("Student_ID", "Study_Hours", "Academic_Performance"))
})

# ---------------- Statistics ----------------
test_that("STAT-01 descriptive statistics match base R", {
  ds <- descriptive_stats(df)
  expect_equal(ds$Mean[1], mean(df$Study_Hours))
  expect_equal(ds$SD[6], sd(df$Academic_Performance))
})
test_that("STAT-02 correlation equals cor()", {
  ct <- correlation_with_target(df)
  expect_equal(ct$Coefficient[1], round(cor(df$Study_Hours, df$Academic_Performance), 4))
  expect_equal(correlation_strength(c(0.05, 0.2, 0.4, 0.6, 0.8)),
               c("Negligible", "Weak", "Moderate", "Strong", "Very strong"))
})
test_that("STAT-03 hypothesis test decision follows the p-value", {
  h <- hypothesis_test_study_hours(df)
  expect_equal(h$decision, if (h$p_value < 0.05) "Reject H0" else "Fail to reject H0")
  set.seed(1); noise <- data.frame(Study_Hours = runif(60), Academic_Performance = runif(60))
  expect_equal(hypothesis_test_study_hours(noise)$decision, "Fail to reject H0")
})
test_that("STAT-04 regression R-squared is between 0 and 1", {
  s <- regression_summary(fit_multiple_regression(df))
  expect_true(s$r_squared > 0 && s$r_squared < 1)
  expect_lte(s$adj_r_squared, s$r_squared)
})

# ---------------- Prediction ----------------
test_that("PRED-01 models train and give scores in 0-100", {
  m <- train_models(df)
  expect_equal(nrow(m$metrics), 2)
  p <- predict_score(m, list(Study_Hours = 5, Attendance = 85, Sleep_Hours = 7,
                             Assignment_Completion = 80, Previous_Scores = 70))
  expect_true(p$linear >= 0 && p$linear <= 100)
  expect_true(p$random_forest >= 0 && p$random_forest <= 100)
})
test_that("PRED-02 too little data gives a clear error", {
  expect_error(train_models(df[1:10, ]), "At least")
})
test_that("PRED-03 metric formulas are correct", {
  m <- regression_metrics(c(1, 2, 3), c(1, 2, 4))
  expect_equal(unname(m["MAE"]), 1 / 3); expect_equal(unname(m["RMSE"]), sqrt(1 / 3))
})

# ---------------- Reports ----------------
test_that("RPT-01 every report type builds as PDF and Excel", {
  for (t in REPORT_TYPES) {
    f <- tempfile(fileext = ".pdf"); write_pdf_report(df, t, f, "Test", student_id = "STU001")
    expect_gt(file.size(f), 1000)
  }
  f <- tempfile(fileext = ".xlsx"); write_excel_report(report_tables(df, "full"), f)
  expect_gt(file.size(f), 1000)
})

DBI::dbDisconnect(con)
setwd(old)
