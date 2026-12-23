# =====================================================================
# R/bootstrap.R  -  First-run setup and demo accounts
# Runs every time the app starts:
#   1. creates the tables (if missing)
#   2. loads the synthetic sample dataset if there are no records yet
#   3. creates any demo account that does not exist yet
# =====================================================================

# Five demo accounts: 1 admin, 2 teachers, 2 students.
# Student accounts are linked to a student record so they see their own data.
# Passwords come from environment variables (.Renviron); the defaults are
# for local demos only - change them before deployment.
demo_accounts <- function() {
  admin_pw   <- Sys.getenv("ADMIN_PASSWORD",   "Admin@123")
  teacher_pw <- Sys.getenv("TEACHER_PASSWORD", "Teacher@123")
  student_pw <- Sys.getenv("STUDENT_PASSWORD", "Student@123")
  data.frame(
    full_name  = c("System Administrator", "Prof. Ananya Sharma", "Prof. Rahul Verma", NA, NA),
    email      = c("admin@studyscope.edu", "teacher1@studyscope.edu", "teacher2@studyscope.edu",
                   "student1@studyscope.edu", "student2@studyscope.edu"),
    password   = c(admin_pw, teacher_pw, teacher_pw, student_pw, student_pw),
    role       = c("admin", "teacher", "teacher", "student", "student"),
    student_id = c(NA, NA, NA, "STU001", "STU002"),
    stringsAsFactors = FALSE)
}

ensure_demo_accounts <- function(con) {
  acc <- demo_accounts()
  for (i in seq_len(nrow(acc))) {
    a <- acc[i, ]
    if (nrow(get_user_by_email(con, a$email)) > 0) next          # already exists
    sid <- NULL; name <- a$full_name
    if (!is.na(a$student_id)) {
      st <- get_student(con, a$student_id)
      if (nrow(st) == 1 && is.na(st$user_id[1])) {                 # link only to a free record
        sid <- a$student_id; name <- st$full_name[1]
      } else if (is.na(name)) name <- paste("Demo Student", i - 3)
    }
    res <- register_user(con, name, a$email, a$password, a$role, student_id = sid)
    if (!isTRUE(res$ok)) warning("Demo account ", a$email, ": ", res$message)
  }
  invisible(TRUE)
}

bootstrap_database <- function(con, sample_file = "data/sample_students.csv") {
  db_init(con)
  n_records <- db_query(con, "SELECT COUNT(*) AS n FROM academic_records")$n
  n_users   <- db_query(con, "SELECT COUNT(*) AS n FROM users")$n

  if (n_users == 0 && n_records == 0 && file.exists(sample_file)) {
    message("Empty database: loading the synthetic sample datasets...")
    for (f in c(sample_file, "data/sample_history.csv")) {
      if (!file.exists(f)) next
      raw <- read_dataset(f, basename(f))
      cl  <- clean_dataset(raw)
      import_dataset_to_db(con, cl$data, paste(basename(f), "(SYNTHETIC)"),
                           NA_integer_, profile_dataset(raw), is_synthetic = TRUE)
    }
  }
  # Subject-wise attendance for the 75% tracker (only if none recorded yet)
  att_file <- "data/sample_attendance.csv"
  if (file.exists(att_file) && db_query(con, "SELECT COUNT(*) AS n FROM attendance_subjects")$n == 0)
    import_attendance(con, utils::read.csv(att_file, stringsAsFactors = FALSE))
  ensure_demo_accounts(con)
  # Credit the synthetic sample dataset to the administrator
  db_execute(con, "UPDATE uploaded_datasets SET uploaded_by =
                     (SELECT MIN(user_id) FROM users WHERE role = 'admin')
                   WHERE uploaded_by IS NULL AND is_synthetic = 1")
  invisible(TRUE)
}
