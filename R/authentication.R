# =====================================================================
# R/authentication.R  -  Module A: Authentication & authorization
# Passwords are hashed with sodium::password_store() (Argon2id + salt).
# The plain-text password is never stored or logged.
# =====================================================================

hash_password <- function(password) sodium::password_store(password)

verify_password <- function(hash, password) {
  isTRUE(tryCatch(sodium::password_verify(hash, password), error = function(e) FALSE))
}

# Returns a character vector of problems (empty = password is OK)
password_problems <- function(password, min_len = APP_CONFIG$min_password_length) {
  p <- character(0)
  if (is.null(password) || nchar(password) < min_len)
    p <- c(p, sprintf("at least %d characters", min_len))
  if (!grepl("[A-Za-z]", password)) p <- c(p, "at least one letter")
  if (!grepl("[0-9]", password))    p <- c(p, "at least one number")
  p
}

normalise_email <- function(email) tolower(trimws(email))

get_user_by_email <- function(con, email) {
  db_query(con, "SELECT * FROM users WHERE email = ?", list(normalise_email(email)))
}

get_user_by_id <- function(con, user_id) {
  db_query(con, "SELECT user_id, full_name, email, role, is_active, created_at, last_login
                 FROM users WHERE user_id = ?", list(as.integer(user_id)))
}

# Register a new account. Returns list(ok, message, user_id)
register_user <- function(con, full_name, email, password, role = "student",
                          student_id = NULL) {
  full_name <- trimws(full_name); email <- normalise_email(email)
  if (!nzchar(full_name) || nchar(full_name) > 100)
    return(list(ok = FALSE, message = "Please enter your full name (max 100 characters)."))
  if (!is_valid_email(email))
    return(list(ok = FALSE, message = "Please enter a valid email address."))
  probs <- password_problems(password)
  if (length(probs))
    return(list(ok = FALSE, message = paste0("Password needs ", paste(probs, collapse = ", "), ".")))
  if (!role %in% c("admin", "teacher", "student"))
    return(list(ok = FALSE, message = "Invalid role."))
  if (nrow(get_user_by_email(con, email)) > 0)
    return(list(ok = FALSE, message = "An account with this email already exists."))

  # Optional link to a student record (only if that record has no account yet)
  if (!is.null(student_id) && nzchar(trimws(student_id))) {
    st <- get_student(con, trimws(student_id))
    if (nrow(st) == 0)
      return(list(ok = FALSE, message = "Student ID not found. Leave it empty or ask your teacher."))
    if (!is.na(st$user_id[1]))
      return(list(ok = FALSE, message = "This Student ID is already linked to another account."))
  }

  uid <- db_insert(con, "users", list(
    full_name = full_name, email = email, password_hash = hash_password(password),
    role = role, is_active = 1L, created_at = now_text()), "user_id")

  if (!is.null(student_id) && nzchar(trimws(student_id)))
    db_execute(con, "UPDATE students SET user_id = ? WHERE student_id = ?",
               list(as.integer(uid), trimws(student_id)))
  log_activity(con, uid, "REGISTER", paste("role:", role))
  list(ok = TRUE, message = "Account created. You can now log in.", user_id = uid)
}

# Check email + password. Returns list(ok, message, user)
login_user <- function(con, email, password) {
  generic <- "Invalid email or password."         # never reveal which part was wrong
  if (!nzchar(trimws(email)) || !nzchar(password))
    return(list(ok = FALSE, message = "Please enter email and password."))
  u <- get_user_by_email(con, email)
  if (nrow(u) == 0 || !verify_password(u$password_hash[1], password)) {
    log_activity(con, if (nrow(u)) u$user_id[1] else NULL, "LOGIN_FAILED", normalise_email(email))
    return(list(ok = FALSE, message = generic))
  }
  if (u$is_active[1] != 1)
    return(list(ok = FALSE, message = "This account is deactivated. Contact the administrator."))
  db_execute(con, "UPDATE users SET last_login = ? WHERE user_id = ?",
             list(now_text(), as.integer(u$user_id[1])))
  log_activity(con, u$user_id[1], "LOGIN")
  user <- as.list(u[1, c("user_id", "full_name", "email", "role")])
  st <- db_query(con, "SELECT student_id FROM students WHERE user_id = ?", list(as.integer(user$user_id)))
  user$student_id <- if (nrow(st)) st$student_id[1] else NA_character_
  list(ok = TRUE, message = "Welcome!", user = user)
}

change_password <- function(con, user_id, current, new_password) {
  u <- db_query(con, "SELECT password_hash FROM users WHERE user_id = ?", list(as.integer(user_id)))
  if (nrow(u) == 0 || !verify_password(u$password_hash[1], current))
    return(list(ok = FALSE, message = "Current password is incorrect."))
  probs <- password_problems(new_password)
  if (length(probs))
    return(list(ok = FALSE, message = paste0("New password needs ", paste(probs, collapse = ", "), ".")))
  db_execute(con, "UPDATE users SET password_hash = ? WHERE user_id = ?",
             list(hash_password(new_password), as.integer(user_id)))
  log_activity(con, user_id, "PASSWORD_CHANGED")
  list(ok = TRUE, message = "Password updated.")
}

admin_reset_password <- function(con, admin_id, user_id, new_password) {
  probs <- password_problems(new_password)
  if (length(probs)) return(list(ok = FALSE, message = paste("Password needs", paste(probs, collapse = ", "))))
  db_execute(con, "UPDATE users SET password_hash = ? WHERE user_id = ?",
             list(hash_password(new_password), as.integer(user_id)))
  log_activity(con, admin_id, "ADMIN_RESET_PASSWORD", paste("user_id:", user_id))
  list(ok = TRUE, message = "Password reset.")
}

update_profile <- function(con, user_id, full_name, email) {
  email <- normalise_email(email)
  if (!nzchar(trimws(full_name))) return(list(ok = FALSE, message = "Name cannot be empty."))
  if (!is_valid_email(email)) return(list(ok = FALSE, message = "Invalid email."))
  other <- db_query(con, "SELECT user_id FROM users WHERE email = ? AND user_id <> ?",
                    list(email, as.integer(user_id)))
  if (nrow(other)) return(list(ok = FALSE, message = "Email already used by another account."))
  db_execute(con, "UPDATE users SET full_name = ?, email = ? WHERE user_id = ?",
             list(trimws(full_name), email, as.integer(user_id)))
  log_activity(con, user_id, "PROFILE_UPDATED")
  list(ok = TRUE, message = "Profile updated.")
}

# ---- Authorization ------------------------------------------------------
can_access <- function(user, page) {
  !is.null(user) && page %in% ROLE_PAGES[[user$role]]
}

# Use inside server code: stops the reactive if the user lacks permission.
require_role <- function(user, roles) {
  shiny::req(!is.null(user), user$role %in% roles)
}

# Session-level brute-force protection -------------------------------------
new_login_guard <- function() {
  env <- new.env(); env$fails <- 0; env$locked_until <- Sys.time() - 1
  env
}
guard_locked <- function(g) Sys.time() < g$locked_until
guard_fail <- function(g) {
  g$fails <- g$fails + 1
  if (g$fails >= APP_CONFIG$max_login_attempts) {
    g$locked_until <- Sys.time() + APP_CONFIG$lockout_seconds; g$fails <- 0
  }
}
guard_reset <- function(g) g$fails <- 0
