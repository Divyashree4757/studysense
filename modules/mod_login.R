# =====================================================================
# modules/mod_login.R  -  Page 2: Login and registration
# =====================================================================

mod_login_ui <- function(id, mode = "login") {
  ns <- shiny::NS(id)
  login_form <- shiny::div(
    shiny::h3("Welcome back"), shiny::p(class = "text-muted", "Log in to continue"),
    shiny::textInput(ns("email"), "Email", placeholder = "you@college.edu", width = "100%"),
    shiny::passwordInput(ns("password"), "Password", width = "100%"),
    shiny::actionButton(ns("login_btn"), "Login", icon = shiny::icon("right-to-bracket"), class = "btn-primary w-100"),
    shiny::div(class = "auth-msg", shiny::uiOutput(ns("login_msg"))),
    shiny::p(class = "mt-3 text-center", "No account? ",
             shiny::actionLink(ns("to_register"), "Create one")),
    if (APP_CONFIG$demo_mode) demo_login_box(ns))

  reg_form <- shiny::div(
    shiny::h3("Create account"), shiny::p(class = "text-muted", "New accounts get the Student role. An administrator can change roles."),
    shiny::textInput(ns("r_name"), "Full name", width = "100%"),
    shiny::textInput(ns("r_email"), "Email", width = "100%"),
    shiny::passwordInput(ns("r_password"), "Password (8+ characters, letters and numbers)", width = "100%"),
    shiny::passwordInput(ns("r_confirm"), "Confirm password", width = "100%"),
    shiny::textInput(ns("r_student_id"), "Student ID (optional, links your academic records)", width = "100%"),
    shiny::actionButton(ns("register_btn"), "Register", icon = shiny::icon("user-plus"), class = "btn-primary w-100"),
    shiny::div(class = "auth-msg", shiny::uiOutput(ns("reg_msg"))),
    shiny::p(class = "mt-3 text-center", "Already registered? ", shiny::actionLink(ns("to_login"), "Log in")))

  shiny::div(class = "auth-wrap",
    shiny::div(class = "auth-card",
      shiny::div(class = "auth-brand", shiny::img(src = "images/logo.svg", height = 40),
                 shiny::span(APP_CONFIG$app_short)),
      if (mode == "login") login_form else reg_form,
      shiny::actionLink(ns("back_home"), shiny::tagList(shiny::icon("arrow-left"), " Back to home"),
                        class = "d-block text-center mt-3 small")))
}

# One-click demo login buttons (shown only when DEMO_MODE is on)
DEMO_BUTTONS <- data.frame(
  key   = c("admin", "teacher1", "teacher2", "student1", "student2"),
  label = c("Admin", "Teacher 1", "Teacher 2", "Student 1", "Student 2"),
  icon  = c("user-shield", "chalkboard-user", "chalkboard-user", "user-graduate", "user-graduate"),
  css   = c("demo-admin", "demo-teacher", "demo-teacher", "demo-student", "demo-student"),
  stringsAsFactors = FALSE)

demo_login_box <- function(ns) {
  acc <- demo_accounts()
  shiny::div(class = "demo-box",
    shiny::div(class = "demo-title", shiny::icon("bolt"), " Quick demo login - click an account"),
    shiny::div(class = "demo-grid", lapply(seq_len(nrow(DEMO_BUTTONS)), function(i) {
      b <- DEMO_BUTTONS[i, ]
      shiny::actionButton(ns(paste0("demo_", b$key)), class = paste("demo-btn", b$css),
        shiny::tagList(shiny::icon(b$icon), shiny::span(class = "demo-label", b$label),
                       shiny::span(class = "demo-email", acc$email[i])))
    })),
    shiny::div(class = "demo-pw", "Passwords: Admin@123 | Teacher@123 | Student@123"))
}

# Returns list(user = reactive user, nav = reactive page request)
mod_login_server <- function(id, con) {
  shiny::moduleServer(id, function(input, output, session) {
    guard <- new_login_guard()
    user <- shiny::reactiveVal(NULL)
    nav  <- shiny::reactiveVal(NULL)
    msg  <- function(text, ok = FALSE) shiny::div(class = if (ok) "text-success" else "text-danger", text)

    shiny::observeEvent(input$login_btn, {
      if (guard_locked(guard)) {
        output$login_msg <- shiny::renderUI(msg(sprintf("Too many failed attempts. Try again in %d seconds.",
                                ceiling(as.numeric(difftime(guard$locked_until, Sys.time(), units = "secs"))))))
        return()
      }
      res <- safely_run(login_user(con, input$email %||% "", input$password %||% ""), "Login failed")
      if (is.null(res)) return()
      if (isTRUE(res$ok)) {
        guard_reset(guard)
        shiny::updateTextInput(session, "password", value = "")
        user(res$user)
      } else {
        guard_fail(guard)
        output$login_msg <- shiny::renderUI(msg(res$message))
      }
    })

    # One-click demo logins: same secure login_user() check as the form
    lapply(seq_len(nrow(DEMO_BUTTONS)), function(i) {
      shiny::observeEvent(input[[paste0("demo_", DEMO_BUTTONS$key[i])]], {
        if (!isTRUE(APP_CONFIG$demo_mode)) return()
        acc <- demo_accounts()[i, ]
        res <- safely_run(login_user(con, acc$email, acc$password), "Login failed")
        if (is.null(res)) return()
        if (isTRUE(res$ok)) user(res$user)
        else output$login_msg <- shiny::renderUI(msg(paste(res$message,
               "The demo account may have a changed password - use the form above.")))
      }, ignoreInit = TRUE)
    })

    shiny::observeEvent(input$register_btn, {
      if (!identical(input$r_password, input$r_confirm)) {
        output$reg_msg <- shiny::renderUI(msg("Passwords do not match.")); return()
      }
      res <- safely_run(register_user(con, sanitize_text(input$r_name, 100), input$r_email, input$r_password,
                                      role = "student", student_id = input$r_student_id), "Registration failed")
      if (is.null(res)) return()
      output$reg_msg <- shiny::renderUI(msg(res$message, res$ok))
      if (isTRUE(res$ok)) notify("Account created - please log in.")
    })

    shiny::observeEvent(input$to_register, nav(list(page = "register", t = Sys.time())))
    shiny::observeEvent(input$to_login,    nav(list(page = "login", t = Sys.time())))
    shiny::observeEvent(input$back_home,   nav(list(page = "landing", t = Sys.time())))

    # Pressing Enter in the password box submits the form (see www/js/script.js)
    list(user = user, nav = nav)
  })
}
