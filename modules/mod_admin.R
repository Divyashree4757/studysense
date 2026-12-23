# =====================================================================
# modules/mod_admin.R  -  Page 14: Admin panel (administrators only)
# =====================================================================

mod_admin_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_header("Admin Panel", "Users, permissions, data and system activity", "user-shield"),
    shiny::uiOutput(ns("db_kpis")),
    bslib::navset_card_underline(
      bslib::nav_panel("Users",
        shiny::div(class = "d-flex flex-wrap gap-2 my-2",
          shiny::actionButton(ns("add_user"), "Add user", icon = shiny::icon("user-plus"), class = "btn-primary btn-sm"),
          shiny::actionButton(ns("change_role"), "Change role", icon = shiny::icon("user-tag"), class = "btn-outline-primary btn-sm"),
          shiny::actionButton(ns("toggle"), "Activate / deactivate", icon = shiny::icon("power-off"), class = "btn-outline-warning btn-sm"),
          shiny::actionButton(ns("link_student"), "Link to student ID", icon = shiny::icon("link"), class = "btn-outline-primary btn-sm"),
          shiny::actionButton(ns("reset_pw"), "Reset password", icon = shiny::icon("key"), class = "btn-outline-secondary btn-sm"),
          shiny::actionButton(ns("delete_user"), "Delete user", icon = shiny::icon("trash"), class = "btn-outline-danger btn-sm")),
        DT::DTOutput(ns("users"))),
      bslib::nav_panel("Access permissions", shiny::p(class = "small text-muted mt-2", "Pages each role can open (defined in config/app_config.R and enforced on the server)."),
                       DT::DTOutput(ns("perms"))),
      bslib::nav_panel("Datasets", DT::DTOutput(ns("datasets"))),
      bslib::nav_panel("Student records", DT::DTOutput(ns("students"))),
      bslib::nav_panel("Analysis history", DT::DTOutput(ns("history"))),
      bslib::nav_panel("System activity", DT::DTOutput(ns("activity"))),
      bslib::nav_panel("Database", DT::DTOutput(ns("tables")), shiny::uiOutput(ns("db_info")))))
}

mod_admin_server <- function(id, con, user, db_version, bump) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    is_admin <- shiny::reactive(!is.null(user()) && user()$role == "admin")
    v <- shiny::reactiveVal(0); refresh <- function() { v(v() + 1); bump() }

    users <- shiny::reactive({
      shiny::req(is_admin()); v(); db_version()
      db_query(con, "SELECT u.user_id, u.full_name, u.email, u.role,
                            CASE WHEN u.is_active = 1 THEN 'Active' ELSE 'Disabled' END AS status,
                            s.student_id, u.created_at, u.last_login
                     FROM users u LEFT JOIN students s ON s.user_id = u.user_id ORDER BY u.user_id")
    })
    sel <- shiny::reactive({ i <- input$users_rows_selected; u <- users(); if (length(i)) u[i, ] else NULL })
    need_sel <- function() { if (is.null(sel())) { notify("Select a user first.", "warning"); FALSE } else TRUE }
    not_self <- function() { if (sel()$user_id == user()$user_id) { notify("You cannot do this to your own account.", "warning"); FALSE } else TRUE }

    output$db_kpis <- shiny::renderUI({
      shiny::req(is_admin()); v(); db_version()
      c <- get_table_counts(con); n <- stats::setNames(c$rows, c$table)
      shiny::div(class = "kpi-grid",
        kpi_card("Users", n[["users"]], "users", COLORS$navy), kpi_card("Students", n[["students"]], "user-graduate", COLORS$blue),
        kpi_card("Academic records", n[["academic_records"]], "table", COLORS$purple),
        kpi_card("Datasets", n[["uploaded_datasets"]], "database", COLORS$green),
        kpi_card("Predictions", n[["predictions"]], "brain", COLORS$amber),
        kpi_card("Log entries", n[["activity_log"]], "clock-rotate-left", COLORS$grey))
    })
    output$users <- DT::renderDT(dt_table(users(), 10))

    shiny::observeEvent(input$add_user, {
      shiny::req(is_admin())
      shiny::showModal(shiny::modalDialog(title = "Add user",
        shiny::textInput(ns("nu_name"), "Full name"), shiny::textInput(ns("nu_email"), "Email"),
        shiny::passwordInput(ns("nu_pw"), "Temporary password"),
        shiny::selectInput(ns("nu_role"), "Role", c("student", "teacher", "admin")),
        shiny::textInput(ns("nu_sid"), "Student ID to link (students only, optional)"),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("nu_save"), "Create", class = "btn-primary"))))
    })
    shiny::observeEvent(input$nu_save, {
      shiny::req(is_admin())
      res <- safely_run(register_user(con, sanitize_text(input$nu_name, 100), input$nu_email, input$nu_pw, input$nu_role,
                                      if (input$nu_role == "student") input$nu_sid else NULL), "Could not create user")
      if (is.null(res)) return()
      notify(res$message, if (res$ok) "message" else "error", 6)
      if (res$ok) { log_activity(con, user()$user_id, "ADMIN_ADD_USER", input$nu_email); shiny::removeModal(); refresh() }
    })
    shiny::observeEvent(input$change_role, {
      shiny::req(is_admin()); if (!need_sel() || !not_self()) return()
      shiny::showModal(shiny::modalDialog(title = paste("Change role:", sel()$full_name),
        shiny::selectInput(ns("new_role"), "Role", c("student", "teacher", "admin"), selected = sel()$role),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("role_save"), "Save", class = "btn-primary"))))
    })
    shiny::observeEvent(input$role_save, {
      shiny::req(is_admin(), sel(), input$new_role %in% c("student", "teacher", "admin"))
      db_execute(con, "UPDATE users SET role = ? WHERE user_id = ?", list(input$new_role, as.integer(sel()$user_id)))
      log_activity(con, user()$user_id, "ADMIN_CHANGE_ROLE", sprintf("user %s -> %s", sel()$user_id, input$new_role))
      shiny::removeModal(); refresh(); notify("Role updated. It applies at the user's next login.")
    })
    shiny::observeEvent(input$toggle, {
      shiny::req(is_admin()); if (!need_sel() || !not_self()) return()
      new <- if (sel()$status == "Active") 0L else 1L
      db_execute(con, "UPDATE users SET is_active = ? WHERE user_id = ?", list(new, as.integer(sel()$user_id)))
      log_activity(con, user()$user_id, if (new) "ADMIN_ACTIVATE" else "ADMIN_DEACTIVATE", sel()$user_id)
      refresh(); notify(if (new) "User activated." else "User deactivated.")
    })
    shiny::observeEvent(input$link_student, {
      shiny::req(is_admin()); if (!need_sel()) return()
      free <- db_query(con, "SELECT student_id FROM students WHERE user_id IS NULL ORDER BY student_id")$student_id
      shiny::showModal(shiny::modalDialog(title = paste("Link", sel()$full_name, "to a student record"),
        shiny::selectizeInput(ns("link_sid"), "Student ID (unlinked records only)", c("", free)),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("link_save"), "Link", class = "btn-primary"))))
    })
    shiny::observeEvent(input$link_save, {
      shiny::req(is_admin(), sel(), nzchar(input$link_sid))
      ok <- safely_run(DBI::dbWithTransaction(con, {
        db_execute(con, "UPDATE students SET user_id = NULL WHERE user_id = ?", list(as.integer(sel()$user_id)))
        db_execute(con, "UPDATE students SET user_id = ? WHERE student_id = ? AND user_id IS NULL",
                   list(as.integer(sel()$user_id), input$link_sid))
      }), "Link failed")
      if (!is.null(ok)) { log_activity(con, user()$user_id, "ADMIN_LINK_STUDENT", paste(sel()$user_id, input$link_sid))
                          shiny::removeModal(); refresh(); notify("Linked. Applies at next login.") }
    })
    shiny::observeEvent(input$reset_pw, {
      shiny::req(is_admin()); if (!need_sel()) return()
      shiny::showModal(shiny::modalDialog(title = paste("Reset password:", sel()$email),
        shiny::passwordInput(ns("rp_pw"), "New temporary password"),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("rp_save"), "Reset", class = "btn-primary"))))
    })
    shiny::observeEvent(input$rp_save, {
      shiny::req(is_admin(), sel())
      res <- admin_reset_password(con, user()$user_id, sel()$user_id, input$rp_pw)
      notify(res$message, if (res$ok) "message" else "error"); if (res$ok) shiny::removeModal()
    })
    shiny::observeEvent(input$delete_user, {
      shiny::req(is_admin()); if (!need_sel() || !not_self()) return()
      shiny::showModal(shiny::modalDialog(title = "Delete user?", sprintf("Delete the account of %s (%s)? Their student records are kept.",
                         sel()$full_name, sel()$email),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("del_confirm"), "Delete", class = "btn-danger"))))
    })
    shiny::observeEvent(input$del_confirm, {
      shiny::req(is_admin(), sel()); id <- as.integer(sel()$user_id)
      ok <- safely_run(DBI::dbWithTransaction(con, {
        db_execute(con, "UPDATE students SET user_id = NULL WHERE user_id = ?", list(id))
        db_execute(con, "DELETE FROM users WHERE user_id = ?", list(id))
      }), "Delete failed")
      if (!is.null(ok)) { log_activity(con, user()$user_id, "ADMIN_DELETE_USER", id); shiny::removeModal(); refresh(); notify("User deleted.") }
    })

    output$perms <- DT::renderDT({
      shiny::req(is_admin())
      pages <- unique(unlist(ROLE_PAGES))
      dt_table(data.frame(Page = tools::toTitleCase(pages),
        Admin = ifelse(pages %in% ROLE_PAGES$admin, "Yes", "-"),
        Teacher = ifelse(pages %in% ROLE_PAGES$teacher, "Yes", "-"),
        Student = ifelse(pages %in% ROLE_PAGES$student, "Yes", "-")), 20, dom = "t")
    })
    output$datasets <- DT::renderDT({ shiny::req(is_admin()); v(); db_version(); dt_table(get_datasets(con)) })
    output$students <- DT::renderDT({ shiny::req(is_admin()); v(); db_version(); dt_table(get_students(con)) })
    output$history <- DT::renderDT({
      shiny::req(is_admin()); v(); db_version()
      dt_table(db_query(con, "SELECT h.analysis_id, h.analysis_type, u.full_name AS user, h.summary, h.created_at
                              FROM analysis_history h LEFT JOIN users u ON u.user_id = h.user_id
                              ORDER BY h.analysis_id DESC LIMIT 500"))
    })
    output$activity <- DT::renderDT({
      shiny::req(is_admin()); v(); db_version()
      dt_table(db_query(con, "SELECT a.log_id, a.created_at, u.full_name AS user, a.action, a.details
                              FROM activity_log a LEFT JOIN users u ON u.user_id = a.user_id
                              ORDER BY a.log_id DESC LIMIT 1000"), 15)
    })
    output$tables <- DT::renderDT({ shiny::req(is_admin()); v(); db_version(); dt_table(get_table_counts(con), 10, dom = "t") })
    output$db_info <- shiny::renderUI({
      shiny::req(is_admin())
      # Only non-sensitive information is shown (no credentials, no full paths)
      if (is_postgres(con)) shiny::p(class = "small text-muted mt-2", "Engine: PostgreSQL (cloud).")
      else shiny::p(class = "small text-muted mt-2", sprintf("Engine: SQLite | File size: %.1f KB",
                    file.size(APP_CONFIG$sqlite_path) / 1024))
    })
  })
}
