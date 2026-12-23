# =====================================================================
# modules/mod_profile.R  -  Page 13: User profile
# =====================================================================

mod_profile_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_header("My Profile", "Account information and settings", "user"),
    bslib::layout_columns(col_widths = c(4, 4, 4),
      ui_card("Account", shiny::uiOutput(ns("info")), full_screen = FALSE),
      ui_card("Edit details", shiny::uiOutput(ns("edit_form")),
              shiny::actionButton(ns("save"), "Save changes", class = "btn-primary"), full_screen = FALSE),
      ui_card("Change password",
        shiny::passwordInput(ns("cur"), "Current password"), shiny::passwordInput(ns("new1"), "New password"),
        shiny::passwordInput(ns("new2"), "Confirm new password"),
        shiny::actionButton(ns("change_pw"), "Update password", class = "btn-primary"),
        shiny::hr(), shiny::actionButton(ns("logout"), "Log out", icon = shiny::icon("right-from-bracket"),
                                         class = "btn-outline-danger w-100"), full_screen = FALSE)))
}

mod_profile_server <- function(id, con, user, logout_fn) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    refresh <- shiny::reactiveVal(0)
    info <- shiny::reactive({ shiny::req(user()); refresh(); get_user_by_id(con, user()$user_id) })
    output$info <- shiny::renderUI({
      u <- info(); sid <- user()$student_id
      row <- function(k, v) shiny::tags$tr(shiny::tags$td(class = "text-muted", k), shiny::tags$td(shiny::strong(v)))
      shiny::tags$table(class = "table table-sm",
        row("Name", u$full_name), row("Email", u$email), row("Role", tools::toTitleCase(u$role)),
        row("Student ID", if (is.na(sid)) "-" else sid), row("Member since", u$created_at),
        row("Last login", ifelse(is.na(u$last_login), "-", u$last_login)))
    })
    output$edit_form <- shiny::renderUI({
      u <- info()
      shiny::tagList(shiny::textInput(ns("name"), "Full name", u$full_name), shiny::textInput(ns("email"), "Email", u$email))
    })
    shiny::observeEvent(input$save, {
      res <- safely_run(update_profile(con, user()$user_id, sanitize_text(input$name, 100), input$email), "Update failed")
      if (is.null(res)) return()
      notify(res$message, if (res$ok) "message" else "error")
      if (res$ok) { u <- user(); u$full_name <- sanitize_text(input$name, 100); u$email <- normalise_email(input$email); user(u); refresh(refresh() + 1) }
    })
    shiny::observeEvent(input$change_pw, {
      if (!identical(input$new1, input$new2)) return(notify("New passwords do not match.", "error"))
      res <- safely_run(change_password(con, user()$user_id, input$cur, input$new1), "Password change failed")
      if (is.null(res)) return()
      notify(res$message, if (res$ok) "message" else "error")
      if (res$ok) for (f in c("cur", "new1", "new2")) shiny::updateTextInput(session, f, value = "")
    })
    shiny::observeEvent(input$logout, logout_fn())
  })
}
