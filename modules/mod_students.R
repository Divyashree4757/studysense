# =====================================================================
# modules/mod_students.R  -  Page 4: Student management (CRUD)
# Admin & Teacher only.
# =====================================================================

mod_students_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_header("Student Management", "Add, edit, delete, search and export student records", "users"),
    bslib::layout_columns(col_widths = c(12),
      bslib::card(
        bslib::card_header(class = "d-flex flex-wrap gap-2 align-items-center",
          shiny::span("Students"), shiny::div(class = "ms-auto d-flex flex-wrap gap-2",
            shiny::selectInput(ns("flt_gender"), NULL, c("All genders" = "", VALID_GENDERS), width = "150px"),
            shiny::actionButton(ns("add"), "Add student", icon = shiny::icon("plus"), class = "btn-primary btn-sm"),
            shiny::actionButton(ns("edit"), "Edit", icon = shiny::icon("pen"), class = "btn-outline-primary btn-sm"),
            shiny::actionButton(ns("add_rec"), "Add record", icon = shiny::icon("file-circle-plus"), class = "btn-outline-primary btn-sm"),
            shiny::actionButton(ns("delete"), "Delete", icon = shiny::icon("trash"), class = "btn-outline-danger btn-sm"),
            shiny::downloadButton(ns("export_csv"), "CSV", class = "btn-outline-secondary btn-sm"),
            shiny::downloadButton(ns("export_xlsx"), "Excel", class = "btn-outline-secondary btn-sm"))),
        bslib::card_body(shiny::p(class = "small text-muted", "Click a row to select a student. Use the search box to find by ID or name."),
                         DT::DTOutput(ns("table"))))),
    ui_card("Academic records of selected student", shiny::uiOutput(ns("rec_hint")), DT::DTOutput(ns("records")),
            shiny::div(class = "d-flex gap-2 mt-2",
              shiny::actionButton(ns("edit_rec"), "Edit record", icon = shiny::icon("pen"), class = "btn-outline-primary btn-sm"),
              shiny::actionButton(ns("del_rec"), "Delete record", icon = shiny::icon("trash"), class = "btn-outline-danger btn-sm"))))
}

mod_students_server <- function(id, con, user, db_version, bump) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    allowed <- shiny::reactive(!is.null(user()) && user()$role %in% c("admin", "teacher"))

    students <- shiny::reactive({
      shiny::req(allowed()); db_version()
      s <- get_students(con)
      if (nzchar(input$flt_gender %||% "")) s <- s[s$gender %in% input$flt_gender, ]
      s
    })
    output$table <- DT::renderDT({
      s <- students()
      names(s) <- c("Student ID", "Name", "Gender", "Department", "Semester", "Records", "Avg score", "Avg study hrs", "Has login")
      dt_table(s, 10)
    })
    selected_id <- shiny::reactive({
      i <- input$table_rows_selected; s <- students()
      if (length(i) && i <= nrow(s)) s$student_id[i] else NULL
    })

    records <- shiny::reactive({
      db_version(); sid <- selected_id(); shiny::req(sid)
      db_query(con, "SELECT record_id, study_hours, attendance, sleep_hours, assignment_completion,
                     previous_scores, academic_performance, dataset_id, recorded_at
                     FROM academic_records WHERE student_id = ? ORDER BY record_id", list(sid))
    })
    output$rec_hint <- shiny::renderUI(if (is.null(selected_id()))
      shiny::p(class = "text-muted", "Select a student above to view their records.") else
      shiny::p(shiny::strong(selected_id())))
    output$records <- DT::renderDT(dt_table(records(), 5))
    selected_rec <- shiny::reactive({
      i <- input$records_rows_selected; r <- records()
      if (length(i) && i <= nrow(r)) r[i, ] else NULL
    })

    # ---- Student form (add / edit) --------------------------------------------
    student_modal <- function(s = NULL) {
      edit <- !is.null(s)
      shiny::modalDialog(title = if (edit) "Edit student" else "Add student", easyClose = TRUE,
        shiny::textInput(ns("m_id"), "Student ID", value = if (edit) s$student_id else "", placeholder = "e.g. STU151"),
        shiny::textInput(ns("m_name"), "Full name", value = if (edit) s$full_name else ""),
        shiny::selectInput(ns("m_gender"), "Gender", VALID_GENDERS, selected = if (edit) s$gender else "Male"),
        shiny::textInput(ns("m_dept"), "Department", value = if (edit && !is.na(s$department)) s$department else "ISE"),
        shiny::numericInput(ns("m_sem"), "Semester", value = if (edit && !is.na(s$semester)) s$semester else 5, min = 1, max = 8),
        if (!edit) shiny::tagList(shiny::hr(), shiny::h6("First academic record"), record_inputs(ns)),
        footer = shiny::tagList(shiny::modalButton("Cancel"),
          shiny::actionButton(ns(if (edit) "save_edit" else "save_add"), "Save", class = "btn-primary")))
    }
    shiny::observeEvent(input$add, { shiny::req(allowed()); shiny::showModal(student_modal()) })
    shiny::observeEvent(input$edit, {
      shiny::req(allowed())
      if (is.null(selected_id())) return(notify("Select a student first.", "warning"))
      shiny::showModal(student_modal(get_student(con, selected_id())))
      shinyjs::disable("m_id")
    })

    shiny::observeEvent(input$save_add, {
      shiny::req(allowed())
      sid <- trimws(input$m_id); rec <- read_record_inputs(input)
      errs <- c(if (!is_valid_student_id(sid)) "Student ID must be 1-20 letters, digits, - or _.",
                if (student_exists(con, sid)) "This Student ID already exists.",
                if (!nzchar(trimws(input$m_name))) "Name is required.",
                validate_record(rec))
      if (length(errs)) return(notify(paste(errs, collapse = " "), "error", 8))
      ok <- safely_run(DBI::dbWithTransaction(con, {
        add_student(con, sid, sanitize_text(input$m_name, 100), input$m_gender, sanitize_text(input$m_dept, 50), input$m_sem)
        add_record(con, sid, rec)
      }), "Could not add student")
      if (!is.null(ok)) {
        log_activity(con, user()$user_id, "ADD_STUDENT", sid)
        shiny::removeModal(); bump(); notify(paste("Student", sid, "added."))
      }
    })
    shiny::observeEvent(input$save_edit, {
      shiny::req(allowed(), selected_id())
      if (!nzchar(trimws(input$m_name))) return(notify("Name is required.", "error"))
      ok <- safely_run(update_student(con, selected_id(), sanitize_text(input$m_name, 100), input$m_gender,
                                      sanitize_text(input$m_dept, 50), input$m_sem), "Could not update")
      if (!is.null(ok)) {
        log_activity(con, user()$user_id, "EDIT_STUDENT", selected_id())
        shiny::removeModal(); bump(); notify("Student updated.")
      }
    })

    # ---- Delete with confirmation ------------------------------------------------
    shiny::observeEvent(input$delete, {
      shiny::req(allowed())
      if (is.null(selected_id())) return(notify("Select a student first.", "warning"))
      shiny::showModal(shiny::modalDialog(title = "Delete student?",
        sprintf("This permanently deletes %s and all of their academic records.", selected_id()),
        footer = shiny::tagList(shiny::modalButton("Cancel"),
                                shiny::actionButton(ns("confirm_delete"), "Delete", class = "btn-danger"))))
    })
    shiny::observeEvent(input$confirm_delete, {
      shiny::req(allowed(), selected_id()); sid <- selected_id()
      ok <- safely_run(delete_student(con, sid), "Could not delete")
      if (!is.null(ok)) { log_activity(con, user()$user_id, "DELETE_STUDENT", sid); shiny::removeModal(); bump(); notify("Student deleted.") }
    })

    # ---- Academic records ----------------------------------------------------------
    shiny::observeEvent(input$add_rec, {
      shiny::req(allowed())
      if (is.null(selected_id())) return(notify("Select a student first.", "warning"))
      shiny::showModal(shiny::modalDialog(title = paste("New record for", selected_id()), record_inputs(ns),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("save_rec"), "Save", class = "btn-primary"))))
    })
    shiny::observeEvent(input$save_rec, {
      shiny::req(allowed(), selected_id()); rec <- read_record_inputs(input)
      errs <- validate_record(rec); if (length(errs)) return(notify(paste(errs, collapse = " "), "error", 8))
      ok <- safely_run(add_record(con, selected_id(), rec), "Could not save record")
      if (!is.null(ok)) { log_activity(con, user()$user_id, "ADD_RECORD", selected_id()); shiny::removeModal(); bump(); notify("Record added.") }
    })
    shiny::observeEvent(input$edit_rec, {
      shiny::req(allowed()); r <- selected_rec()
      if (is.null(r)) return(notify("Select a record in the lower table first.", "warning"))
      shiny::showModal(shiny::modalDialog(title = paste("Edit record", r$record_id), record_inputs(ns, r),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("save_rec_edit"), "Save", class = "btn-primary"))))
    })
    shiny::observeEvent(input$save_rec_edit, {
      shiny::req(allowed()); r <- selected_rec(); shiny::req(r); rec <- read_record_inputs(input)
      errs <- validate_record(rec); if (length(errs)) return(notify(paste(errs, collapse = " "), "error", 8))
      ok <- safely_run(update_record(con, r$record_id, rec), "Could not update record")
      if (!is.null(ok)) { log_activity(con, user()$user_id, "EDIT_RECORD", r$record_id); shiny::removeModal(); bump(); notify("Record updated.") }
    })
    shiny::observeEvent(input$del_rec, {
      shiny::req(allowed()); r <- selected_rec()
      if (is.null(r)) return(notify("Select a record in the lower table first.", "warning"))
      ok <- safely_run(delete_record(con, r$record_id), "Could not delete record")
      if (!is.null(ok)) { log_activity(con, user()$user_id, "DELETE_RECORD", r$record_id); bump(); notify("Record deleted.") }
    })

    # ---- Export ------------------------------------------------------------------------
    export_data <- function() get_analysis_data(con)[, c("Student_ID", "Name", "Gender", "Department", names(NUMERIC_RANGES), "recorded_at")]
    output$export_csv <- shiny::downloadHandler(
      filename = function() paste0("student_records_", Sys.Date(), ".csv"),
      content = function(file) { shiny::req(allowed()); utils::write.csv(export_data(), file, row.names = FALSE)
                                 log_activity(con, user()$user_id, "EXPORT", "students csv") })
    output$export_xlsx <- shiny::downloadHandler(
      filename = function() paste0("student_records_", Sys.Date(), ".xlsx"),
      content = function(file) { shiny::req(allowed()); writexl::write_xlsx(list(Students = get_students(con), Records = export_data()), file)
                                 log_activity(con, user()$user_id, "EXPORT", "students xlsx") })
  })
}

# Shared inputs for one academic record
record_inputs <- function(ns, r = NULL) {
  v <- function(col, default) if (is.null(r)) default else r[[tolower(col)]]
  bslib::layout_columns(col_widths = c(6, 6),
    shiny::numericInput(ns("r_Study_Hours"), "Study hours / day (0-16)", v("Study_Hours", 4), 0, 16, 0.5),
    shiny::numericInput(ns("r_Attendance"), "Attendance % (0-100)", v("Attendance", 80), 0, 100, 1),
    shiny::numericInput(ns("r_Sleep_Hours"), "Sleep hours (0-14)", v("Sleep_Hours", 7), 0, 14, 0.5),
    shiny::numericInput(ns("r_Assignment_Completion"), "Assignment completion % (0-100)", v("Assignment_Completion", 80), 0, 100, 1),
    shiny::numericInput(ns("r_Previous_Scores"), "Previous score (0-100)", v("Previous_Scores", 65), 0, 100, 1),
    shiny::numericInput(ns("r_Academic_Performance"), "Academic score (0-100)", v("Academic_Performance", 65), 0, 100, 1))
}
read_record_inputs <- function(input) {
  stats::setNames(lapply(names(NUMERIC_RANGES), function(c) input[[paste0("r_", c)]]), names(NUMERIC_RANGES))
}
