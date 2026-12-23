# =====================================================================
# modules/mod_reports.R  -  Page 12: Report generation
# =====================================================================

mod_reports_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_header("Reports", "Generate reports from the current data", "file-export"),
    bslib::layout_columns(col_widths = c(4, 8),
      bslib::card(bslib::card_header("Report settings"), bslib::card_body(
        shiny::uiOutput(ns("type_ui")),
        shiny::uiOutput(ns("student_ui")),
        shiny::radioButtons(ns("format"), "Format", c("PDF" = "pdf", "HTML" = "html", "Excel (.xlsx)" = "xlsx", "CSV" = "csv"), inline = TRUE),
        shiny::downloadButton(ns("download"), "Generate & download", class = "btn-primary w-100"),
        shiny::p(class = "small text-muted mt-2", "Reports are calculated from the live database each time you download."))),
      ui_card("Preview of report tables", shiny::uiOutput(ns("preview")))))
}

mod_reports_server <- function(id, con, user, all_data) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    is_student <- shiny::reactive(!is.null(user()) && user()$role == "student")

    output$type_ui <- shiny::renderUI({
      ch <- if (is_student()) REPORT_TYPES[REPORT_TYPES %in% c("student", "prediction")] else REPORT_TYPES
      shiny::selectInput(ns("type"), "Report type", ch)
    })
    output$student_ui <- shiny::renderUI({
      shiny::req(input$type == "student", !is_student())
      ids <- sort(unique(all_data()$Student_ID))
      shiny::selectizeInput(ns("student"), "Student", ids, options = list(placeholder = "Type to search"))
    })
    report_student <- shiny::reactive({
      if (is_student()) user()$student_id else input$student
    })
    tabs <- shiny::reactive({
      shiny::req(user(), input$type); d <- all_data()
      shiny::validate(shiny::need(nrow(d) >= 10, "At least 10 records are needed to build reports."))
      if (input$type == "student") {
        sid <- report_student()
        shiny::validate(shiny::need(!is.null(sid) && !is.na(sid) && sid %in% d$Student_ID,
                                    "No academic records are linked to this account/student."))
      }
      report_tables(d, input$type, report_student(), con, user()$user_id)
    })
    output$preview <- shiny::renderUI({
      t <- tabs()
      shiny::tagList(lapply(names(t), function(n) shiny::tagList(
        shiny::h6(class = "mt-3 text-primary", gsub("_", " ", n)),
        shiny::HTML(knitr::kable(utils::head(t[[n]], 8), format = "html", digits = 3,
                                 table.attr = "class='table table-sm table-striped small'")),
        if (nrow(t[[n]]) > 8) shiny::p(class = "small text-muted", sprintf("... %d more rows in the full report", nrow(t[[n]]) - 8)))))
    })

    output$download <- shiny::downloadHandler(
      filename = function() paste0(input$type, "_report_", format(Sys.time(), "%Y%m%d_%H%M"), ".", input$format),
      content = function(file) {
        u <- user(); shiny::req(u); d <- all_data()
        if (u$role == "student" && !input$type %in% c("student", "prediction")) stop("Not allowed")
        sid <- report_student()
        shiny::withProgress(message = "Building report...", {
          switch(input$format,
            pdf  = write_pdf_report(d, input$type, file, u$full_name, sid, con, u$user_id),
            html = write_html_report(d, input$type, file, u$full_name, sid, con, u$user_id),
            xlsx = write_excel_report(tabs(), file),
            csv  = write_csv_report(tabs(), file))
        })
        save_analysis(con, u$user_id, "report", list(type = input$type, format = input$format))
        log_activity(con, u$user_id, "REPORT", paste(input$type, input$format))
      })
  })
}
