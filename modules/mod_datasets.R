# =====================================================================
# modules/mod_datasets.R  -  Page 5: Dataset management
# Upload -> validate -> inspect -> clean -> download / save to database
# =====================================================================

mod_datasets_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_header("Dataset Management", "Upload, validate, clean and save student datasets", "database"),
    bslib::layout_columns(col_widths = c(4, 8),
      bslib::card(bslib::card_header("1. Upload file"),
        bslib::card_body(
          shiny::fileInput(ns("file"), NULL, accept = c(".csv", ".xlsx", ".xls"),
                           buttonLabel = "Browse...", placeholder = "CSV or Excel, max 5 MB"),
          shiny::p(class = "small text-muted", "Required columns: ", shiny::code(paste(REQUIRED_COLUMNS, collapse = ", ")),
                   ". Optional: Name, Department."),
          shiny::downloadLink(ns("template"), shiny::tagList(shiny::icon("download"), " Download CSV template")),
          shiny::br(),
          shiny::downloadLink(ns("raw_sample"), shiny::tagList(shiny::icon("download"), " Sample file with errors (for demo)")),
          shiny::hr(),
          shiny::h6("2. Cleaning options"),
          shiny::radioButtons(ns("opt_missing"), "Missing numeric values", c("Fill with median" = "median", "Remove rows" = "remove")),
          shiny::radioButtons(ns("opt_invalid"), "Out-of-range values", c("Treat as missing" = "set_na", "Cap to valid range" = "cap", "Remove rows" = "remove")),
          shiny::radioButtons(ns("opt_outliers"), "Outliers (IQR rule)", c("Keep (report only)" = "keep", "Remove rows" = "remove")),
          shiny::checkboxInput(ns("opt_dup"), "Remove duplicate rows", TRUE),
          shiny::actionButton(ns("clean"), "Clean data", icon = shiny::icon("broom"), class = "btn-primary w-100"),
          shiny::hr(),
          shiny::h6("3. Save"),
          shiny::checkboxInput(ns("is_synthetic"), "This dataset is synthetic (generated) data", FALSE),
          shiny::downloadButton(ns("download_clean"), "Download cleaned CSV", class = "btn-outline-primary w-100 mb-2"),
          shiny::actionButton(ns("save_db"), "Save cleaned data to database", icon = shiny::icon("floppy-disk"), class = "btn-success w-100"))),
      shiny::div(
        shiny::uiOutput(ns("summary_cards")),
        bslib::navset_card_underline(
          bslib::nav_panel("Preview", shiny::p(class = "small text-muted mt-2", "Search the whole table or filter each column with the boxes above it."),
                           DT::DTOutput(ns("preview"))),
          bslib::nav_panel("Column types", DT::DTOutput(ns("types"))),
          bslib::nav_panel("Validation", shiny::uiOutput(ns("col_check")), DT::DTOutput(ns("ranges"))),
          bslib::nav_panel("Duplicates", DT::DTOutput(ns("dups"))),
          bslib::nav_panel("Cleaning log", DT::DTOutput(ns("log")), shiny::h6(class = "mt-3", "Outliers found"), DT::DTOutput(ns("outliers"))),
          bslib::nav_panel("Cleaned data", DT::DTOutput(ns("cleaned")))))),
    ui_card("Saved datasets", DT::DTOutput(ns("datasets")),
      shiny::actionButton(ns("delete_ds"), "Delete selected dataset and its records", icon = shiny::icon("trash"),
                          class = "btn-outline-danger btn-sm mt-2")))
}

mod_datasets_server <- function(id, con, user, db_version, bump) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    allowed <- shiny::reactive(!is.null(user()) && user()$role %in% c("admin", "teacher"))
    raw <- shiny::reactiveVal(NULL); cleaned <- shiny::reactiveVal(NULL); fname <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$file, {
      shiny::req(allowed()); f <- input$file
      errs <- validate_upload_file(f$name, f$size, f$datapath)
      if (length(errs)) { raw(NULL); return(notify(paste(errs, collapse = " "), "error", 8)) }
      df <- safely_run(read_dataset(f$datapath, f$name), "Could not read file")
      if (is.null(df)) return()
      raw(df); cleaned(NULL); fname(sanitize_text(f$name, 100))
      log_activity(con, user()$user_id, "UPLOAD", sprintf("%s (%d rows)", fname(), nrow(df)))
      v <- validate_columns(df)
      if (!v$ok) notify(paste("Missing required columns:", paste(v$missing, collapse = ", ")), "error", 10)
      else notify(sprintf("Loaded %d rows. Review the tabs, then click 'Clean data'.", nrow(df)))
    })

    output$summary_cards <- shiny::renderUI({
      df <- raw(); if (is.null(df)) return(shiny::div(class = "alert alert-light border",
        shiny::icon("circle-info"), " Upload a CSV or Excel file to begin. You can try the sample file with errors to see cleaning in action."))
      p <- profile_dataset(df); cd <- cleaned()
      shiny::div(class = "kpi-grid",
        kpi_card("Rows", p$n_rows, "table-list", COLORS$blue), kpi_card("Columns", p$n_cols, "table-columns", COLORS$navy),
        kpi_card("Missing cells", p$n_missing, "circle-question", COLORS$amber),
        kpi_card("Duplicate rows", p$n_duplicates, "clone", COLORS$red),
        kpi_card("Status", if (is.null(cd)) "Raw" else "Cleaned", "broom", if (is.null(cd)) COLORS$grey else COLORS$green,
                 if (!is.null(cd)) paste(nrow(cd$data), "clean rows")))
    })
    output$preview <- DT::renderDT({ shiny::req(raw()); DT::datatable(raw(), rownames = FALSE, filter = "top",
                                       options = list(pageLength = 10, scrollX = TRUE)) })
    output$types   <- DT::renderDT({ shiny::req(raw()); dt_table(detect_types(raw()), 15) })
    output$col_check <- shiny::renderUI({
      shiny::req(raw()); v <- validate_columns(raw())
      shiny::tagList(
        if (v$ok) shiny::div(class = "alert alert-success", shiny::icon("check"), " All required columns are present.")
        else shiny::div(class = "alert alert-danger", shiny::icon("xmark"), " Missing columns: ", paste(v$missing, collapse = ", ")),
        if (length(v$extra)) shiny::p(class = "small text-muted", "Extra columns that will be ignored: ", paste(v$extra, collapse = ", ")))
    })
    output$ranges <- DT::renderDT({ shiny::req(raw()); dt_table(validate_ranges(raw()), 10, dom = "t") })
    output$dups <- DT::renderDT({
      shiny::req(raw()); d <- raw(); idx <- which(duplicated(d) | duplicated(d, fromLast = TRUE))
      dt_table(if (length(idx)) cbind(Row = idx, d[idx, ]) else data.frame(Message = "No duplicate rows found."))
    })

    shiny::observeEvent(input$clean, {
      shiny::req(allowed())
      if (is.null(raw())) return(notify("Upload a file first.", "warning"))
      v <- validate_columns(raw())
      if (!v$ok) return(notify(paste("Cannot clean: missing columns", paste(v$missing, collapse = ", ")), "error", 8))
      res <- safely_run(clean_dataset(raw(), input$opt_missing, input$opt_invalid, input$opt_outliers, input$opt_dup), "Cleaning failed")
      if (!is.null(res)) { cleaned(res); notify(sprintf("Cleaning done: %d rows ready.", nrow(res$data))) }
    })
    output$log      <- DT::renderDT({ shiny::req(cleaned()); dt_table(cleaned()$log, 20, dom = "t") })
    output$outliers <- DT::renderDT({ shiny::req(cleaned()); dt_table(cleaned()$outliers, 10) })
    output$cleaned  <- DT::renderDT({ shiny::req(cleaned()); dt_table(cleaned()$data, 10) })

    output$download_clean <- shiny::downloadHandler(
      filename = function() paste0("cleaned_", tools::file_path_sans_ext(fname() %||% "dataset"), ".csv"),
      content = function(file) {
        shiny::req(allowed(), cleaned())
        utils::write.csv(cleaned()$data, file, row.names = FALSE)
      })

    shiny::observeEvent(input$save_db, {
      shiny::req(allowed())
      if (is.null(cleaned())) return(notify("Clean the data before saving.", "warning"))
      d <- cleaned()$data
      if (nrow(d) == 0) return(notify("No rows left to save.", "warning"))
      id <- safely_run(import_dataset_to_db(con, d, fname(), user()$user_id, profile_dataset(raw()), input$is_synthetic),
                       "Saving failed")
      if (!is.null(id)) {
        log_activity(con, user()$user_id, "IMPORT_DATASET", sprintf("dataset_id %s, %d rows", id, nrow(d)))
        bump(); notify(sprintf("Saved %d records as dataset #%s.", nrow(d), id))
      }
    })

    datasets <- shiny::reactive({ shiny::req(allowed()); db_version(); get_datasets(con) })
    output$datasets <- DT::renderDT(dt_table(datasets(), 5))
    shiny::observeEvent(input$delete_ds, {
      shiny::req(allowed()); i <- input$datasets_rows_selected
      if (!length(i)) return(notify("Select a dataset in the table first.", "warning"))
      ds <- datasets()[i, ]
      shiny::showModal(shiny::modalDialog(title = "Delete dataset?",
        sprintf("Dataset #%s (%s) and its %s records will be permanently deleted.", ds$dataset_id, ds$file_name, ds$records_in_db),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("confirm_del_ds"), "Delete", class = "btn-danger"))))
    })
    shiny::observeEvent(input$confirm_del_ds, {
      shiny::req(allowed()); i <- input$datasets_rows_selected; shiny::req(length(i))
      ds <- datasets()[i, ]
      ok <- safely_run(delete_dataset(con, ds$dataset_id), "Delete failed")
      if (!is.null(ok)) { log_activity(con, user()$user_id, "DELETE_DATASET", ds$dataset_id); shiny::removeModal(); bump(); notify("Dataset deleted.") }
    })

    output$template <- shiny::downloadHandler(filename = "student_template.csv", content = function(file)
      utils::write.csv(data.frame(Student_ID = "STU999", Name = "Example Student", Gender = "Female", Study_Hours = 4.5,
                                  Attendance = 85, Sleep_Hours = 7, Assignment_Completion = 90, Previous_Scores = 70,
                                  Academic_Performance = 72), file, row.names = FALSE))
    output$raw_sample <- shiny::downloadHandler(filename = "sample_students_raw.csv",
      content = function(file) file.copy("data/sample_students_raw.csv", file))
  })
}
