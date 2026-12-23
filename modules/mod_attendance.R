# =====================================================================
# modules/mod_attendance.R  -  Feature 8: 75% Attendance Guardian
# =====================================================================

mod_attendance_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    feature_header(8, "75% Attendance Guardian", "Know exactly how many classes to attend, and how many you can afford to miss.", "user-clock"),
    bslib::layout_columns(col_widths = c(4, 8),
      bslib::card(bslib::card_header("Student"), bslib::card_body(student_picker_ui(ns), shiny::uiOutput(ns("overall")))),
      shiny::uiOutput(ns("kpis"))),
    shiny::uiOutput(ns("subject_cards")),
    bslib::layout_columns(col_widths = c(6, 6),
      ui_card("Subject attendance vs the 75% line", plotly::plotlyOutput(ns("bars"), height = 320)),
      ui_card("Semester planner: remaining classes",
        shiny::uiOutput(ns("plan_subject")),
        shiny::sliderInput(ns("upcoming"), "Classes still to be held this semester", 1, 60, 20, width = "100%"),
        shiny::uiOutput(ns("plan_result")),
        plotly::plotlyOutput(ns("plan_plot"), height = 220))),
    bslib::layout_columns(col_widths = c(6, 6),
      ui_card("How to maintain your attendance", shiny::uiOutput(ns("tips"))),
      shiny::uiOutput(ns("evidence_card"))),
    shiny::uiOutput(ns("staff_tools")))
}

mod_attendance_server <- function(id, con, user, latest_data) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    is_staff <- shiny::reactive(!is.null(user()) && user()$role %in% c("admin", "teacher"))
    sid <- student_picker_server(input, output, session, user, latest_data)
    v <- shiny::reactiveVal(0)
    att <- shiny::reactive({ v(); a <- get_attendance(con, sid())
      shiny::validate(shiny::need(nrow(a) > 0, "No subject attendance recorded for this student yet. A teacher can add subjects below.")); a })

    output$overall <- shiny::renderUI({
      a <- att(); pct <- 100 * sum(a$classes_attended) / max(1, sum(a$classes_held)); st <- attendance_status(pct)
      shiny::div(class = "text-center mt-2",
        shiny::div(class = "text-muted small", "Overall attendance"),
        shiny::div(class = "big-number", style = sprintf("color:%s", status_color(st)), sprintf("%.1f%%", pct)),
        shiny::span(class = "badge fs-6", style = sprintf("background:%s", status_color(st)), st),
        shiny::p(class = "small text-muted mt-2", sprintf("%d of %d classes attended across %d subjects. Minimum required: 75%% in every subject.",
                                                        sum(a$classes_attended), sum(a$classes_held), nrow(a))))
    })
    output$kpis <- shiny::renderUI({
      a <- att(); below <- sum(a$percent < 75); worst <- a[which.min(a$percent), ]
      shiny::div(class = "kpi-grid",
        kpi_card("Subjects below 75%", below, "triangle-exclamation", if (below) COLORS$red else COLORS$green, sprintf("of %d subjects", nrow(a))),
        kpi_card("Lowest subject", sprintf("%.1f%%", worst$percent), "arrow-down", status_color(worst$status), worst$subject),
        kpi_card("Must attend (to reach 75%)", sum(a$must_attend), "person-walking-arrow-right", COLORS$amber, "classes in a row, all subjects"),
        kpi_card("Safe to miss", sum(a$can_skip), "mug-hot", COLORS$blue, "while staying at or above 75%"))
    })
    output$subject_cards <- shiny::renderUI({
      a <- att()
      shiny::div(class = "att-grid", lapply(seq_len(nrow(a)), function(i) {
        x <- a[i, ]; col <- status_color(x$status)
        shiny::div(class = "att-card",
          shiny::h6(x$subject),
          shiny::div(class = "d-flex justify-content-between align-items-center",
            shiny::strong(style = sprintf("font-size:1.3rem;color:%s", col), sprintf("%.1f%%", x$percent)),
            shiny::span(class = "badge", style = sprintf("background:%s", col), x$status)),
          shiny::div(class = "att-bar", shiny::div(class = "att-fill", style = sprintf("width:%.1f%%;background:%s", min(100, x$percent), col)),
                     shiny::div(class = "att-mark", title = "75% minimum")),
          shiny::div(class = "att-meta", shiny::span(sprintf("%d / %d classes", x$classes_attended, x$classes_held)), shiny::span("75% line")),
          shiny::p(class = "small mt-2 mb-0", if (x$must_attend > 0)
            shiny::tagList(shiny::icon("person-walking-arrow-right"), sprintf(" Attend the next %d classes in a row to reach 75%%.", x$must_attend))
            else shiny::tagList(shiny::icon("check"), sprintf(" You can miss up to %d class(es) and stay at 75%% or above.", x$can_skip))))
      }))
    })
    output$bars <- plotly::renderPlotly({
      a <- att()
      plotly::plot_ly(a, x = ~percent, y = ~subject, type = "bar", orientation = "h",
                      marker = list(color = vapply(a$status, status_color, character(1))),
                      text = ~sprintf("%.1f%% (%d/%d)", percent, classes_attended, classes_held), textposition = "outside") |>
        plotly::layout(xaxis = list(title = "Attendance (%)", range = c(0, 112)), yaxis = list(title = ""),
                       shapes = list(list(type = "line", x0 = 75, x1 = 75, y0 = -0.5, y1 = nrow(a) - 0.5,
                                          line = list(color = "#0F172A", width = 2, dash = "dash"))),
                       annotations = list(list(x = 75, y = nrow(a) - 0.4, text = "75% minimum", showarrow = FALSE, yanchor = "bottom"))) |>
        style_plotly("subject_attendance")
    })
    output$plan_subject <- shiny::renderUI({
      a <- att(); shiny::selectInput(ns("plan_sub"), "Subject", a$subject, selected = a$subject[which.min(a$percent)], width = "100%")
    })
    plan <- shiny::reactive({ a <- att(); shiny::req(input$plan_sub); x <- a[a$subject == input$plan_sub, ]; shiny::req(nrow(x) == 1)
      list(x = x, p = plan_remaining(x$classes_held, x$classes_attended, input$upcoming)) })
    output$plan_result <- shiny::renderUI({
      pl <- plan(); p <- pl$p; x <- pl$x
      if (!p$feasible) return(shiny::div(class = "alert alert-danger small", shiny::icon("circle-exclamation"),
        sprintf(" Even attending all %d remaining classes gives %.1f%%, below 75%%. Speak to your teacher about the condonation rules now.",
                input$upcoming, p$best_possible)))
      shiny::div(class = "alert alert-primary small",
        shiny::strong(sprintf("Attend at least %d of the next %d %s classes", p$must_attend, input$upcoming, x$subject)),
        sprintf(" (you can miss at most %d). Attending all of them would finish at %.1f%%.", p$can_miss, p$final_if_all))
    })
    output$plan_plot <- plotly::renderPlotly({
      pl <- plan(); x <- pl$x; n <- input$upcoming; k <- 0:n
      fin <- 100 * (x$classes_attended + k) / (x$classes_held + n)
      plotly::plot_ly(x = k, y = fin, type = "scatter", mode = "lines", line = list(color = COLORS$purple, width = 3),
                      name = "Final %", hovertemplate = "Attend %{x} of the remaining: %{y:.1f}%<extra></extra>") |>
        plotly::layout(xaxis = list(title = sprintf("Classes attended out of the next %d", n)), yaxis = list(title = "Final %"),
                       shapes = list(list(type = "line", x0 = 0, x1 = n, y0 = 75, y1 = 75, line = list(dash = "dash", color = COLORS$red))),
                       showlegend = FALSE) |> style_plotly("attendance_plan")
    })
    output$tips <- shiny::renderUI({
      shiny::tags$ul(class = "insight-list", lapply(attendance_tips(att()), function(t) shiny::tags$li(shiny::icon("lightbulb"), shiny::span(t))))
    })
    output$evidence_card <- shiny::renderUI({
      if (is_staff()) return(ui_card("Does attendance matter here? (from this class's data)", shiny::uiOutput(ns("evidence"))))
      ui_card("Your attendance at a glance", shiny::uiOutput(ns("my_summary")))
    })
    output$my_summary <- shiny::renderUI({
      a <- att(); a <- a[order(a$percent), ]
      shiny::tags$table(class = "table table-sm",
        shiny::tags$tr(shiny::tags$th("Subject"), shiny::tags$th("Attended"), shiny::tags$th("%"), shiny::tags$th("Action")),
        lapply(seq_len(nrow(a)), function(i) shiny::tags$tr(
          shiny::tags$td(a$subject[i]), shiny::tags$td(sprintf("%d / %d", a$classes_attended[i], a$classes_held[i])),
          shiny::tags$td(shiny::span(style = sprintf("color:%s;font-weight:700", status_color(a$status[i])), sprintf("%.1f%%", a$percent[i]))),
          shiny::tags$td(if (a$must_attend[i] > 0) sprintf("Attend next %d", a$must_attend[i]) else sprintf("Can miss %d", a$can_skip[i])))))
    })
    output$evidence <- shiny::renderUI({
      d <- latest_data(); ct <- stats::cor.test(d$Attendance, d$Academic_Performance)
      lo <- d$Academic_Performance[d$Attendance < 75]; hi <- d$Academic_Performance[d$Attendance >= 75]
      shiny::tagList(
        shiny::div(class = "kpi-grid",
          kpi_card("Below 75% attendance", fmt_num(mean(lo)), "user-minus", COLORS$red, sprintf("average score, %d students", length(lo))),
          kpi_card("75% or more", fmt_num(mean(hi)), "user-check", COLORS$green, sprintf("average score, %d students", length(hi)))),
        shiny::p(class = "small", sprintf("In this class, attendance and score are correlated at r = %.2f (p %s). Students at or above 75%% average %.1f more marks. This is an association; attending is also the requirement to sit the exams.",
                                          ct$estimate, fmt_p(ct$p.value), mean(hi) - mean(lo))))
    })

    # ---- Teacher/admin tools: mark attendance and edit counts ---------------------
    output$staff_tools <- shiny::renderUI({
      shiny::req(is_staff())
      bslib::layout_columns(col_widths = c(7, 5),
        ui_card("Mark today's class / edit counts",
          shiny::p(class = "small text-muted", "Select a subject row, then mark the class. Every change is logged."),
          DT::DTOutput(ns("edit_tbl")),
          shiny::div(class = "d-flex flex-wrap gap-2 mt-2",
            shiny::actionButton(ns("present"), "Present (+1 held, +1 attended)", icon = shiny::icon("check"), class = "btn-success btn-sm"),
            shiny::actionButton(ns("absent"), "Absent (+1 held)", icon = shiny::icon("xmark"), class = "btn-outline-danger btn-sm"),
            shiny::actionButton(ns("edit"), "Edit counts / add subject", icon = shiny::icon("pen"), class = "btn-outline-primary btn-sm"))),
        ui_card("Class shortage list (below 75% in any subject)", DT::DTOutput(ns("shortage"))))
    })
    output$edit_tbl <- DT::renderDT({ a <- att(); dt_table(a[, c("subject", "classes_held", "classes_attended")], 10, dom = "t") })
    sel_row <- shiny::reactive({ i <- input$edit_tbl_rows_selected; a <- att(); if (length(i)) a[i, ] else NULL })
    mark <- function(present) {
      shiny::req(is_staff()); r <- sel_row()
      if (is.null(r)) return(notify("Select a subject row first.", "warning"))
      ok <- safely_run(mark_class(con, r$attendance_id, present), "Could not update")
      if (!is.null(ok)) { log_activity(con, user()$user_id, "ATTENDANCE_MARKED", sprintf("%s %s %s", sid(), r$subject, if (present) "present" else "absent")); v(v() + 1) }
    }
    shiny::observeEvent(input$present, mark(TRUE)); shiny::observeEvent(input$absent, mark(FALSE))
    shiny::observeEvent(input$edit, {
      shiny::req(is_staff()); r <- sel_row()
      shiny::showModal(shiny::modalDialog(title = "Subject attendance", easyClose = TRUE,
        shiny::textInput(ns("e_sub"), "Subject", if (is.null(r)) "" else r$subject),
        shiny::numericInput(ns("e_held"), "Classes held", if (is.null(r)) 0 else r$classes_held, min = 0),
        shiny::numericInput(ns("e_att"), "Classes attended", if (is.null(r)) 0 else r$classes_attended, min = 0),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("e_save"), "Save", class = "btn-primary"))))
    })
    shiny::observeEvent(input$e_save, {
      shiny::req(is_staff())
      ok <- safely_run(save_attendance(con, sid(), input$e_sub, input$e_held, input$e_att), "Could not save")
      if (!is.null(ok)) { log_activity(con, user()$user_id, "ATTENDANCE_EDITED", paste(sid(), input$e_sub)); shiny::removeModal(); v(v() + 1); notify("Attendance saved.") }
    })
    output$shortage <- DT::renderDT({
      shiny::req(is_staff()); v(); o <- attendance_overview(con); o <- o[!is.na(o$lowest_subject) & o$lowest_subject < 75, ]
      o <- o[order(o$lowest_subject), c("student_id", "full_name", "overall", "lowest_subject", "status")]
      o$overall <- round(o$overall, 1); o$lowest_subject <- round(o$lowest_subject, 1)
      names(o) <- c("Student ID", "Name", "Overall %", "Lowest subject %", "Status"); dt_table(o, 8)
    })
  })
}
