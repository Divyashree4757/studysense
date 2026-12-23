# =====================================================================
# modules/mod_journey.R  -  Feature 7: Academic Journey & Performance Evolution
# =====================================================================

mod_journey_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    feature_header(7, "Academic Journey & Performance Evolution", "Track growth across semesters, using only records that exist.", "route"),
    bslib::layout_columns(col_widths = c(4, 8),
      bslib::card(bslib::card_header("Student"), bslib::card_body(student_picker_ui(ns),
        shiny::downloadButton(ns("report"), "Download personal progress report", class = "btn-outline-primary w-100"))),
      shiny::uiOutput(ns("kpis"))),
    shiny::uiOutput(ns("narrative")),
    bslib::layout_columns(col_widths = c(7, 5),
      ui_card("Academic progress timeline", plotly::plotlyOutput(ns("timeline"), height = 340)),
      ui_card("Study behaviour evolution", plotly::plotlyOutput(ns("behaviour"), height = 340))),
    bslib::layout_columns(col_widths = c(6, 6),
      ui_card("Semester comparison", DT::DTOutput(ns("sem_table"))),
      ui_card("Improvement and decline between semesters", plotly::plotlyOutput(ns("steps"), height = 300))))
}

mod_journey_server <- function(id, con, user, latest_data, history_data) {
  shiny::moduleServer(id, function(input, output, session) {
    sid <- student_picker_server(input, output, session, user, latest_data)
    h <- shiny::reactive(student_history(history_data(), sid()))
    js <- shiny::reactive(journey_summary(h()))
    name <- shiny::reactive({ d <- latest_data(); n <- d$Name[d$Student_ID == sid()]; if (length(n)) n[1] else sid() })
    enough <- function() shiny::validate(shiny::need(nrow(h()) >= 2,
      "Not enough history: this student has fewer than two semesters of records. No past records are invented; add or upload records with a Semester column."))

    output$kpis <- shiny::renderUI({
      s <- js()
      if (is.null(s)) return(shiny::div(class = "alert alert-info", shiny::icon("circle-info"),
        sprintf(" %s has %d semester record(s). At least two are needed to show a journey; no past records are invented.", name(), nrow(h()))))
      tcol <- c(Improving = COLORS$green, Declining = COLORS$red, Stable = COLORS$blue)[[s$trend]]
      shiny::div(class = "kpi-grid",
        kpi_card("Semesters recorded", s$semesters, "layer-group", COLORS$navy),
        kpi_card("First to latest", sprintf("%.0f to %.0f", s$first, s$latest), "arrow-right-arrow-left", COLORS$blue),
        kpi_card("Improvement", sprintf("%+.1f%%", s$improvement_pct), if (s$change >= 0) "arrow-trend-up" else "arrow-trend-down",
                 if (s$change >= 0) COLORS$green else COLORS$red, sprintf("%+.0f marks", s$change)),
        kpi_card("Trend", s$trend, "chart-line", tcol, sprintf("%+.1f marks / semester", s$avg_change)),
        kpi_card("Consistency", s$consistency, "wave-square", COLORS$purple, sprintf("SD %.1f marks", s$sd)))
    })
    output$narrative <- shiny::renderUI({
      s <- js(); if (is.null(s)) return(NULL)
      shiny::div(class = "narrative mb-3", shiny::icon("feather"), " ", journey_narrative(s, name()))
    })
    output$timeline <- plotly::renderPlotly({
      enough(); x <- h()
      p <- plotly::plot_ly(x, x = ~Semester, y = ~Academic_Performance, type = "scatter", mode = "lines+markers+text",
                      name = "Score", text = ~round(Academic_Performance), textposition = "top center",
                      line = list(color = COLORS$purple, width = 4), marker = list(size = 11, color = COLORS$purple))
      if (!is.null(user()) && user()$role %in% c("admin", "teacher")) {     # class line for staff only
        cj <- class_journey(history_data())
        p <- plotly::add_lines(p, data = cj[cj$Semester %in% x$Semester, ], x = ~Semester, y = ~Avg_Score, name = "Class average",
                               line = list(color = "#94A3B8", dash = "dash"), inherit = FALSE)
      }
      p |>
        plotly::add_lines(x = x$Semester, y = unname(stats::fitted(stats::lm(Academic_Performance ~ Semester, x))),
                          name = "Trend line", line = list(color = COLORS$navy, dash = "dot"), inherit = FALSE) |>
        plotly::layout(xaxis = list(title = "Semester", dtick = 1), yaxis = list(title = "Academic score", range = c(0, 105)),
                       legend = list(orientation = "h", y = -0.2)) |> style_plotly("academic_timeline")
    })
    output$behaviour <- plotly::renderPlotly({
      enough(); x <- h()
      plotly::plot_ly(x, x = ~Semester) |>
        plotly::add_lines(y = ~Attendance, name = "Attendance (%)", line = list(color = "#0EA5E9", width = 3)) |>
        plotly::add_lines(y = ~Assignment_Completion, name = "Assignments (%)", line = list(color = COLORS$green, width = 3)) |>
        plotly::add_lines(y = ~Study_Hours, name = "Study hours/day", yaxis = "y2", line = list(color = COLORS$amber, width = 3, dash = "dash")) |>
        plotly::layout(xaxis = list(title = "Semester", dtick = 1), yaxis = list(title = "%", range = c(0, 105)),
                       yaxis2 = list(overlaying = "y", side = "right", title = "Hours", range = c(0, 12)),
                       legend = list(orientation = "h", y = -0.25)) |> style_plotly("behaviour_evolution")
    })
    output$sem_table <- DT::renderDT({
      enough(); x <- h()[, c("Semester", "Academic_Performance", "Study_Hours", "Study_Days", "Attendance", "Sleep_Hours", "Assignment_Completion")]
      names(x) <- c("Semester", "Score", "Study h/day", "Study days/wk", "Attendance %", "Sleep h", "Assignments %")
      dt_table(x, 8, dom = "t")
    })
    output$steps <- plotly::renderPlotly({
      s <- js(); enough(); st <- s$steps
      plotly::plot_ly(st, x = ~sprintf("Sem %d to %d", From, To), y = ~Change, type = "bar",
                      marker = list(color = ifelse(st$Change >= 3, COLORS$green, ifelse(st$Change <= -3, COLORS$red, "#94A3B8"))),
                      text = ~sprintf("%+.0f (%s)", Change, Pattern), textposition = "outside") |>
        plotly::layout(xaxis = list(title = ""), yaxis = list(title = "Change in score (marks)", zeroline = TRUE)) |>
        style_plotly("semester_changes")
    })
    output$report <- shiny::downloadHandler(
      filename = function() paste0("progress_report_", sid(), "_", Sys.Date(), ".html"),
      content = function(file) {
        x <- h(); s <- js()
        tbl <- if (nrow(x)) knitr::kable(x[, c("Semester", "Academic_Performance", "Study_Hours", "Study_Days", "Attendance",
                                               "Sleep_Hours", "Assignment_Completion")], format = "html",
                                         col.names = c("Semester", "Score", "Study h/day", "Study days/wk", "Attendance %", "Sleep h", "Assignments %"),
                                         table.attr = "class='t'") else ""
        page <- htmltools::tags$html(htmltools::tags$head(htmltools::tags$title("Personal progress report"),
          htmltools::tags$style("body{font-family:Arial;margin:40px;color:#0f172a}h1{color:#1E3A8A}.t{border-collapse:collapse}
            .t td,.t th{border:1px solid #cbd5e1;padding:5px 10px}.n{background:#EEF2FF;padding:14px;border-radius:8px}")),
          htmltools::tags$body(htmltools::h1("Personal progress report"),
            htmltools::p(htmltools::strong(name()), " (", sid(), ") - generated ", format(Sys.Date(), "%d %b %Y"), " by ", APP_CONFIG$app_short),
            htmltools::div(class = "n", journey_narrative(s, name())),
            htmltools::h2("Semester records"), htmltools::HTML(tbl),
            htmltools::p(htmltools::em("Only recorded semesters are shown. Figures describe past records; they do not predict future results."))))
        htmltools::save_html(page, file)
        log_activity(con, user()$user_id, "PROGRESS_REPORT", sid())
      })
  })
}
