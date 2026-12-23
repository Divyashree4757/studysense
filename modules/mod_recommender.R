# =====================================================================
# modules/mod_recommender.R  -  Feature 5: Personalized Learning Strategy Recommender
# =====================================================================

mod_recommender_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    feature_header(5, "Personalized Learning Strategy Recommender", "Your intelligent study guide, built from your own numbers.", "compass"),
    bslib::layout_columns(col_widths = c(4, 8),
      bslib::card(bslib::card_header("Student"), bslib::card_body(
        student_picker_ui(ns), shiny::uiOutput(ns("snapshot")),
        shiny::actionButton(ns("save"), "Save these recommendations", icon = shiny::icon("floppy-disk"), class = "btn-primary w-100"),
        shiny::p(class = "small text-muted mt-2", "Priorities: High = act this week, Medium = this month, Low = keep an eye on it. Estimated effects come from the regression model and are not guaranteed."))),
      ui_card("Recommendations, highest priority first", shiny::uiOutput(ns("recs")))),
    bslib::layout_columns(col_widths = c(6, 6),
      ui_card("Your position on each habit (percentile)", plotly::plotlyOutput(ns("pct"), height = 300),
              shiny::p(class = "chart-note", "Shows only your own rank (for example 60% = you are at or above 60% of students). No other student's data is shown.")),
      ui_card("Recommendation history", DT::DTOutput(ns("history")))))
}

mod_recommender_server <- function(id, con, user, latest_data, history_data, models) {
  shiny::moduleServer(id, function(input, output, session) {
    sid <- student_picker_server(input, output, session, user, latest_data)
    rec <- shiny::reactive({ d <- latest_data(); r <- d[d$Student_ID == sid(), ]
                            shiny::validate(shiny::need(nrow(r) == 1, "No academic record found for this student.")); r })
    recs <- shiny::reactive({
      generate_recommendations(rec(), latest_data(), models(), student_history(history_data(), sid()), get_attendance(con, sid()))
    })
    output$snapshot <- shiny::renderUI({
      r <- rec()
      shiny::tagList(shiny::h5(class = "mt-2 mb-0", r$Name), shiny::p(class = "text-muted small", r$Student_ID),
        shiny::tags$table(class = "table table-sm small",
          lapply(list(c("Latest score", r$Academic_Performance), c("Study", paste(r$Study_Hours, "h/day,", r$Study_Days %||% "-", "days/week")),
                      c("Attendance", paste0(r$Attendance, "%")), c("Sleep", paste(r$Sleep_Hours, "h")),
                      c("Assignments", paste0(r$Assignment_Completion, "%"))),
                 function(x) shiny::tags$tr(shiny::tags$td(class = "text-muted", x[1]), shiny::tags$td(shiny::strong(x[2]))))))
    })
    output$recs <- shiny::renderUI({
      r <- recs(); col <- c(High = COLORS$red, Medium = COLORS$amber, Low = "#94A3B8")
      shiny::tagList(lapply(seq_len(nrow(r)), function(i) {
        x <- r[i, ]
        shiny::div(class = "rec-card", style = sprintf("--rc:%s", col[[as.character(x$Priority)]]),
          shiny::div(class = "rec-head", shiny::icon(x$Icon), x$Area, shiny::span(class = "ms-auto", priority_badge(x$Priority))),
          shiny::div(class = "rec-text", x$Recommendation),
          shiny::div(class = "rec-why", shiny::strong("Why: "), x$Why),
          if (!is.na(x$Est_Gain) && x$Est_Gain > 0)
            shiny::div(class = "rec-gain", shiny::icon("chart-line"), sprintf(" Estimated effect if reached: about %+.1f marks (model estimate)", x$Est_Gain)))
      }))
    })
    output$pct <- plotly::renderPlotly({
      r <- rec(); d <- latest_data(); v <- c(PREDICTORS, "Study_Days", "Academic_Performance")
      v <- v[!is.na(unlist(r[v]))]
      p <- vapply(v, function(c) 100 * mean(d[[c]] <= r[[c]], na.rm = TRUE), numeric(1))
      plotly::plot_ly(x = p, y = unname(VAR_LABELS[v]), type = "bar", orientation = "h",
                      marker = list(color = ifelse(p >= 50, COLORS$blue, COLORS$amber)),
                      text = sprintf("%.0f%%", p), textposition = "outside") |>
        plotly::layout(xaxis = list(title = "Percentile in class", range = c(0, 110)), yaxis = list(title = ""),
                       shapes = list(list(type = "line", x0 = 50, x1 = 50, y0 = -0.5, y1 = length(v) - 0.5,
                                          line = list(dash = "dash", color = COLORS$navy)))) |> style_plotly("percentiles")
    })
    hv <- shiny::reactiveVal(0)
    shiny::observeEvent(input$save, {
      ok <- safely_run(save_recommendations(con, sid(), user()$user_id, recs()), "Could not save")
      if (!is.null(ok)) { hv(hv() + 1); log_activity(con, user()$user_id, "RECOMMENDATIONS_SAVED", sid()); notify("Recommendations saved to history.") }
    })
    output$history <- DT::renderDT({ hv(); dt_table(get_recommendation_history(con, sid()), 6) })
  })
}
