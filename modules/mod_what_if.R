# =====================================================================
# modules/mod_what_if.R  -  Feature 2: Academic What-If Simulator
# =====================================================================

mod_what_if_ui <- function(id) {
  ns <- shiny::NS(id)
  slider <- function(v, lab, lo, hi, step) shiny::sliderInput(ns(v), lab, lo, hi, value = lo, step = step, width = "100%")
  shiny::tagList(
    feature_header(2, "Academic What-If Simulator", "Change your habits and watch the model's estimate respond.", "flask"),
    disclaimer("Results are hypothetical estimates from a regression model trained on past records. They are not guaranteed outcomes."),
    bslib::layout_columns(col_widths = c(4, 8),
      bslib::card(bslib::card_header("Simulate your habits"), bslib::card_body(
        student_picker_ui(ns),
        slider("Study_Hours", "Study hours per day", 0, 12, 0.5),
        slider("Attendance", "Attendance (%)", 0, 100, 1),
        slider("Sleep_Hours", "Sleep hours", 3, 12, 0.5),
        slider("Assignment_Completion", "Assignment completion (%)", 0, 100, 1),
        slider("Previous_Scores", "Previous score", 0, 100, 1),
        shiny::actionButton(ns("reset"), "Reset to my current habits", icon = shiny::icon("rotate-left"),
                            class = "btn-outline-secondary w-100"))),
      shiny::div(
        shiny::uiOutput(ns("kpis")),
        bslib::layout_columns(col_widths = c(5, 7),
          ui_card("Estimated score: current vs simulated", plotly::plotlyOutput(ns("gauge"), height = 260)),
          ui_card("Before and after: your habits", plotly::plotlyOutput(ns("before_after"), height = 260))),
        ui_card("How the estimate responds to one habit (others as simulated)",
          shiny::selectInput(ns("sens_var"), NULL, stats::setNames(PREDICTORS, unname(VAR_LABELS[PREDICTORS])), width = "260px"),
          plotly::plotlyOutput(ns("sens"), height = 280)))))
}

mod_what_if_server <- function(id, con, user, latest_data, models) {
  shiny::moduleServer(id, function(input, output, session) {
    sid <- student_picker_server(input, output, session, user, latest_data)
    real <- shiny::reactive({
      d <- latest_data(); r <- d[d$Student_ID == sid(), ]
      shiny::validate(shiny::need(nrow(r) == 1, "No academic record found for this student."))
      record_inputs_list(r)
    })
    set_sliders <- function(v) for (p in PREDICTORS) shiny::updateSliderInput(session, p, value = v[[p]])
    shiny::observeEvent(real(), set_sliders(real()))
    shiny::observeEvent(input$reset, set_sliders(real()))
    sim <- shiny::reactive({
      v <- real(); for (p in PREDICTORS) if (!is.null(input[[p]])) v[[p]] <- input[[p]]; v
    }) |> shiny::debounce(250)
    res <- shiny::reactive(simulate_scenario(models(), real(), sim()))

    output$kpis <- shiny::renderUI({
      x <- res(); r <- real()
      col <- if (x$diff > 0.5) COLORS$green else if (x$diff < -0.5) COLORS$red else COLORS$grey
      shiny::div(class = "kpi-grid",
        kpi_card("Actual latest score", fmt_num(r$Academic_Performance, 0), "file-lines", COLORS$navy, "real exam result"),
        kpi_card("Current estimate", fmt_num(x$real_est), "user", COLORS$blue, "model, your real habits"),
        kpi_card("Simulated estimate", fmt_num(x$sim_est), "flask", COLORS$purple, "model, simulated habits"),
        kpi_card("Difference", sprintf("%+.1f", x$diff), if (x$diff >= 0) "arrow-trend-up" else "arrow-trend-down", col, "marks (estimate)"))
    })
    output$gauge <- plotly::renderPlotly({
      x <- res()
      plotly::plot_ly(type = "indicator", mode = "gauge+number+delta", value = round(x$sim_est, 1),
        delta = list(reference = round(x$real_est, 1), increasing = list(color = COLORS$green), decreasing = list(color = COLORS$red)),
        gauge = list(axis = list(range = c(0, 100)), bar = list(color = COLORS$purple),
                     steps = list(list(range = c(0, 55), color = "#FEE2E2"), list(range = c(55, 70), color = "#FEF3C7"),
                                  list(range = c(70, 85), color = "#DBEAFE"), list(range = c(85, 100), color = "#D1FAE5")),
                     threshold = list(line = list(color = COLORS$navy, width = 3), value = x$real_est))) |>
        plotly::layout(margin = list(t = 30, b = 10)) |> style_plotly("what_if_gauge")
    })
    output$before_after <- plotly::renderPlotly({
      ch <- res()$changes; ch <- ch[ch$Indicator != VAR_LABELS[["Study_Days"]], ]
      plotly::plot_ly(ch, y = ~Indicator, x = ~Real, type = "bar", orientation = "h", name = "Current (real)",
                      marker = list(color = "#94A3B8")) |>
        plotly::add_trace(x = ~Simulated, name = "Simulated", marker = list(color = COLORS$purple)) |>
        plotly::layout(barmode = "group", xaxis = list(title = ""), yaxis = list(title = ""),
                       legend = list(orientation = "h", y = -0.2)) |> style_plotly("before_after")
    })
    output$sens <- plotly::renderPlotly({
      v <- input$sens_var; shiny::req(v)
      cur <- sensitivity_curve(models(), sim(), v)
      plotly::plot_ly(cur, x = ~x, y = ~estimate, type = "scatter", mode = "lines", name = "Estimate",
                      line = list(color = COLORS$blue, width = 3)) |>
        plotly::add_markers(x = real()[[v]], y = res()$real_est, name = "Current", inherit = FALSE,
                            marker = list(size = 12, color = "#94A3B8")) |>
        plotly::add_markers(x = sim()[[v]], y = res()$sim_est, name = "Simulated", inherit = FALSE,
                            marker = list(size = 14, color = COLORS$purple, symbol = "diamond")) |>
        plotly::layout(xaxis = list(title = VAR_LABELS[[v]]), yaxis = list(title = "Estimated score"),
                       legend = list(orientation = "h", y = -0.25)) |> style_plotly("sensitivity")
    })
  })
}
