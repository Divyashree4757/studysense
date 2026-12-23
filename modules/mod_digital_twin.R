# =====================================================================
# modules/mod_digital_twin.R  -  Feature 6: Academic Digital Twin
# The real academic profile (read-only) beside an editable virtual copy.
# =====================================================================

mod_digital_twin_ui <- function(id) {
  ns <- shiny::NS(id)
  sl <- function(v, lab, lo, hi, step) shiny::sliderInput(ns(paste0("t_", v)), lab, lo, hi, value = lo, step = step, width = "100%")
  shiny::tagList(
    feature_header(6, "Academic Digital Twin", "A virtual copy of your academic self: change it safely and see what the model expects.", "clone"),
    disclaimer("The twin is a simulation. Its scores are model estimates, kept separate from your real records and never saved as results."),
    student_picker_ui(ns),
    bslib::layout_columns(col_widths = c(4, 4, 4),
      bslib::card(bslib::card_header(shiny::span(class = "twin-tag twin-real", "REAL RECORD"), " Your academic self"),
                  bslib::card_body(shiny::uiOutput(ns("real_panel")))),
      bslib::card(bslib::card_header(shiny::span(class = "twin-tag twin-sim", "SIMULATED"), " Your digital twin"),
        bslib::card_body(
          sl("Study_Hours", "Study hours per day", 0, 12, 0.5), sl("Study_Days", "Study days per week", 0, 7, 1),
          sl("Attendance", "Attendance (%)", 0, 100, 1), sl("Sleep_Hours", "Sleep hours", 3, 12, 0.5),
          sl("Assignment_Completion", "Assignment completion (%)", 0, 100, 1), sl("Previous_Scores", "Previous score", 0, 100, 1),
          shiny::div(class = "d-flex gap-2",
            shiny::actionButton(ns("sync"), "Copy real profile", icon = shiny::icon("rotate-left"), class = "btn-outline-secondary btn-sm"),
            shiny::actionButton(ns("save"), "Save scenario", icon = shiny::icon("floppy-disk"), class = "btn-primary btn-sm")))),
      bslib::card(bslib::card_header("Twin outcome"), bslib::card_body(shiny::uiOutput(ns("twin_panel"))))),
    bslib::layout_columns(col_widths = c(5, 7),
      ui_card("Profile shape: real vs twin (0 = lowest, 1 = highest possible)", plotly::plotlyOutput(ns("radar"), height = 340)),
      ui_card("Performance comparison", plotly::plotlyOutput(ns("compare"), height = 340))),
    bslib::layout_columns(col_widths = c(6, 6),
      ui_card("Changes in academic indicators", DT::DTOutput(ns("changes"))),
      ui_card("Goal seeker: what would it take?",
        shiny::sliderInput(ns("target"), "Target estimated score", 40, 100, 75, step = 1, width = "100%"),
        DT::DTOutput(ns("goal")),
        shiny::p(class = "chart-note", "Each row changes ONE habit alone, using the linear model. Changes marked unreliable or unrealistic should not be relied on."))),
    ui_card("Saved twin scenarios", DT::DTOutput(ns("saved"))))
}

mod_digital_twin_server <- function(id, con, user, latest_data, models) {
  shiny::moduleServer(id, function(input, output, session) {
    sid <- student_picker_server(input, output, session, user, latest_data)
    tv <- c(PREDICTORS, "Study_Days")
    dna <- shiny::reactive(tryCatch(run_study_dna(latest_data(), 5), error = function(e) NULL))
    rec <- shiny::reactive({ d <- latest_data(); r <- d[d$Student_ID == sid(), ]
                            shiny::validate(shiny::need(nrow(r) == 1, "No academic record found for this student.")); r })
    real <- shiny::reactive({ v <- record_inputs_list(rec()); if (is.na(v$Study_Days)) v$Study_Days <- 3; v })
    sync <- function() for (p in tv) shiny::updateSliderInput(session, paste0("t_", p), value = real()[[p]])
    shiny::observeEvent(real(), sync()); shiny::observeEvent(input$sync, sync())
    twin <- shiny::reactive({ v <- real(); for (p in tv) { x <- input[[paste0("t_", p)]]; if (!is.null(x)) v[[p]] <- x }; v }) |>
      shiny::debounce(250)
    res <- shiny::reactive(simulate_scenario(models(), real(), twin()))
    prof <- function(v) { x <- dna(); if (is.null(x)) "Not available" else predict_profile(x, v) }
    row <- function(k, v) shiny::tags$tr(shiny::tags$td(class = "text-muted", k), shiny::tags$td(shiny::strong(v)))

    output$real_panel <- shiny::renderUI({
      r <- rec(); v <- real(); p <- prof(v); pi <- profile_info(p)
      shiny::tagList(
        shiny::h5(class = "mb-1", r$Name), shiny::p(class = "text-muted small", r$Student_ID),
        shiny::div(class = "big-profile mb-2", style = sprintf("--pc:%s; padding:.7rem", pi$color),
                   shiny::strong(shiny::icon(pi$icon), " ", p)),
        shiny::tags$table(class = "table table-sm small",
          row("Actual latest score", fmt_num(r$Academic_Performance, 0)), row("Model estimate", fmt_num(res()$real_est)),
          row("Study hours / day", v$Study_Hours), row("Study days / week", v$Study_Days), row("Attendance", paste0(v$Attendance, "%")),
          row("Sleep", paste(v$Sleep_Hours, "h")), row("Assignments", paste0(v$Assignment_Completion, "%")),
          row("Previous score", v$Previous_Scores)))
    })
    output$twin_panel <- shiny::renderUI({
      x <- res(); p <- prof(twin()); pi <- profile_info(p)
      col <- if (x$diff > 0.5) COLORS$green else if (x$diff < -0.5) COLORS$red else COLORS$grey
      shiny::tagList(
        shiny::div(class = "text-center",
          shiny::div(class = "text-muted small", "Twin estimated score"),
          shiny::div(class = "big-number", style = sprintf("color:%s", COLORS$purple), fmt_num(x$sim_est)),
          shiny::div(style = sprintf("color:%s; font-weight:700", col), sprintf("%+.1f vs your real-habit estimate", x$diff)),
          if (!is.null(x$sim_rf)) shiny::div(class = "small text-muted mt-1", sprintf("Random Forest check: %.1f", x$sim_rf))),
        shiny::hr(),
        shiny::div(class = "small text-muted", "Twin learning profile"),
        shiny::div(class = "big-profile mt-1", style = sprintf("--pc:%s; padding:.7rem", pi$color), shiny::strong(shiny::icon(pi$icon), " ", p)),
        shiny::p(class = "small mt-2", pi$description),
        shiny::p(class = "small text-muted", "Study days per week changes the twin's learning profile; the score model uses the other five habits."))
    })
    norm <- function(v) vapply(tv, function(p) (v[[p]] - TWIN_LIMITS[[p]][1]) / diff(TWIN_LIMITS[[p]]), numeric(1))
    output$radar <- plotly::renderPlotly({
      th <- unname(VAR_LABELS[tv]); a <- norm(real()); b <- norm(twin())
      plotly::plot_ly(type = "scatterpolar", mode = "lines+markers", fill = "toself") |>
        plotly::add_trace(r = c(a, a[1]), theta = c(th, th[1]), name = "Real", line = list(color = "#0EA5E9"),
                          fillcolor = "rgba(14,165,233,0.2)", marker = list(color = "#0EA5E9")) |>
        plotly::add_trace(r = c(b, b[1]), theta = c(th, th[1]), name = "Twin", line = list(color = COLORS$purple, dash = "dash"),
                          fillcolor = "rgba(124,58,237,0.2)", marker = list(color = COLORS$purple)) |>
        plotly::layout(polar = list(radialaxis = list(range = c(0, 1))), legend = list(orientation = "h", y = -0.1),
                       margin = list(l = 90, r = 90, t = 30, b = 30)) |>
        style_plotly("twin_radar")
    })
    output$compare <- plotly::renderPlotly({
      x <- res(); r <- rec()
      d <- data.frame(k = factor(c("Actual score (real)", "Estimate from real habits", "Twin estimate (simulated)"),
                                 levels = c("Actual score (real)", "Estimate from real habits", "Twin estimate (simulated)")),
                      v = c(r$Academic_Performance, x$real_est, x$sim_est))
      plotly::plot_ly(d, x = ~k, y = ~v, type = "bar", text = ~sprintf("%.1f", v), textposition = "outside",
                      marker = list(color = c(COLORS$navy, "#0EA5E9", COLORS$purple))) |>
        plotly::layout(yaxis = list(title = "Score", range = c(0, 105)), xaxis = list(title = "")) |> style_plotly("twin_compare")
    })
    output$changes <- DT::renderDT({
      ch <- res()$changes; ch$Change <- round(ch$Change, 1)
      DT::formatStyle(dt_table(ch, 10, dom = "t"), "Change",
                      color = DT::styleInterval(c(-0.001, 0.001), c(COLORS$red, "#0F172A", COLORS$green)), fontWeight = "bold")
    })
    output$goal <- DT::renderDT(dt_table(goal_seek(models(), twin(), input$target), 10, dom = "t"))
    saved_v <- shiny::reactiveVal(0)
    shiny::observeEvent(input$save, {
      x <- res()
      ok <- safely_run(save_twin(con, sid(), user()$user_id, paste("Scenario", format(Sys.time(), "%d %b %H:%M")),
                                 twin(), x$real_est, x$sim_est), "Could not save")
      if (!is.null(ok)) { saved_v(saved_v() + 1); log_activity(con, user()$user_id, "TWIN_SAVED", sid()); notify("Twin scenario saved.") }
    })
    output$saved <- DT::renderDT({
      saved_v(); t <- get_twins(con, sid())
      if (nrow(t)) t$inputs <- vapply(t$inputs, function(j) { v <- jsonlite::fromJSON(j)
        sprintf("Study %sh x %sd, Att %s%%, Sleep %sh, Assign %s%%, Prev %s", v$Study_Hours, v$Study_Days, v$Attendance,
                v$Sleep_Hours, v$Assignment_Completion, v$Previous_Scores) }, character(1))
      dt_table(t, 5)
    })
  })
}
