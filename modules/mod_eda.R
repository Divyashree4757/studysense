# =====================================================================
# modules/mod_eda.R  -  Page 6: Exploratory Data Analysis
# =====================================================================

mod_eda_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_header("Exploratory Data Analysis", "Summary statistics and distributions of every variable", "magnifying-glass-chart"),
    ui_card("Descriptive statistics (all variables)", DT::DTOutput(ns("desc")),
            shiny::actionButton(ns("save"), "Save to analysis history", icon = shiny::icon("floppy-disk"),
                                class = "btn-outline-primary btn-sm mt-2"), full_screen = FALSE),
    bslib::layout_columns(col_widths = c(3, 9),
      bslib::card(bslib::card_header("Variable"), bslib::card_body(
        shiny::selectInput(ns("var"), NULL, stats::setNames(names(NUMERIC_RANGES), unname(VAR_LABELS[names(NUMERIC_RANGES)]))),
        shiny::sliderInput(ns("bins"), "Histogram bins", 5, 40, 15),
        shiny::uiOutput(ns("var_summary")))),
      bslib::layout_columns(col_widths = c(7, 5),
        ui_card("Distribution", plotly::plotlyOutput(ns("hist"), height = 330)),
        ui_card("Box plot by gender", plotly::plotlyOutput(ns("box"), height = 330)))),
    bslib::layout_columns(col_widths = c(6, 6),
      ui_card("Comparison by gender", DT::DTOutput(ns("gender"))),
      ui_card("Average score by study-hour group", DT::DTOutput(ns("groups")))),
    ui_card("Attendance vs academic performance", DT::DTOutput(ns("att"))))
}

mod_eda_server <- function(id, con, user, all_data) {
  shiny::moduleServer(id, function(input, output, session) {
    d <- shiny::reactive({ require_role(user(), c("admin", "teacher")); x <- all_data()
                           shiny::validate(shiny::need(nrow(x) > 1, "No data yet - upload a dataset first.")); x })
    desc <- shiny::reactive(descriptive_stats(d()))
    output$desc <- DT::renderDT({
      t <- desc(); t[, -1] <- round(t[, -1], 2); dt_table(t, 10, dom = "t") })

    output$var_summary <- shiny::renderUI({
      x <- d()[[input$var]]
      shiny::tags$table(class = "table table-sm small",
        lapply(list(c("Mean", fmt_num(mean(x), 2)), c("Median", fmt_num(stats::median(x), 2)),
                    c("Mode", fmt_num(stat_mode(x), 2)), c("Std. dev.", fmt_num(stats::sd(x), 2)),
                    c("Min - Max", paste(min(x), "-", max(x)))),
               function(r) shiny::tags$tr(shiny::tags$td(r[1]), shiny::tags$td(shiny::strong(r[2])))))
    })
    output$hist <- plotly::renderPlotly({
      x <- d()[[input$var]]
      plotly::plot_ly(x = x, type = "histogram", nbinsx = input$bins, name = "Count",
                      marker = list(color = COLORS$blue, line = list(color = "white", width = 1))) |>
        plotly::layout(xaxis = list(title = VAR_LABELS[[input$var]]), yaxis = list(title = "Students"),
                       shapes = list(list(type = "line", x0 = mean(x), x1 = mean(x), y0 = 0, y1 = 1, yref = "paper",
                                          line = list(color = COLORS$purple, dash = "dash")))) |>
        style_plotly(paste0("hist_", input$var))
    })
    output$box <- plotly::renderPlotly({
      dd <- d(); dd$Value <- dd[[input$var]]
      plotly::plot_ly(dd, y = ~Value, x = ~Gender, type = "box", color = ~Gender, colors = PALETTE[1:3]) |>
        plotly::layout(yaxis = list(title = VAR_LABELS[[input$var]]), showlegend = FALSE) |> style_plotly("box")
    })
    output$gender <- DT::renderDT(dt_table(group_by_gender(d()), 5, dom = "t"))
    output$groups <- DT::renderDT(dt_table(group_by_study_hours(d()), 5, dom = "t"))
    output$att    <- DT::renderDT(dt_table(attendance_groups(d()), 5, dom = "t"))

    shiny::observeEvent(input$save, {
      t <- desc(); s <- stats::setNames(lapply(seq_len(nrow(t)), function(i) as.list(round(t[i, -1], 3))), t$Variable)
      ok <- safely_run(save_analysis(con, user()$user_id, "descriptive", s), "Save failed")
      if (!is.null(ok)) notify("Descriptive statistics saved to history.")
    })
  })
}
