# =====================================================================
# modules/mod_visualization.R  -  Page 7: Ten interactive charts
# Hover for details, drag to zoom, double-click to reset, camera icon
# to download a PNG. All charts react to the filters in the sidebar.
# =====================================================================

mod_visualization_ui <- function(id) {
  ns <- shiny::NS(id)
  chart <- function(n, title, out, note) ui_card(paste0(n, ". ", title),
    plotly::plotlyOutput(ns(out), height = 330), shiny::p(class = "chart-note", shiny::icon("lightbulb"), note))
  shiny::tagList(
    page_header("Data Visualization", "Interactive charts - hover, zoom and download", "chart-line"),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(title = "Filters", width = 260, filter_controls(ns),
                               shiny::uiOutput(ns("n_shown"))),
      bslib::layout_columns(col_widths = c(6, 6),
        chart(1, "Study hours vs academic performance", "c1", "Each dot is a student. An upward pattern means more study hours go with higher scores."),
        chart(2, "Study hours distribution", "c2", "Shows how many students study for each number of hours.")),
      bslib::layout_columns(col_widths = c(6, 6),
        chart(3, "Average score by study-hour group", "c3", "Compares the mean score of students grouped by daily study hours."),
        chart(4, "Attendance vs performance", "c4", "Checks whether students who attend more classes score higher.")),
      bslib::layout_columns(col_widths = c(6, 6),
        chart(5, "Sleep hours vs performance", "c5", "A curved pattern would suggest too little or too much sleep is linked to lower scores."),
        chart(6, "Assignment completion vs performance", "c6", "Relationship between submitting assignments and exam score.")),
      bslib::layout_columns(col_widths = c(6, 6),
        chart(7, "Correlation matrix heatmap", "c7", "Blue = positive, red = negative. Values close to +1/-1 are strong relationships."),
        chart(8, "Academic score distribution (box plot)", "c8", "The box holds the middle 50% of scores; dots outside the whiskers are outliers.")),
      bslib::layout_columns(col_widths = c(6, 6),
        chart(9, "Student performance categories", "c9", "Share of students in each score band."),
        chart(10, "Study hours vs average marks - regression line", "c10", "Average score at each study hour, with the fitted regression line and 95% confidence band."))))
}

mod_visualization_server <- function(id, con, user, all_data, db_version) {
  shiny::moduleServer(id, function(input, output, session) {
    filter_server_logic(input, session, con, db_version)
    d <- shiny::reactive({
      require_role(user(), c("admin", "teacher"))
      x <- apply_filters(all_data(), input$f_gender, input$f_hours, input$f_dataset)
      shiny::validate(shiny::need(nrow(x) >= 3, "Not enough data for the selected filters."))
      x
    })
    output$n_shown <- shiny::renderUI(shiny::p(class = "small text-muted mt-2", sprintf("Showing %d records", nrow(d()))))

    hover <- ~paste0(Student_ID, " - ", Name, "<br>Study: ", Study_Hours, " h | Attendance: ", Attendance,
                     "%<br>Sleep: ", Sleep_Hours, " h | Score: ", Academic_Performance)
    scatter <- function(df, xvar, fname) {
      fit <- stats::lm(stats::as.formula(paste("Academic_Performance ~", xvar)), df)
      xs <- seq(min(df[[xvar]]), max(df[[xvar]]), length.out = 50)
      nd <- stats::setNames(data.frame(xs), xvar)
      r <- stats::cor(df[[xvar]], df$Academic_Performance)
      plotly::plot_ly(df, x = stats::as.formula(paste0("~", xvar)), y = ~Academic_Performance, type = "scatter",
                      mode = "markers", text = hover, hoverinfo = "text", color = ~Gender, colors = PALETTE[1:3],
                      marker = list(size = 8, opacity = .75)) |>
        plotly::add_lines(x = xs, y = stats::predict(fit, nd), inherit = FALSE, name = sprintf("Trend (r = %.2f)", r),
                          line = list(color = COLORS$navy, width = 3)) |>
        plotly::layout(xaxis = list(title = VAR_LABELS[[xvar]]), yaxis = list(title = "Academic score"),
                       legend = list(orientation = "h", y = -0.25)) |>
        style_plotly(fname)
    }
    output$c1 <- plotly::renderPlotly(scatter(d(), "Study_Hours", "study_vs_score"))
    output$c2 <- plotly::renderPlotly({
      plotly::plot_ly(d(), x = ~Study_Hours, type = "histogram", nbinsx = 15,
                      marker = list(color = COLORS$blue, line = list(color = "white", width = 1))) |>
        plotly::layout(xaxis = list(title = "Study hours per day"), yaxis = list(title = "Students")) |>
        style_plotly("study_hours_histogram")
    })
    output$c3 <- plotly::renderPlotly({
      g <- group_by_study_hours(d())
      plotly::plot_ly(g, x = ~Study_Group, y = ~Avg_Score, type = "bar", text = ~paste0(Avg_Score, " (n=", Students, ")"),
                      textposition = "outside", hoverinfo = "text", marker = list(color = PALETTE[seq_len(nrow(g))])) |>
        plotly::layout(xaxis = list(title = "Daily study hours"), yaxis = list(title = "Average score", range = c(0, 100))) |>
        style_plotly("avg_score_by_group")
    })
    output$c4 <- plotly::renderPlotly(scatter(d(), "Attendance", "attendance_vs_score"))
    output$c5 <- plotly::renderPlotly(scatter(d(), "Sleep_Hours", "sleep_vs_score"))
    output$c6 <- plotly::renderPlotly(scatter(d(), "Assignment_Completion", "assignments_vs_score"))
    output$c7 <- plotly::renderPlotly({
      m <- correlation_matrix(d())
      plotly::plot_ly(x = colnames(m), y = rownames(m), z = m, type = "heatmap", zmin = -1, zmax = 1,
                      colors = grDevices::colorRamp(c(COLORS$red, "white", COLORS$blue)),
                      text = round(m, 2), texttemplate = "%{text}", hovertemplate = "%{y} vs %{x}: %{z:.3f}<extra></extra>") |>
        plotly::layout(xaxis = list(tickangle = -30), yaxis = list(autorange = "reversed")) |>
        style_plotly("correlation_heatmap")
    })
    output$c8 <- plotly::renderPlotly({
      dd <- d(); dd$Group <- study_group(dd$Study_Hours)
      plotly::plot_ly(dd, y = ~Academic_Performance, x = ~Group, type = "box", color = ~Group, colors = PALETTE[1:4],
                      boxpoints = "outliers") |>
        plotly::add_trace(y = ~Academic_Performance, x = I("All students"), type = "box", name = "All",
                          marker = list(color = COLORS$navy), line = list(color = COLORS$navy), inherit = FALSE) |>
        plotly::layout(xaxis = list(title = ""), yaxis = list(title = "Academic score"), showlegend = FALSE) |>
        style_plotly("score_boxplot")
    })
    output$c9 <- plotly::renderPlotly({
      t <- as.data.frame(table(Category = performance_category(d()$Academic_Performance)))
      t <- t[t$Freq > 0, ]
      plotly::plot_ly(t, labels = ~Category, values = ~Freq, type = "pie", hole = .45, textinfo = "label+percent",
                      marker = list(colors = c(COLORS$red, COLORS$amber, COLORS$blue, COLORS$green)[as.integer(t$Category)])) |>
        plotly::layout(showlegend = FALSE) |> style_plotly("performance_categories")
    })
    output$c10 <- plotly::renderPlotly({
      dd <- d(); dd$Hour <- round(dd$Study_Hours)
      avg <- stats::aggregate(Academic_Performance ~ Hour, dd, mean)
      fit <- stats::lm(Academic_Performance ~ Study_Hours, dd)
      xs <- seq(min(dd$Study_Hours), max(dd$Study_Hours), length.out = 60)
      pr <- stats::predict(fit, data.frame(Study_Hours = xs), interval = "confidence")
      plotly::plot_ly() |>
        plotly::add_ribbons(x = xs, ymin = pr[, "lwr"], ymax = pr[, "upr"], name = "95% CI",
                            fillcolor = "rgba(124,58,237,0.15)", line = list(color = "transparent")) |>
        plotly::add_lines(x = xs, y = pr[, "fit"], name = regression_equation(fit, 2), line = list(color = COLORS$purple, width = 3)) |>
        plotly::add_markers(data = avg, x = ~Hour, y = ~Academic_Performance, name = "Average marks",
                            marker = list(color = COLORS$blue, size = 11)) |>
        plotly::layout(xaxis = list(title = "Study hours per day"), yaxis = list(title = "Average academic score"),
                       legend = list(orientation = "h", y = -0.25)) |>
        style_plotly("regression_line")
    })
  })
}
