# =====================================================================
# modules/mod_anomaly.R  -  Feature 4: Academic Anomaly Detector
# =====================================================================

mod_anomaly_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    feature_header(4, "Academic Anomaly Detector", "Finds unusual combinations of learning behaviour and performance.", "satellite-dish"),
    disclaimer("An anomaly is a signal to look closer and talk to the student, never a judgement about them.", "hand-holding-heart", "alert-info"),
    shiny::uiOutput(ns("kpis")),
    bslib::layout_columns(col_widths = c(7, 5),
      ui_card("Expected vs actual score (residual analysis)", plotly::plotlyOutput(ns("scatter"), height = 380),
              shiny::p(class = "chart-note", shiny::icon("lightbulb"),
                       " Students far from the diagonal score very differently from what their habits predict.")),
      ui_card("Anomalies by type", plotly::plotlyOutput(ns("types"), height = 380))),
    bslib::card(bslib::card_header(class = "d-flex flex-wrap gap-2 align-items-center", "Detected anomalies",
        shiny::div(class = "ms-auto d-flex gap-2",
          shiny::selectInput(ns("sev"), NULL, c("All severities" = "", SEVERITY_LEVELS), width = "160px"),
          shiny::uiOutput(ns("type_filter")))),
      bslib::card_body(shiny::p(class = "small text-muted", "Click a row to see the student's profile and the visual explanation."),
                       DT::DTOutput(ns("table")))),
    shiny::uiOutput(ns("detail")))
}

mod_anomaly_server <- function(id, con, user, latest_data, history_data) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    a <- shiny::reactive({
      require_role(user(), c("admin", "teacher"))
      tryCatch(detect_anomalies(latest_data(), history_data()), error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e))))
    })
    output$type_filter <- shiny::renderUI(shiny::selectInput(ns("type"), NULL, c("All types" = "", sort(unique(a()$Type))), width = "220px"))
    shown <- shiny::reactive({
      x <- a(); if (nzchar(input$sev %||% "")) x <- x[x$Severity == input$sev, ]
      if (nzchar(input$type %||% "")) x <- x[x$Type == input$type, ]; x
    })
    output$kpis <- shiny::renderUI({
      x <- a(); n <- function(s) sum(x$Severity == s)
      shiny::div(class = "kpi-grid",
        kpi_card("Students flagged", length(unique(x$Student_ID)), "user-tag", COLORS$navy,
                 sprintf("of %d students", nrow(latest_data()))),
        kpi_card("High severity", n("High"), "circle-exclamation", COLORS$red),
        kpi_card("Medium severity", n("Medium"), "triangle-exclamation", COLORS$amber),
        kpi_card("Low severity", n("Low"), "circle-info", COLORS$grey))
    })
    output$scatter <- plotly::renderPlotly({
      f <- attr(a(), "fitted"); flagged <- f$Student_ID %in% a()$Student_ID[a()$Type %in% c("Lower than predicted", "Higher than predicted")]
      plotly::plot_ly(f, x = ~Expected, y = ~Actual, type = "scatter", mode = "markers",
                      color = ifelse(flagged, "Residual anomaly", "Within expected range"),
                      colors = c("Residual anomaly" = COLORS$red, "Within expected range" = "#94A3B8"),
                      text = ~sprintf("%s - %s<br>Expected %.0f, actual %.0f<br>Std. residual %.2f", Student_ID, Name, Expected, Actual, Std_Residual),
                      hoverinfo = "text", marker = list(size = 9, opacity = .8)) |>
        plotly::add_lines(x = c(20, 100), y = c(20, 100), inherit = FALSE, name = "Perfect agreement",
                          line = list(dash = "dash", color = COLORS$navy)) |>
        plotly::layout(xaxis = list(title = "Expected score (model)"), yaxis = list(title = "Actual score"),
                       legend = list(orientation = "h", y = -0.2)) |> style_plotly("anomaly_scatter")
    })
    output$types <- plotly::renderPlotly({
      x <- a(); t <- as.data.frame(table(Type = x$Type, Severity = x$Severity))
      p <- plotly::plot_ly()
      for (s in SEVERITY_LEVELS) { d <- t[t$Severity == s, ]
        p <- plotly::add_bars(p, y = d$Type, x = d$Freq, name = s, orientation = "h",
                              marker = list(color = c(Low = "#94A3B8", Medium = COLORS$amber, High = COLORS$red)[[s]])) }
      p |> plotly::layout(barmode = "stack", xaxis = list(title = "Count"), yaxis = list(title = ""),
                          legend = list(orientation = "h", y = -0.2)) |> style_plotly("anomaly_types")
    })
    output$table <- DT::renderDT({
      x <- shown()[, c("Severity", "Student_ID", "Name", "Type", "Reason")]
      DT::formatStyle(dt_table(x, 10), "Severity",
                      color = DT::styleEqual(SEVERITY_LEVELS, c("#64748B", COLORS$amber, COLORS$red)), fontWeight = "bold")
    })
    sel <- shiny::reactive({ i <- input$table_rows_selected; x <- shown(); if (length(i)) x[i, ] else NULL })
    output$detail <- shiny::renderUI({
      s <- sel(); if (is.null(s)) return(NULL)
      bslib::layout_columns(col_widths = c(5, 7),
        ui_card(paste("Anomaly detail:", s$Name), full_screen = FALSE,
          shiny::p(shiny::span(class = paste0("sev-", s$Severity), shiny::icon("flag"), " ", as.character(s$Severity), " severity")),
          shiny::h6(s$Type), shiny::p(s$Reason),
          shiny::div(class = "alert alert-light border small", shiny::strong("Suggested area for improvement: "), s$Suggestion),
          shiny::uiOutput(ns("other_flags"))),
        ui_card("Visual explanation: this student vs class median", plotly::plotlyOutput(ns("explain"), height = 300)))
    })
    output$other_flags <- shiny::renderUI({
      s <- sel(); shiny::req(s); o <- a()[a()$Student_ID == s$Student_ID, ]
      if (nrow(o) < 2) return(NULL)
      shiny::p(class = "small text-muted", "All flags for this student: ", paste(o$Type, collapse = "; "))
    })
    output$explain <- plotly::renderPlotly({
      s <- sel(); shiny::req(s); d <- latest_data(); r <- d[d$Student_ID == s$Student_ID, ]
      v <- c(PREDICTORS, "Academic_Performance")
      z <- vapply(v, function(c) (r[[c]] - stats::median(d[[c]])) / stats::sd(d[[c]]), numeric(1))
      plotly::plot_ly(x = z, y = unname(VAR_LABELS[v]), type = "bar", orientation = "h",
                      marker = list(color = ifelse(z >= 0, COLORS$blue, COLORS$red)),
                      text = sprintf("%s: %s (class median %s)", unname(VAR_LABELS[v]), round(unlist(r[v]), 1),
                                     round(vapply(v, function(c) stats::median(d[[c]]), numeric(1)), 1)), hoverinfo = "text") |>
        plotly::layout(xaxis = list(title = "Standard deviations from class median", zeroline = TRUE), yaxis = list(title = "")) |>
        style_plotly("anomaly_explanation")
    })
  })
}
