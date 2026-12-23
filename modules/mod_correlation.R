# =====================================================================
# modules/mod_correlation.R  -  Page 8: Correlation analysis
# =====================================================================

mod_correlation_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_header("Correlation Analysis", "Pearson (linear) and Spearman (rank) correlation with academic score", "link"),
    bslib::layout_columns(col_widths = c(3, 9),
      bslib::card(bslib::card_header("Settings"), bslib::card_body(
        shiny::radioButtons(ns("method"), "Method", c("Pearson (linear relationship)" = "pearson",
                                                     "Spearman (monotonic, robust to outliers)" = "spearman")),
        shiny::selectInput(ns("xvar"), "Explain relationship for", stats::setNames(PREDICTORS, unname(VAR_LABELS[PREDICTORS]))),
        shiny::actionButton(ns("save"), "Save to analysis history", icon = shiny::icon("floppy-disk"), class = "btn-outline-primary btn-sm w-100"),
        shiny::hr(),
        shiny::h6("How to read r"),
        shiny::tags$table(class = "table table-sm small",
          shiny::tags$tr(shiny::tags$td("0.00 - 0.09"), shiny::tags$td("Negligible")),
          shiny::tags$tr(shiny::tags$td("0.10 - 0.29"), shiny::tags$td("Weak")),
          shiny::tags$tr(shiny::tags$td("0.30 - 0.49"), shiny::tags$td("Moderate")),
          shiny::tags$tr(shiny::tags$td("0.50 - 0.69"), shiny::tags$td("Strong")),
          shiny::tags$tr(shiny::tags$td("0.70 - 1.00"), shiny::tags$td("Very strong"))))),
      shiny::div(
        shiny::uiOutput(ns("explain")),
        ui_card("Correlation of each factor with academic score", DT::DTOutput(ns("table")), full_screen = FALSE),
        bslib::layout_columns(col_widths = c(7, 5),
          ui_card("Correlation matrix", plotly::plotlyOutput(ns("heat"), height = 380)),
          ui_card("Positive and negative relationships", shiny::uiOutput(ns("posneg")))))))
}

mod_correlation_server <- function(id, con, user, all_data) {
  shiny::moduleServer(id, function(input, output, session) {
    d <- shiny::reactive({ require_role(user(), c("admin", "teacher")); x <- all_data()
                           shiny::validate(shiny::need(nrow(x) >= 5, "At least 5 records are needed.")); x })
    tab <- shiny::reactive(correlation_with_target(d(), input$method))

    output$table <- DT::renderDT({
      DT::formatStyle(dt_table(tab(), 10, dom = "t"), "Significant",
                      color = DT::styleEqual(c("Yes", "No"), c(COLORS$green, COLORS$red)), fontWeight = "bold")
    })
    output$explain <- shiny::renderUI({
      x <- d()[[input$xvar]]
      ct <- suppressWarnings(stats::cor.test(x, d()$Academic_Performance, method = input$method, exact = FALSE))
      shiny::div(class = "alert alert-primary", shiny::icon("circle-info"), " ",
                 explain_correlation(unname(ct$estimate), ct$p.value, VAR_LABELS[[input$xvar]]))
    })
    output$heat <- plotly::renderPlotly({
      m <- correlation_matrix(d(), input$method)
      plotly::plot_ly(x = colnames(m), y = rownames(m), z = m, type = "heatmap", zmin = -1, zmax = 1,
                      colors = grDevices::colorRamp(c(COLORS$red, "white", COLORS$blue)),
                      text = round(m, 2), texttemplate = "%{text}", hovertemplate = "%{y} vs %{x}: %{z:.3f}<extra></extra>") |>
        plotly::layout(xaxis = list(tickangle = -30), yaxis = list(autorange = "reversed")) |>
        style_plotly(paste0("correlation_", input$method))
    })
    output$posneg <- shiny::renderUI({
      t <- tab()
      item <- function(r) shiny::tags$li(shiny::strong(r$Variable), sprintf(": r = %.3f (%s%s)", r$Coefficient,
                                         tolower(r$Strength), if (r$Significant == "Yes") ", significant" else ", not significant"))
      pos <- t[t$Direction == "Positive", ]; neg <- t[t$Direction == "Negative", ]; none <- t[t$Direction == "None", ]
      shiny::tagList(
        shiny::h6(class = "text-success", shiny::icon("arrow-up"), " Positive"),
        if (nrow(pos)) shiny::tags$ul(lapply(seq_len(nrow(pos)), function(i) item(pos[i, ]))) else shiny::p(class = "text-muted", "None"),
        shiny::h6(class = "text-danger", shiny::icon("arrow-down"), " Negative"),
        if (nrow(neg)) shiny::tags$ul(lapply(seq_len(nrow(neg)), function(i) item(neg[i, ]))) else shiny::p(class = "text-muted", "None"),
        if (nrow(none)) shiny::tagList(shiny::h6(class = "text-secondary", "Negligible"),
                                       shiny::tags$ul(lapply(seq_len(nrow(none)), function(i) item(none[i, ])))),
        shiny::p(class = "small text-muted mt-3", "Correlation measures association only. It does not show that one factor causes the other."))
    })
    shiny::observeEvent(input$save, {
      t <- tab(); s <- list(method = input$method, n = nrow(d()),
                            results = stats::setNames(as.list(t$Coefficient), t$Variable))
      ok <- safely_run(save_analysis(con, user()$user_id, "correlation", s), "Save failed")
      if (!is.null(ok)) notify("Correlation results saved to history.")
    })
  })
}
