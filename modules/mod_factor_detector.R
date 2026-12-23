# =====================================================================
# modules/mod_factor_detector.R  -  Feature 3: Hidden Performance Factor Detector
# =====================================================================

mod_factor_detector_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    feature_header(3, "Hidden Performance Factor Detector",
                   "Which habits really matter once the others are taken into account?", "magnifying-glass-chart"),
    shiny::uiOutput(ns("kpis")),
    bslib::layout_columns(col_widths = c(7, 5),
      ui_card("Raw vs independent strength of each factor",
        plotly::plotlyOutput(ns("dumbbell"), height = 340),
        shiny::p(class = "chart-note", shiny::icon("lightbulb"),
          " Grey = correlation on its own. Purple = partial correlation, with every other factor held constant. A big gap means the factor's apparent effect is shared with other habits.")),
      ui_card("Automatically generated insights", shiny::uiOutput(ns("insights")))),
    bslib::layout_columns(col_widths = c(5, 7),
      ui_card("Standardised regression coefficients (beta)", plotly::plotlyOutput(ns("beta"), height = 320),
              shiny::p(class = "chart-note", "Effect of a one-standard-deviation increase in each factor, in standard deviations of score.")),
      ui_card("Correlation heatmap (including study consistency)",
              shiny::radioButtons(ns("method"), NULL, c("Pearson" = "pearson", "Spearman" = "spearman"), inline = TRUE),
              plotly::plotlyOutput(ns("heat"), height = 320))),
    bslib::layout_columns(col_widths = c(5, 7),
      ui_card("Curved relationships", shiny::uiOutput(ns("curve_pick")), plotly::plotlyOutput(ns("curve"), height = 300)),
      ui_card("Full factor table", DT::DTOutput(ns("table")))))
}

mod_factor_detector_server <- function(id, con, user, latest_data) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    f <- shiny::reactive({
      require_role(user(), c("admin", "teacher"))
      tryCatch(detect_factors(latest_data()), error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e))))
    })
    output$kpis <- shiny::renderUI({
      x <- f(); top <- x[1, ]
      shiny::div(class = "kpi-grid",
        kpi_card("Strongest independent factor", top$Factor, "crown", COLORS$purple, sprintf("partial r = %.2f", top$Partial_r)),
        kpi_card("Genuine drivers", sum(x$Verdict == "Genuine driver"), "circle-check", COLORS$green, "significant alone and together"),
        kpi_card("Explained by others", sum(x$Verdict == "Explained by other factors"), "people-arrows", COLORS$amber, "apparent effect is shared"),
        kpi_card("Curved patterns", sum(!is.na(x$Optimum)), "bezier-curve", COLORS$blue, "an optimum value exists"))
    })
    output$dumbbell <- plotly::renderPlotly({
      x <- f(); x <- x[order(x$Pearson_r), ]; lv <- x$Factor
      p <- plotly::plot_ly()
      for (i in seq_len(nrow(x))) p <- plotly::add_segments(p, x = x$Pearson_r[i], xend = x$Partial_r[i], y = x$Factor[i], yend = x$Factor[i],
                                                            line = list(color = "#CBD5E1", width = 4), showlegend = FALSE, hoverinfo = "none")
      p |> plotly::add_markers(x = x$Pearson_r, y = x$Factor, name = "Correlation alone", marker = list(color = "#94A3B8", size = 13),
                               text = sprintf("%s<br>r = %.3f", x$Factor, x$Pearson_r), hoverinfo = "text") |>
        plotly::add_markers(x = x$Partial_r, y = x$Factor, name = "Independent (partial)", marker = list(color = COLORS$purple, size = 13),
                            text = sprintf("%s<br>partial r = %.3f<br>%s", x$Factor, x$Partial_r, x$Verdict), hoverinfo = "text") |>
        plotly::layout(yaxis = list(title = "", categoryorder = "array", categoryarray = lv),
                       xaxis = list(title = "Correlation with academic score", range = c(-0.3, 1), zeroline = TRUE),
                       legend = list(orientation = "h", y = -0.2)) |> style_plotly("hidden_factors")
    })
    output$insights <- shiny::renderUI({
      shiny::tags$ul(class = "insight-list", lapply(factor_insights(f()), function(t) shiny::tags$li(shiny::icon("lightbulb"), shiny::span(t))))
    })
    output$beta <- plotly::renderPlotly({
      x <- f(); x <- x[order(x$Std_Beta), ]
      plotly::plot_ly(x, x = ~Std_Beta, y = ~factor(Factor, levels = Factor), type = "bar", orientation = "h",
                      marker = list(color = ifelse(x$Partial_p < 0.05, COLORS$blue, "#CBD5E1")),
                      text = ~sprintf("%.2f", Std_Beta), textposition = "outside") |>
        plotly::layout(xaxis = list(title = "Standardised beta", range = c(min(0, min(x$Std_Beta)) - 0.1, max(x$Std_Beta) * 1.3)),
                       yaxis = list(title = "")) |> style_plotly("std_beta")
    })
    output$heat <- plotly::renderPlotly({
      d <- latest_data(); v <- c(intersect(FACTOR_VARS, names(d)), "Academic_Performance")
      m <- stats::cor(d[, v], method = input$method, use = "pairwise.complete.obs")
      dimnames(m) <- list(unname(VAR_LABELS[v]), unname(VAR_LABELS[v]))
      plotly::plot_ly(x = colnames(m), y = rownames(m), z = m, type = "heatmap", zmin = -1, zmax = 1,
                      colors = grDevices::colorRamp(c(COLORS$red, "white", COLORS$blue)),
                      text = round(m, 2), texttemplate = "%{text}", hovertemplate = "%{y} vs %{x}: %{z:.3f}<extra></extra>") |>
        plotly::layout(xaxis = list(tickangle = -30), yaxis = list(autorange = "reversed")) |> style_plotly("factor_heatmap")
    })
    output$curve_pick <- shiny::renderUI({
      x <- f(); ch <- stats::setNames(x$var, x$Factor)
      sel <- if (any(!is.na(x$Optimum))) x$var[!is.na(x$Optimum)][1] else x$var[1]
      shiny::selectInput(ns("cvar"), NULL, ch, selected = sel, width = "260px")
    })
    output$curve <- plotly::renderPlotly({
      v <- input$cvar; shiny::req(v); d <- latest_data(); d <- d[!is.na(d[[v]]), ]
      q <- stats::lm(stats::as.formula(sprintf("Academic_Performance ~ %s + I(%s^2)", v, v)), d)
      xs <- seq(min(d[[v]]), max(d[[v]]), length.out = 60); nd <- stats::setNames(data.frame(xs), v)
      row <- f()[f()$var == v, ]
      plotly::plot_ly(x = d[[v]], y = d$Academic_Performance, type = "scatter", mode = "markers", name = "Students",
                      marker = list(color = "#94A3B8", opacity = .6)) |>
        plotly::add_lines(x = xs, y = stats::predict(q, nd), name = sprintf("Curved fit (curve p = %.3f)", row$Curve_p),
                          line = list(color = COLORS$purple, width = 3), inherit = FALSE) |>
        plotly::layout(xaxis = list(title = VAR_LABELS[[v]]), yaxis = list(title = "Academic score"),
                       legend = list(orientation = "h", y = -0.25)) |> style_plotly("curved_relationship")
    })
    output$table <- DT::renderDT({
      x <- f()
      t <- data.frame(Factor = x$Factor, Pearson_r = round(x$Pearson_r, 3), Spearman_rho = round(x$Spearman_rho, 3),
                      Partial_r = round(x$Partial_r, 3), Partial_p = fmt_p_table(x$Partial_p), Std_Beta = round(x$Std_Beta, 3),
                      Curve_p = fmt_p_table(x$Curve_p), Optimum = round(x$Optimum, 1), Verdict = x$Verdict)
      dt_table(t, 10, dom = "t")
    })
  })
}
