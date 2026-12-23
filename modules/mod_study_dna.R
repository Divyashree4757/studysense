# =====================================================================
# modules/mod_study_dna.R  -  Feature 1: Study Pattern DNA (K-Means)
# =====================================================================

mod_study_dna_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    feature_header(1, "Study Pattern DNA", "K-Means clustering discovers how students learn, from six behaviour signals.", "dna"),
    shiny::uiOutput(ns("body")))
}

mod_study_dna_server <- function(id, con, user, latest_data) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    is_staff <- shiny::reactive(!is.null(user()) && user()$role %in% c("admin", "teacher"))
    sid <- student_picker_server(input, output, session, user, latest_data)

    # Students see ONLY their own DNA report; teachers/admins also see the class views
    output$body <- shiny::renderUI({
      shiny::req(user())
      personal <- ui_card("Your learning DNA", student_picker_ui(ns), shiny::uiOutput(ns("my_profile")),
                          plotly::plotlyOutput(ns("my_radar"), height = 320))
      if (!is_staff()) return(bslib::layout_columns(col_widths = c(6, 6), personal,
        ui_card("Your six behaviour signals", shiny::uiOutput(ns("my_traits")), DT::DTOutput(ns("my_values")))))
      shiny::tagList(
        shiny::uiOutput(ns("controls")),
        shiny::uiOutput(ns("profiles")),
        bslib::layout_columns(col_widths = c(5, 7), personal,
          ui_card("Learning profiles map (PCA of six signals)", plotly::plotlyOutput(ns("pca"), height = 420),
                  shiny::p(class = "chart-note", shiny::icon("lightbulb"),
                           " Each dot is a student; students close together have similar learning behaviour."))),
        bslib::layout_columns(col_widths = c(7, 5),
          ui_card("Profile fingerprints (cluster centres, standard deviations from class mean)",
                  plotly::plotlyOutput(ns("centers"), height = 360)),
          shiny::uiOutput(ns("k_card"))),
        shiny::uiOutput(ns("cluster_table_card")))
    })

    output$my_traits <- shiny::renderUI({
      x <- dna(); r <- my_row(); z <- student_dna_z(x, r)
      shiny::div(class = "narrative mb-2", shiny::icon("dna"), " ",
                 sprintf("Why you are %s %s: ", if (grepl("^[AEIOU]", r$Profile)) "an" else "a", r$Profile), cluster_signature(z))
    })
    output$my_values <- DT::renderDT({
      r <- my_row()
      t <- data.frame(Signal = unname(DNA_LABELS[DNA_FEATURES]),
                      `Your value` = vapply(DNA_FEATURES, function(v) as.character(round(r[[v]], 1)), character(1)),
                      check.names = FALSE, row.names = NULL)
      dt_table(t, 10, dom = "t")
    })

    output$controls <- shiny::renderUI({
      shiny::req(is_staff())
      shiny::div(class = "d-flex flex-wrap gap-3 align-items-end mb-2",
        shiny::sliderInput(ns("k"), "Number of learning profiles (k)", 3, 6, 5, step = 1, width = "300px"),
        shiny::p(class = "small text-muted mb-3", "Signals: study hours, study days per week, sleep, attendance, assignment completion, score (latest record per student, standardised)."))
    })
    k <- shiny::reactive(if (is_staff()) input$k %||% 5 else 5)
    dna <- shiny::reactive({
      shiny::req(user())
      d <- latest_data(); shiny::validate(shiny::need(nrow(d) >= 15, "Not enough students for clustering."))
      tryCatch(run_study_dna(d, k()), error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e))))
    })

    output$profiles <- shiny::renderUI({
      x <- dna(); cz <- x$centers_z
      shiny::div(class = "profile-grid", lapply(seq_len(nrow(x$centers)), function(i) {
        cl <- x$centers$Cluster[i]; nm <- x$centers$Profile[i]; pi <- profile_info(nm)
        shiny::div(class = "profile-card", style = sprintf("--pc:%s", pi$color),
          shiny::div(class = "pc-icon", shiny::icon(pi$icon)),
          shiny::h6(nm), shiny::div(class = "pc-count", sprintf("%d students (%.0f%%)", x$centers$Students[i],
                                                               100 * x$centers$Students[i] / sum(x$centers$Students))),
          shiny::p(pi$description),
          shiny::div(class = "pc-sig", shiny::icon("chart-simple"), " ", cluster_signature(cz[cl, ])))
      }))
    })

    my_row <- shiny::reactive({ x <- dna(); s <- sid(); r <- x$data[x$data$Student_ID == s, ]
                               shiny::validate(shiny::need(nrow(r) == 1, "No record for this student.")); r })
    output$my_profile <- shiny::renderUI({
      r <- my_row(); pi <- profile_info(r$Profile)
      shiny::div(class = "big-profile mt-2", style = sprintf("--pc:%s", pi$color),
        shiny::h4(shiny::icon(pi$icon), " ", r$Profile),
        shiny::p(sprintf("%s (%s)", r$Name, r$Student_ID)), shiny::p(pi$description))
    })
    output$my_radar <- plotly::renderPlotly({
      x <- dna(); r <- my_row()
      zs <- student_dna_z(x, r); zc <- x$centers_z[r$Cluster, ]
      th <- unname(DNA_LABELS[DNA_FEATURES])
      p <- plotly::plot_ly(type = "scatterpolar", mode = "lines+markers", fill = "toself")
      if (is_staff()) p <- plotly::add_trace(p, r = c(zc, zc[1]), theta = c(th, th[1]), name = paste(r$Profile, "average"),
                          line = list(color = "#94A3B8"), fillcolor = "rgba(148,163,184,0.2)", marker = list(color = "#94A3B8"))
      p |>
        plotly::add_trace(r = c(zs, zs[1]), theta = c(th, th[1]), name = if (is_staff()) "This student" else "Your DNA",
                          line = list(color = COLORS$purple), fillcolor = "rgba(124,58,237,0.25)", marker = list(color = COLORS$purple)) |>
        plotly::layout(polar = list(radialaxis = list(range = c(-3, 3), tickvals = c(-2, 0, 2))),
                       legend = list(orientation = "h", y = -0.15), margin = list(l = 70, r = 70, t = 30, b = 30)) |> style_plotly("my_dna")
    })

    output$pca <- plotly::renderPlotly({
      x <- dna(); sc <- x$pca$x[, 1:2]; d <- x$data
      cols <- stats::setNames(vapply(unique(d$Profile), function(p) profile_info(p)$color, character(1)), unique(d$Profile))
      hover <- if (is_staff()) paste0(d$Student_ID, " - ", d$Name, "<br>", d$Profile, "<br>Score: ", d$Academic_Performance)
               else paste0(d$Profile)
      p <- plotly::plot_ly(x = sc[, 1], y = sc[, 2], color = d$Profile, colors = cols, type = "scatter", mode = "markers",
                           text = hover, hoverinfo = "text", marker = list(size = 9, opacity = .8))
      if (!is_staff()) {
        me <- match(sid(), d$Student_ID)
        if (!is.na(me)) p <- plotly::add_markers(p, x = sc[me, 1], y = sc[me, 2], inherit = FALSE, name = "You",
                                                  marker = list(size = 18, symbol = "star", color = "#0F172A"))
      }
      p |> plotly::layout(xaxis = list(title = sprintf("Component 1 (%.0f%% of variation)", 100 * x$pca_var[1])),
                          yaxis = list(title = sprintf("Component 2 (%.0f%% of variation)", 100 * x$pca_var[2])),
                          legend = list(orientation = "h", y = -0.2)) |> style_plotly("dna_map")
    })

    output$centers <- plotly::renderPlotly({
      x <- dna(); cz <- x$centers_z; nm <- x$profile_names
      p <- plotly::plot_ly()
      for (i in seq_len(nrow(cz))) p <- plotly::add_bars(p, x = unname(DNA_LABELS[DNA_FEATURES]), y = cz[i, ], name = nm[i],
                                                         marker = list(color = profile_info(nm[i])$color))
      p |> plotly::layout(barmode = "group", yaxis = list(title = "Standard deviations from class mean", zeroline = TRUE),
                          xaxis = list(categoryorder = "array", categoryarray = unname(DNA_LABELS[DNA_FEATURES])),
                          legend = list(orientation = "h", y = -0.2)) |> style_plotly("profile_fingerprints")
    })

    output$k_card <- shiny::renderUI({
      shiny::req(is_staff())
      ui_card("Choosing k: elbow and silhouette", plotly::plotlyOutput(ns("k_plot"), height = 300),
              shiny::p(class = "chart-note", shiny::textOutput(ns("k_note"), inline = TRUE)))
    })
    kk <- shiny::reactive({ shiny::req(is_staff()); dna_choose_k(latest_data()) })
    output$k_plot <- plotly::renderPlotly({
      d <- kk()
      plotly::plot_ly(d, x = ~k) |>
        plotly::add_lines(y = ~within_ss, name = "Within-cluster sum of squares", line = list(color = COLORS$blue)) |>
        plotly::add_lines(y = ~silhouette, name = "Average silhouette", yaxis = "y2", line = list(color = COLORS$purple, dash = "dash")) |>
        plotly::layout(xaxis = list(title = "k", dtick = 1), yaxis = list(title = "Within SS"),
                       yaxis2 = list(overlaying = "y", side = "right", title = "Silhouette"),
                       legend = list(orientation = "h", y = -0.3)) |> style_plotly("choose_k")
    })
    output$k_note <- shiny::renderText({
      x <- dna(); sprintf(" Current k = %d, average silhouette %.2f (above 0.25 = clear structure; 0.1-0.25 = overlapping groups, typical for behaviour data).",
                          x$k, x$silhouette)
    })
    output$cluster_table_card <- shiny::renderUI({
      shiny::req(is_staff())
      ui_card("Profile averages (original units)", DT::DTOutput(ns("ctab")))
    })
    output$ctab <- DT::renderDT({
      t <- dna()$centers; t <- t[, c("Profile", "Students", DNA_FEATURES)]
      t[DNA_FEATURES] <- lapply(t[DNA_FEATURES], round, 1)
      names(t) <- c("Profile", "Students", unname(DNA_LABELS[DNA_FEATURES]))
      dt_table(t, 10, dom = "t")
    })
  })
}
