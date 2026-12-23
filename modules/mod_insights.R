# =====================================================================
# modules/mod_insights.R  -  Page 11: Student performance insights
# =====================================================================

mod_insights_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_header("Performance Insights", "Observations generated from the actual data", "lightbulb"),
    shiny::uiOutput(ns("cards")),
    bslib::layout_columns(col_widths = c(6, 6),
      ui_card("Students who may need academic support", shiny::p(class = "small text-muted",
              "Score below 55 or attendance below 60%."), DT::DTOutput(ns("support")),
              shiny::downloadButton(ns("dl_support"), "Download list", class = "btn-outline-primary btn-sm mt-2")),
      ui_card("Unusual performance patterns", shiny::p(class = "small text-muted",
              "Scores very different from what the multiple regression model expects from their habits."),
              DT::DTOutput(ns("unusual")))),
    bslib::layout_columns(col_widths = c(6, 6),
      ui_card("Study-hour patterns", DT::DTOutput(ns("study"))),
      ui_card("Attendance trends", DT::DTOutput(ns("att")))))
}

mod_insights_server <- function(id, con, user, all_data) {
  shiny::moduleServer(id, function(input, output, session) {
    d <- shiny::reactive({ require_role(user(), c("admin", "teacher")); x <- all_data()
                           shiny::validate(shiny::need(nrow(x) >= 10, "At least 10 records are needed.")); x })
    output$cards <- shiny::renderUI({
      ins <- generate_insights(d())
      shiny::div(class = "insight-grid", lapply(seq_len(nrow(ins)), function(i)
        shiny::div(class = "insight-card", shiny::div(class = "insight-icon", shiny::icon(ins$Icon[i])),
                   shiny::div(shiny::div(class = "insight-cat", ins$Category[i]), shiny::p(ins$Insight[i])))))
    })
    support <- shiny::reactive(students_needing_support(d()))
    output$support <- DT::renderDT(dt_table(support(), 8))
    output$unusual <- DT::renderDT(dt_table(unusual_students(d()), 8))
    output$study   <- DT::renderDT(dt_table(group_by_study_hours(d()), 5, dom = "t"))
    output$att     <- DT::renderDT(dt_table(attendance_groups(d()), 5, dom = "t"))
    output$dl_support <- shiny::downloadHandler(filename = function() paste0("students_needing_support_", Sys.Date(), ".csv"),
      content = function(file) utils::write.csv(support(), file, row.names = FALSE))
  })
}
