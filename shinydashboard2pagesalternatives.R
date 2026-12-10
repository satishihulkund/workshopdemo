library(shiny)
library(shinydashboard)
library(dplyr)
library(gtsummary)

param_choices <- ex_advs |>
  filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |>
  distinct(PARAMCD) |>
  arrange(PARAMCD) |>
  pull(PARAMCD) |>
  as.character()

ui <- dashboardPage(
  header = dashboardHeader(title = "Events and vital signs"),
  
  # Both inputs stay visible in the sidebar on every page
  sidebar = dashboardSidebar(
    sidebarMenu(
      id = "page",
      menuItem("Adverse events", tabName = "events", icon = icon("chart-bar"), selected = TRUE),
      menuItem("Vital signs table", tabName = "vitals", icon = icon("table")),
      menuItem("Subject level",tabName = "subject")
    ),
    sliderInput("top_n", "Number of event terms",
                min = 1, max = 10, value = 8, step = 1),
    selectInput("paramcd", "Vital sign (PARAMCD)",
                choices = param_choices, selected = "DIABP")
  ),
  
  body = dashboardBody(
    tabItems(
      tabItem(tabName = "events", plotOutput("event_plot", height = "650px")),
      tabItem(tabName = "vitals", gt::gt_output("visit_table"))
    )
  )
)

server <- function(input, output) {
  output$event_plot <- renderPlot({
    plot_top_events(ex_adae, top_n = input$top_n)
  })
  
  output$visit_table <- gt::render_gt({
    summary_by_visit(ex_advs, paramcd = input$paramcd)
  })
}

shinyApp(ui = ui, server = server)