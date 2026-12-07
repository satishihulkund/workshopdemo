# Adverse events and vital signs | One page with a shared treatment filter
# Install once: install.packages(c("shiny", "shinydashboard", "dplyr", "tidyr", "ggplot2", "formatters", "gt"))
# Stop any running app, then run shiny::runApp(file.choose(), launch.browser = TRUE)
# and select this script.

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)

ex_adae <- formatters::ex_adae |>
  mutate(ACTARM = as.factor(ACTARM))
ex_advs <- formatters::ex_advs

# Match treatment labels across the actual arm in ADAE and the planned arm in ADVS.
treatment_choices <- sort(unique(c(as.character(ex_adae$ACTARM),
                                   as.character(ex_advs$ARM))))

# Populate the dropdown with parameter codes that have a visit and treatment arm.
param_choices <- ex_advs |>
  filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |>
  distinct(PARAMCD) |>
  arrange(PARAMCD) |>
  pull(PARAMCD) |>
  as.character()


# 3. UI. dashboardPage() combines the header, sidebar, and body.
ui <- dashboardPage(
 
   header = dashboardHeader(title = "Events and vital signs"),
  
  # Treatment controls both outputs. Top N and PARAMCD each control one output.
  sidebar = dashboardSidebar(
    checkboxGroupInput("treatments", "Treatment arms",
                       choices = treatment_choices, selected = treatment_choices),
    sliderInput("top_n", "Number of event terms",
                min = 1, max = 10, value = 8, step = 1),
    selectInput("paramcd", "Vital sign (PARAMCD)",
                choices = param_choices, selected = "DIABP")
  ),
  
  # Two equal columns on a single page, including in a narrow RStudio Viewer.
  body = dashboardBody(
    div(
      style = "display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 12px;",
      div(style = "overflow-x: auto;",
          div(style = "min-width: 360px;", plotOutput("event_plot", height = "650px"))),
      div(style = "max-height: 650px; overflow: auto;", gt::gt_output("visit_table"))
    )
  )
)

# 4. Server. Each output calls selected_treatments(), so either responds to a checkbox change.
server <- function(input, output) {
  
  selected_treatments <- reactive({
    validate(need(length(input$treatments) > 0L, "Select at least one treatment arm."))
    input$treatments
  })
  
  output$event_plot <- renderPlot({
    arms <- selected_treatments()
    events <- ex_adae |> filter(ACTARM %in% arms)
    validate(need(any(!is.na(events$AEDECOD)), "No adverse events for the selected arms."))
    plot_top_events(events, top_n = input$top_n)
  })
  
  output$visit_table <- gt::render_gt({
    req(input$paramcd)
    arms <- selected_treatments()
    vitals <- ex_advs |>
      filter(ARM %in% arms, !is.na(AVISITN), !is.na(AVISIT))
    validate(need(input$paramcd %in% vitals$PARAMCD,
                  "No visits for this parameter in the selected arms."))
    summary_by_visit(vitals, paramcd = input$paramcd)
  })
}

shinyApp(ui = ui, server = server)
