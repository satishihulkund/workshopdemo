library(shiny)
library(shinydashboard)

header<-dashboardHeader(title="My Dashboard")
sidebar<-dashboardSidebar()
body<-dashboardBody()

ui<-dashboardPage(header,sidebar ,body)
server<-function(input,output){}

shinyApp(ui, server)
