#loading required libraries----
#Call shiny and shinydashboard packages in the R----
rm(list=ls())
library(shiny)
library(shinydashboard)

# Uncomment the below line of code to see the functions present in the shinydashbord package
# getNamespaceExports("shinydashboard")

# The three main components of dashboard are header sidebar body----
# create header,sidebar,body elements using dashboardxxxxx function ----

Header<-dashboardHeader()
Sidebar<-dashboardSidebar()
Body<-dashboardBody()

# insert it header sidebar and body elements into dashboardpage function
# what are the other arguments in dashboardpage function ? customise as you need
ui<-dashboardPage(header=Header,sidebar = Sidebar,body=Body)

server<-function(input,output){}

shinyApp(ui, server)
