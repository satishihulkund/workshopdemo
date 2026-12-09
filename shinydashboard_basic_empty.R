library(shiny)
library(shinydashboard)

# The three main components of dashboard are header sidebar body
# create header,sidebar,body elements using dashboard function 

Header<-dashboardHeader()
Sidebar<-dashboardSidebar()
Body<-dashboardBody()

# insert it header sidebar and body elements dashboardpage function
# what are the other arguments in dashboardpage function ? customise as you need
ui<-dashboardPage()

server<-function(input,output){}

shinyApp(ui, server)
