# Deliverable: dot plot of baseline for a chosen paramter from adam dataset-----
# for the intention-to-treat population, by planned treatment arm----

# The functions are readily available use the function to create a plot----
# if any unexpected error occurs use your debugging skill to identify the error----
# Once the bug is identified fix the bug and create a report the plot----

rm(list=ls())
library(dplyr)
source("~/workshopdemo/functions.R")

# function to create a table and chart
build_baseline_chart <- function(data,parameter) {
  
  rows <- select_baseline(data, code=parameter)
  
  # n counts measured records. Mean and SD use the same observed AVALs.
  df<-rows %>%
    group_by(ARM,PARAM,PARAMCD)%>% 
    summarise(
      n = sum(!is.na(AVAL)),
      mean = mean(AVAL, na.rm = TRUE),
      sd = sd(AVAL, na.rm = TRUE),
      median=median(AVAL,na.rm = TRUE),
      min=min(AVAL,na.rm = TRUE),
      max=max(AVAL,na.rm=TRUE),
      .groups = "drop"
    )%>%
    transmute(`Number of participants`=paste(n),
              `Mean SD`= paste(round(mean,2),"(",round(sd,2),")"),
              Median=paste(round(median,2)),
              `Range`= paste(round(min,1),";",round(max,2))
              )
  
  dotchart(df$mean, 
           labels = as.character(unique(df$ARM)),
           pch = 19, color = "navy",
           xlab = paste0("Mean",df$PARAM),
           main = paste0("Baseline",unique(df$PARAM),"by treatment arm"))
}


chart_vs <- build_baseline_chart(advs,"Diastolic blood pressure")

traceback()

 
 
