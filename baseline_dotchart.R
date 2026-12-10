# Step 1 : Run the below lines of code program----
# Step 2 : If any error occurs use traceback to identify where and when the error occurs----
# Step 3 : fix the bug and run the code again----

rm(list=ls())
library(dplyr)
library(rtables)
library(tidyverse)

# loading required function
source("~/workshopdemo/functions.R")

advs<-ex_advs
# function to create chart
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
    )
  
  dotchart(df$mean, 
           labels = as.character(unique(df$ARM)),
           pch = 19, color = "navy",
           xlab = paste0("Mean",df$PARAM),
           main = paste0("Baseline",unique(df$PARAM),"by treatment arm"))
}


chart_vs <- build_baseline_chart(advs,"Diastolic blood pressure")


 
 
