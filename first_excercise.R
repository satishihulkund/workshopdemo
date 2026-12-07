ctsummarise <- function(data,filter_exp,group) {
 
  
  df<-data%>%
    filter(filter_exp)
  
  df%>%
    group_by(group)
    summarise(
      n = n(),
      mean = mean(x, na.rm = na_rm),
      sd = sd(x, na.rm = na_rm),
      median = median(x, na.rm = na_rm),
      min = min(x, na.rm = na_rm),
      max = max(x, na.rm = na_rm),
      .groups = "drop"
    )
}

ex_advs%>%ctsummarise(filter= PARAMCD=='DIABP',group = c("ARM"))
