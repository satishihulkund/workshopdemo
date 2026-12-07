# Solution 1
ctsummarise <- function(data,filter_exp,group,na_rm=T) {
  
  filter_exp<-enquo(filter_exp)
  
  df1<-data%>%
    filter({{filter_exp}})
  
 df2<- df1%>%
    group_by(across(all_of(group)))%>%
    summarise(
    n = n(),
    mean = mean(AVAL, na.rm = na_rm),
    sd = sd(AVAL, na.rm = na_rm),
    median = median(AVAL, na.rm = na_rm),
    min = min(AVAL, na.rm = na_rm),
    max = max(AVAL, na.rm = na_rm),
    .groups = "drop"
  )
 df2
}

ex_advs%>%ctsummarise(filter= PARAMCD=='DIABP',group =c("ARM","AVISIT"))








