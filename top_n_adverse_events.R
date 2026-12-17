# What are the Top 3 most frequest adverse events

# step 1 : Run the code----
# step 2 : if any error occurs use traceback and indentify where the and when error occurs----
# Step 3 : fix the bug and the run code if no errors check the output if it is as expected----
# step 4 : if the output is not as expected use browser() function to see where the programming is not going as expected----
# step 5 : Make necessary changes----

rm(list = ls())
library(dplyr)
library(ggplot2)
library(rtables)

plot_top_events <- function(data, top_n) {
  
  adae <- data %>%
    filter(SAFFL=="Y",!is.na(AEDECOD)) %>%
    
    top_events<-adae%>%
      select(USUBJID,AEDECOD,AETERM)%>%
      count(AEDECOD, name = "total") %>%
      slice_head(n = 5)

# Plotting from the data ----
  dodge <- position_dodge(width = 0.8)
  ggplot(data , aes(x=AEDECOD),y=total) +
    geom_col(position = dodge, width = 0.72) +
    geom_text(aes(label = total), position = dodge, hjust = -0.2, size = 3.5) +
    scale_x_discrete(limits = rev(as.character(top_events$AEDECOD))) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    scale_fill_brewer(palette = "Dark2") +
    coord_flip() +
    labs(title = paste("Top", nrow(top_events), "adverse events"),
         x = "Adverse event preferred term", y = "Number of events") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}

plot_top_events(ex_adae,top_n=3)

