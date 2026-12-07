library(dplyr)
library(rlang)

plot_top_events <- function(data, top_n = 5) {
  # Choose the same preferred terms for every arm using the overall event count.
  top_events <- data %>%
    filter(!is.na(AEDECOD)) %>%
    count(AEDECOD, sort = TRUE, name = "total") %>%
    slice_head(n = top_n)
  
  # Count event records for each term and actual treatment arm.
  # .drop = FALSE keeps zero counts for absent combinations of factor levels.
  arm_events <- data %>%
    count(AEDECOD, ACTARM, name = "events", .drop = FALSE) %>%
    semi_join(top_events, by = "AEDECOD")
  
  # To practice, uncomment browser() and source the script.
  # Type arm_events to inspect the counts. For the first term in top_events,
  # predict which arm has the longest bar. Type c to display the plot.
  # browser()
  
  dodge <- position_dodge(width = 0.8)
  ggplot(arm_events, aes(x = AEDECOD, y = events, fill = ACTARM)) +
    geom_col(position = dodge, width = 0.72) +
    geom_text(aes(label = events), position = dodge, hjust = -0.2, size = 3.5) +
    scale_x_discrete(limits = rev(as.character(top_events$AEDECOD))) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    scale_fill_brewer(palette = "Dark2") +
    coord_flip() +
    labs(title = paste("Top", nrow(top_events), "adverse events by treatment arm"),
         x = "Adverse event preferred term", y = "Number of events",
         fill = "Actual treatment arm") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}

summary_by_visit <- function(data, paramcd) {
  # Supply the analysis population and visits of interest in data.
  data <- ungroup(data)

    rows <- data |>
    filter(PARAMCD == .env$paramcd, !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM))
  
    if (nrow(rows) == 0L) {
    stop("No eligible records for PARAMCD = ", paramcd, call. = FALSE)
  }
  
  # Calculate each statistic from the same set of observed measurements.
  # A single observation has a mean but no estimable sample SD.
  stats <- rows |>
    filter(!is.na(AVAL)) |>
    group_by(AVISITN, AVISIT, ARM,PARAMCD,PARAM) |>
    summarise(
      n = as.character(n()),
      `Mean (SD)` = sprintf("%.2f (%s)", mean(AVAL),
                            if (n() > 1L) sprintf("%.3f", sd(AVAL)) else "-"),
      Median = sprintf("%.2f", median(AVAL)),
      `Min, Max` = if (n() > 0L) sprintf("%.2f, %.2f", min(AVAL), max(AVAL)) else "-",
      .groups = "drop"
    )
  
  # Start with every visit for the parameter and every arm in the input.
  # This keeps an arm in the table even when it has no observations at a visit.
  visits <- distinct(rows, AVISITN, AVISIT)
  arms <- data |> filter(!is.na(ARM)) |> distinct(ARM)
  
  visits |>
    cross_join(arms) |>
    left_join(stats, by = c("AVISITN", "AVISIT", "ARM")) |>
    arrange(AVISITN, ARM) |>
    mutate(n = coalesce(n, "0")) |>
    pivot_longer(c(n, `Mean (SD)`, Median, `Min, Max`),
                 names_to = "Statistic", values_to = "Value") |>
    mutate(Value = coalesce(Value, "-")) |>
    pivot_wider(names_from = ARM, values_from = Value) |>
    select(-AVISITN,-PARAM,-PARAMCD)|>
   gt::gt(groupname_col = "AVISIT", rowname_col = "Statistic") |>
    gt::tab_header(title = paste0(unique(stats$PARAM)," by visit and treatment arm")) |>
    gt::tab_source_note("n = number of observed measurements. SD = sample standard deviation.")
}


select_baseline <- function(data, code) {
  rows <- filter(data, ITTFL == "Y", AVISITN == 0, PARAMCD == .env$code)
  if (nrow(rows) == 0L) {
    stop("No baseline records matched the requested parameter.")
  }
  rows
}
