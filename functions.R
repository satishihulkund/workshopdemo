library(dplyr)
library(rlang)

ctsummarise <- function(data,
                        summary_var,
                        ...,
                        filter_expr = NULL,
                        na_rm = TRUE) {
  filter_q <- enquo(filter_expr)
  group_quos <- enquos(...)
  out <- data
  
  if (!quo_is_null(filter_q)) {
    out <- out %>% filter(!!filter_q)
  }
  
  if (length(group_quos) > 0) {
    out <- out %>% group_by(!!!group_quos)
  }
  
  out %>%
    summarise(
      n = n(),
      mean = mean({{ summary_var }}, na.rm = na_rm),
      sd = sd({{ summary_var }}, na.rm = na_rm),
      median = median({{ summary_var }}, na.rm = na_rm),
      min = min({{ summary_var }}, na.rm = na_rm),
      max = max({{ summary_var }}, na.rm = na_rm),
      .groups = "drop"
    )
}

format_clinical_stacked <- function(summary_df,
                                    arm_var = ARM,
                                    digits_mean = 1,
                                    digits_sd = 2,
                                    digits_median = 1,
                                    digits_minmax = 1,
                                    missing_text = "NE") {
  fmt_num <- function(x, d) {
    ifelse(is.na(x), missing_text, formatC(round(x, d), format = "f", digits = d))
  }
  
  arm_q <- enquo(arm_var)
  arm_name <- if (quo_is_symbol(arm_q)) {
    as_string(quo_get_expr(arm_q))
  } else {
    eval_tidy(arm_q)
  }
  arm_sym <- sym(arm_name)
  
  stat_cols <- c("n", "mean", "sd", "median", "min", "max")
  id_cols <- setdiff(names(summary_df), c(arm_name, stat_cols))
  
  summary_df %>%
    mutate(
      `n` = ifelse(is.na(n), "0", as.character(as.integer(n))),
      `Mean (SD)` = ifelse(
        is.na(mean) | is.na(sd),
        missing_text,
        paste0(fmt_num(mean, digits_mean), " (", fmt_num(sd, digits_sd), ")")
      ),
      `Median` = ifelse(
        is.na(median),
        missing_text,
        fmt_num(median, digits_median)
      ),
      `Min - Max` = ifelse(
        is.na(min) | is.na(max),
        missing_text,
        paste0(fmt_num(min, digits_minmax), " - ", fmt_num(max, digits_minmax))
      )
    ) %>%
    select(all_of(id_cols), !!arm_sym, `n`, `Mean (SD)`, `Median`, `Min - Max`) %>%
    pivot_longer(
      cols = c(`n`, `Mean (SD)`, `Median`, `Min - Max`),
      names_to = "Statistic",
      values_to = "Value"
    ) %>%
    pivot_wider(
      id_cols = all_of(c(id_cols, "Statistic")),
      names_from = !!arm_sym,
      values_from = Value
    )
}


ctsummarise(ex_advs,PARAM,AVISIT,ARM,summary_var = AVAL)%>%format_clinical_stacked()%>%as_grouped_data(groups = c("PARAM","AVISIT"))%>%
  flextable()

