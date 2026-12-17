# DEMOGRAPHIC SUMMARY ---------------------------------------------------------

summarize_demographic <- function(data, var, label, sort = TRUE) {
  data |>
    count(category = {{ var }}, sort = sort) |>
    mutate(
      variable = label,
      category = as.character(category),
      perc = round(n / sum(n), 2)
    ) |>
    select(variable, everything())
}

alcohol_pre <-
  alcohol |>
  filter(after == 0)

demographics_alcohol <-
  bind_rows(
    summarize_demographic(alcohol_pre, age, 'Age', sort = FALSE),
    summarize_demographic(alcohol_pre, gender, 'Gender'),
    summarize_demographic(alcohol_pre, supervisor, 'Supervisor'),
    summarize_demographic(alcohol_pre, str_to_title(service), 'Service')
  )

demographics_alcohol |>
  write_csv(
    here::here('output', paste0('demographics-alcohol-', Sys.Date(), '.csv'))
  )
