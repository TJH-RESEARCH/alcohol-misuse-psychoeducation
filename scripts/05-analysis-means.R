# Define variables to summarize
alcohol_items <- c(
  "know_post_insights",
  "know_post_resources",
  "know_post_comfort",
  "intent_to_use",
  "satisfaction_content",
  "satisfaction_usefulness",
  "satisfaction_clear_purpose",
  "satisfaction_overall"
)

# Filter post-training responses
alcohol_post <- alcohol |>
  filter(after == 1) |>
  select(service, all_of(alcohol_items))

# Calculate means and standard deviations
means_alcohol <-
  bind_rows(
    alcohol_post |> mutate(service = "total"),
    alcohol_post |> filter(!is.na(service))
  ) |>
  summarise(
    n__mean = n(),
    n__sd = NA_real_,
    across(
      all_of(alcohol_items),
      list(
        mean = ~ mean(.x, na.rm = TRUE),
        sd = ~ sd(.x, na.rm = TRUE)
      ),
      .names = "{.col}__{.fn}"
    ),
    .by = service
  ) |>
  pivot_longer(
    -service,
    names_to = c("name", ".value"),
    names_sep = "__"
  ) |>
  pivot_wider(
    names_from = service,
    values_from = c(mean, sd),
    names_glue = "{service}_{.value}"
  ) |>
  select(
    name,
    total_mean,
    total_sd,
    fire_mean,
    fire_sd,
    police_mean,
    police_sd
  )

means_alcohol |>
  mutate(across(where(is.numeric), ~ round(.x, 2))) |>
  write_csv(here("output/results-means.csv"))
