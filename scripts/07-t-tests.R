# Helper function: Paired-samples t-test
custom_t_test <- function(data) {
  data |>
    mutate(diff = after - before) |>
    summarise(
      n = n(),
      before_mean = mean(before),
      before_sd = sd(before),
      after_mean = mean(after),
      after_sd = sd(after),
      mean_diff = mean(diff),
      sd_diff = sd(diff),
      d = mean_diff / sd_diff,
      t = d * sqrt(n),
      df = n - 1,
      p_t = pt(t, df = df, lower.tail = FALSE),
      .groups = "drop"
    )
}


# Specify outcomes
items_alcohol <- c(
  "know_signs",
  "know_reduction",
  "know_effects"
)


# Calculate paired-samples t-tests
t_tests_alcohol <-
  alcohol |>
  filter(match_before_after == 1) |>
  select(id, after, police, fire, all_of(items_alcohol)) |>

  # Create total sample and service subgroups
  mutate(total = 1) |>
  pivot_longer(
    cols = c(total, police, fire),
    names_to = "service",
    values_to = "included"
  ) |>
  filter(included == 1) |>

  # Reshape outcomes into a single column
  pivot_longer(
    cols = all_of(items_alcohol),
    names_to = "item",
    names_prefix = "know_",
    values_to = "score"
  ) |>

  # Pair before and after responses
  pivot_wider(
    id_cols = c(id, item, service),
    names_from = after,
    values_from = score
  ) |>
  rename(before = `0`, after = `1`) |>
  drop_na(before, after) |>

  # Calculate statistics
  group_by(item, service) |>
  custom_t_test() |>

  # Restore original item and service ordering
  arrange(
    match(item, str_remove(items_alcohol, "^know_")),
    match(service, c("total", "police", "fire"))
  ) |>

  # Format results
  pivot_wider(
    id_cols = item,
    names_from = service,
    values_from = -c(item, service)
  )

t_tests_alcohol


# Export selected statistics
t_tests_alcohol |>
  select(
    item,
    matches("^(d|t|p_t)_total$"),
    matches("^(d|t|p_t)_fire$"),
    matches("^(d|t|p_t)_police$")
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 2))) |>
  write_csv(
    here::here("output", paste0("t-test-alcohol-", Sys.Date(), ".csv"))
  )
