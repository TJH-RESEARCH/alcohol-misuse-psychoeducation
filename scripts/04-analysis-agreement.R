## Helper Function: Agree and Strongly Agree as Percentage of Responses
function_agree <- function(x) {
  if (!is.numeric(x)) {
    return(NA_real_)
  }

  x <- x[x %in% 1:5]

  if (length(x) == 0) {
    return(NA_real_)
  }

  mean(x >= 4)
}


# Define survey items and labels
agree_items <- c(
  know_post_insights = "Improved Knowledge: Insights",
  know_post_resources = "Improved Knowledge: Resources",
  know_post_comfort = "Improved Knowledge: Comfort",
  intent_to_use = "Intent to Use the Information",
  satisfaction_content = "Satisfaction: Content",
  satisfaction_usefulness = "Satisfaction: Usefulness",
  satisfaction_clear_purpose = "Satisfaction: Clarity of Purpose",
  satisfaction_overall = "Satisfaction: Overall"
)


# Subset post-test responses
alcohol_post <-
  alcohol |>
  filter(after == 1, !is.na(service)) |>
  select(service, all_of(names(agree_items)))


# Create Quantitative Analysis Table: Agreed
agreed_alcohol <-
  bind_rows(
    alcohol_post,
    alcohol_post |> mutate(service = "total")
  ) |>
  summarise(
    n = n(),
    across(all_of(names(agree_items)), function_agree),
    .by = service
  ) |>
  arrange(service)

agreed_alcohol


# Write results to file
agreed_alcohol |>
  pivot_longer(
    -service,
    names_to = "Item",
    values_to = "value"
  ) |>
  pivot_wider(
    names_from = service,
    values_from = value
  ) |>
  mutate(
    Item = recode(Item, !!!agree_items),
    across(where(is.numeric), ~ round(.x, 2))
  ) |>
  select(
    Item,
    Total = total,
    Fire = fire,
    Police = police
  ) |>
  write_csv(
    here::here("output", paste0("agreed-alcohol-", Sys.Date(), ".csv"))
  )
