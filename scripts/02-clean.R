alcohol <- janitor::clean_names(alcohol)

# Filter non-consent and low progress
alcohol <- alcohol |> filter(informed_consent == 1, progress > 60)

# Rename Satisfaction Questions
alcohol <-
  alcohol |>
  rename(
    satisfaction_content = satisfaction_1,
    satisfaction_usefulness = satisfaction_2,
    satisfaction_clear_purpose = satisfaction_3,
    satisfaction_overall = satisfaction_4
  )

# a few participants did not report service, but this info can be known from the date:
alcohol <- alcohol |>
  rename(police = service_1, fire = service_2) |>
  mutate(
    service = case_when(
      police == 1 ~ "police",
      fire == 1 ~ "fire",
      as_date(start_date) == as.Date("2024-03-27") ~ "police",
      as_date(start_date) %in% as.Date(c("2024-08-07", "2024-08-08")) ~ "fire"
    ),
    police = as.integer(service == "police"),
    fire = as.integer(service == "fire")
  )


# Create codes to match before-after responses
alcohol <- alcohol |>
  mutate(
    training_name = training_name |>
      str_to_lower() |>
      str_squish() |>
      str_remove_all("[.'’]") |>
      str_replace_all("\\s+", "_") |>
      na_if(""),

    year = lubridate::year(start_date),
    month = lubridate::month(start_date),
    day = lubridate::day(start_date),
    hour = lubridate::hour(start_date),

    id = str_c(training_name, year, month, day, sep = "_"),

    ip_short_1 = str_split_fixed(ip_address, "\\.", 4)[, 1]
  )


# Resolve ambiguous IDs....only radiohead_2024_3_26 is an issue. It can be resolved using IP address
alcohol <-
  alcohol |>
  mutate(
    id = ifelse(id == 'radiohead_2024_3_26', paste0(id, ip_short_1), id)
  )

# Resolve people who took the pre- or post- twice instead of one each (using start time)
## actually, it looks like tim_mcgraw_2024_3_26 was two different people, given the surveys were 3 hours a part.
## I will disambiguate with a timestamp but not change the before/after:
alcohol <-
  alcohol |>
  mutate(id = ifelse(id == 'tim_mcgraw_2024_3_26', paste0(id, hour), id))


# Resolve misspelled IDs
alcohol <-
  alcohol |>
  mutate(
    id = ifelse(id == 'bob_segar_2024_8_7', 'bob_seagar_2024_8_7', id),
    id = ifelse(id == 'jason_alden_2024_3_26', 'jason_aldean_2024_3_26', id),
    id = ifelse(id == 'mary_j_blidge_2024_8_7', 'mary_j_blige_2024_8_7', id),
    id = ifelse(id == 'camila_cabella_2024_8_6', 'camila_cabello_2024_8_6', id),
    id = ifelse(id == 'boddy_brown_2024_8_8', 'bobby_brown_2024_8_8', id)
  )


# Join info on matched before-after with main dataset
alcohol <- alcohol |>
  mutate(
    match_before_after = as.integer(
      !is.na(first(id)) &&
        n() == 2 &&
        all(c(0, 1) %in% after)
    ),
    .by = id
  )


# RECODE DEMOGRAPHICS ------------------------------------------------------------
alcohol <-
  alcohol |>
  mutate(
    supervisor = factor(
      supervisor,
      levels = 0:1,
      labels = c('No', 'Yes')
    ),
    gender = factor(
      gender,
      levels = 1:3,
      labels = c('Male', 'Female', 'Other')
    ),
    age = factor(
      age,
      levels = 1:5,
      labels = c(
        '18 to 24 years old',
        '25 to 34 years old',
        '35 to 44 years old',
        '45 to 54 years old',
        '55 years or older'
      )
    ),
    age_ordered = ordered(age)
  )
