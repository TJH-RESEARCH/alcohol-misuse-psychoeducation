# Load the API key --------------------------------------------------------
qualtRics::qualtrics_api_credentials(
  api_key = Sys.getenv("QUALTRICS_API_TOKEN"),
  base_url = "kennesaw.co1.qualtrics.com",
  install = TRUE,
  overwrite = TRUE
)

survey <- qualtRics::all_surveys() %>%
  filter(name == "Alcohol Misuse")

data_alcohol <- qualtRics::fetch_survey(
  surveyID = survey$id,
  verbose = TRUE,
  label = FALSE,
  convert = FALSE
)
