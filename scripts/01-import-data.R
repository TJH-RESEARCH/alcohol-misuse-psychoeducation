qualtRics::qualtrics_api_credentials(
  api_key = Sys.getenv("QUALTRICS_API_TOKEN"),
  base_url = "kennesaw.co1.qualtrics.com",
  install = TRUE,
  overwrite = TRUE
)

alcohol <- qualtRics::fetch_survey(
  surveyID = Sys.getenv("QUALTRICS_SURVEY_SUBSTANCE_USE"),
  verbose = TRUE,
  label = FALSE,
  convert = FALSE
)
