suppressMessages(library(rsconnect))

deployApp(
  appDir = ".",
  appFiles = c("app.R", "Dataset_Clean.csv"),
  appName = "Dashboard_Developpement_RDC",
  appTitle = "Suivi Programme Developpement RDC",
  account = "sedrickbosomi-data-analyst",
  server = "shinyapps.io",
  forceUpdate = TRUE,
  launch.browser = FALSE
)
