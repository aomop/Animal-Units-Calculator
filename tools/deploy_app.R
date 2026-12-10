options(renv.config.auto.activate = FALSE)
options(rsconnect.http.trace = TRUE)
Sys.unsetenv("RENV_PROJECT")

options(repos = c(CRAN = "https://cran.r-project.org"))

getOption("repos")

rsconnect::deployApp(
  logLevel = "verbose",
  appDir        = ".",
  appName       = "GrazingCalculator",
  account       = "smsc2",
  server        = "shinyapps.io",
  appFiles      = c(
    "app.R", "R", "inst", "DESCRIPTION", "NAMESPACE"
  )
)
