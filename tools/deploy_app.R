# Deploy the Grazing Calculator to shinyapps.io.
#
# Run from the project root:
#   source("tools/deploy_app.R")
#
# Requires an rsconnect account configured for `smsc2`, and every package in
# DESCRIPTION installed locally (including cheerfulgif from GitHub:
# `remotes::install_github("aomop/cheerfulgif")`), so rsconnect can record
# where each one came from.

options(renv.config.auto.activate = FALSE)
options(rsconnect.http.trace = TRUE)
Sys.unsetenv("RENV_PROJECT")

options(repos = c(CRAN = "https://cran.r-project.org"))

rsconnect::deployApp(
  logLevel = "verbose",
  appDir   = ".",
  appName  = "GrazingCalculator",
  account  = "smsc2",
  server   = "shinyapps.io",
  appFiles = c(
    "app.R", "R", "DESCRIPTION", "NAMESPACE"
  )
)
