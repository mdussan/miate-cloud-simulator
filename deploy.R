# =============================================================================
# One-shot deploy of the MIATE simulator to shinyapps.io (Extra Credit 2).
#
# PREREQS (do once):
#   install.packages(c("rsconnect", "digest"))
#   # Get your token: shinyapps.io -> top-right avatar -> Tokens -> Show -> Copy
#   rsconnect::setAccountInfo(name="<ACCOUNT>", token="<TOKEN>", secret="<SECRET>")
#
# THEN, from THIS folder:
#   setwd("<this shinyapps_deploy folder>")
#   source("sync_app_files.R")   # make the folder self-contained
#   source("deploy.R")           # push to shinyapps.io
#
# The public URL will be:
#   https://<ACCOUNT>.shinyapps.io/miate-cloud-simulator/
# =============================================================================

library(rsconnect)

APP_NAME <- "miate-cloud-simulator"

# Only bundle what the app needs (keeps the upload small & avoids secrets).
app_files <- c(
  "app.R",
  list.files("R",       full.names = TRUE),
  list.files("modules", full.names = TRUE),
  list.files("data",    full.names = TRUE)
)

rsconnect::deployApp(
  appDir   = ".",
  appName  = APP_NAME,
  appFiles = app_files,
  forceUpdate = TRUE,
  launch.browser = TRUE
)

cat("\nDeployed. Your public URL:\n")
cat(sprintf("  https://<YOUR-ACCOUNT>.shinyapps.io/%s/\n", APP_NAME))
cat("Grader demo login:  grader@harvard.edu  /  cloud2026\n")
