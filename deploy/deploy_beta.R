# ============================================================
# deploy_beta.R
# Publish the metaboTypeR beta to Posit Connect Cloud from
# the R console. Run from the package folder (the one with
# DESCRIPTION), with the renv project active.
# See deploy/README.md for the full steps.
# ============================================================

# 1. One time: tools for publishing (recorded by renv)
if (!requireNamespace("rsconnect", quietly = TRUE)) install.packages("rsconnect")
if (!requireNamespace("pkgload", quietly = TRUE)) install.packages("pkgload")

# 2. One time: link your Connect Cloud account (opens a browser)
if (!nrow(rsconnect::accounts())) rsconnect::connectCloudUser()

# 3. The files the app needs. Nothing else is uploaded: not the
#    validation data, tests, renv library or local settings.
app_files <- c(
  "app.R", "DESCRIPTION", "NAMESPACE", "LICENSE",
  list.files("R", full.names = TRUE),
  list.files("data", pattern = "\\.rda$", full.names = TRUE),
  list.files("inst", recursive = TRUE, full.names = TRUE)
)
app_files <- app_files[file.exists(app_files)]

stopifnot(!any(grepl("^validation/", app_files)))
message("Uploading ", length(app_files), " files (",
        round(sum(file.size(app_files)) / 1e6, 1), " MB).")

# 4. Publish (first time), or update the same app (later)
rsconnect::deployApp(
  appDir = ".",
  appFiles = app_files,
  appPrimaryDoc = "app.R",
  appName = "metabotyper-beta",
  appTitle = "metaboTypeR (beta)",
  launch.browser = TRUE
)
