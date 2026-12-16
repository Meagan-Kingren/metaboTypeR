# ============================================================
# app.R: entry point for hosting the metaboTypeR beta
# (e.g. Posit Connect Cloud). Loads the package from this
# folder, then starts the app in beta, shared-server mode.
# To run the app on your own computer, use
# metaboTypeR::launch_metaboTypeR() instead.
# ============================================================

pkgload::load_all(".", export_all = FALSE, helpers = FALSE,
                  attach_testthat = FALSE, quiet = TRUE)

mt_app(
  max_upload_mb = 200,
  theme = "dark",
  beta = TRUE,
  hosted = TRUE
)
