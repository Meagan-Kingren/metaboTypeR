#' Launch the metaboTypeR Phenotype-Driver App
#'
#' Open an interactive Shiny app that attributes variation in
#' an indirect calorimetry phenotype (for example hourly energy
#' expenditure) to experimental drivers and physiological
#' mechanisms, using the same conditional Shapley workflow as
#' [mt_add_attribution()].
#'
#' The app accepts processed, quality-controlled data with one
#' row per animal per time bin, as a .csv, .tsv or .rds file.
#'
#' @param max_upload_mb Largest upload accepted, in megabytes.
#' @param theme `"dark"` (default) or `"light"` interface and
#'   figures.
#' @param beta Show a beta banner and the About page's testing
#'   notes.
#' @param hosted Settings for a shared server: caps bootstrap
#'   resamples (so one user cannot hold the server for long)
#'   and shows a note on how uploaded files are handled.
#' @param feedback_url Where testers report problems, e.g.
#'   `"https://github.com/owner/metaboTypeR/issues"`. Defaults
#'   to the package's `BugReports` field.
#' @param ... Passed to [shiny::runApp()], for example
#'   `launch.browser = TRUE` or `port = 4321`.
#'
#' @return Called for its side effect of running the app.
#'
#' @examples
#' if (interactive()) {
#'   launch_metaboTypeR()
#' }
#'
#' @export

launch_metaboTypeR <- function(max_upload_mb = 500,
                               theme = c("dark", "light"), beta = FALSE,
                               hosted = FALSE, feedback_url = NULL, ...) {

  shiny::runApp(mt_app(max_upload_mb = max_upload_mb, theme = theme,
                       beta = beta, hosted = hosted,
                       feedback_url = feedback_url), ...)
}


#' Build the metaboTypeR Shiny App Object
#'
#' Return the app as a `shiny.appobj` without running it, for
#' deployment (for example `app.R` on Posit Connect or
#' shinyapps.io) or testing.
#'
#' @inheritParams launch_metaboTypeR
#'
#' @return A `shiny.appobj`.
#'
#' @export

mt_app <- function(max_upload_mb = 500, theme = c("dark", "light"),
                   beta = FALSE, hosted = FALSE, feedback_url = NULL) {

  theme <- match.arg(theme)
  if (is.null(feedback_url)) {
    feedback_url <- tryCatch(
      utils::packageDescription("metaboTypeR")$BugReports,
      error = function(e) NULL)
  }
  options(shiny.maxRequestSize = max_upload_mb * 1024^2,
          metaboTypeR.theme = theme,
          metaboTypeR.beta = isTRUE(beta),
          metaboTypeR.hosted = isTRUE(hosted),
          metaboTypeR.feedback_url = if (length(feedback_url) &&
                                         nzchar(feedback_url)) feedback_url,
          metaboTypeR.max_upload_mb = max_upload_mb)

  shiny::shinyApp(ui = app_ui(), server = app_server)
}
