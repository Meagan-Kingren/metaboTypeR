# ============================================================
# app_beta.R
# metaboTypeR
#
# Beta testing support: banner, About page with feedback
# link, example data on the Import tab, and limits for a
# shared server.
# ============================================================

app_is_beta <- function() isTRUE(getOption("metaboTypeR.beta", FALSE))
app_is_hosted <- function() isTRUE(getOption("metaboTypeR.hosted", FALSE))
app_feedback_url <- function() getOption("metaboTypeR.feedback_url", NULL)

# owner/repo of the package's GitHub repository, from the URL
# or BugReports field of DESCRIPTION.

app_github_repo <- function() {
  desc <- tryCatch(utils::packageDescription("metaboTypeR"),
                   error = function(e) NULL)
  fields <- c(desc$URL, desc$BugReports)
  hit <- regmatches(fields, regexpr("github\\.com/[^/ ,]+/[^/ ,#]+",
                                    fields))
  hit <- sub("^github\\.com/", "", hit)
  hit <- hit[!grepl("^OWNER/|<", hit)]
  if (length(hit)) sub("\\.git$", "", hit[1]) else NULL
}


app_version <- function() {
  as.character(tryCatch(utils::packageVersion("metaboTypeR"),
                        error = function(e) "dev"))
}


# Largest number of bootstrap resamples allowed per analysis.

app_max_bootstrap <- function(kind = c("drivers", "mediation")) {
  kind <- match.arg(kind)
  if (!app_is_hosted()) return(Inf)
  c(drivers = 50, mediation = 2000)[[kind]]
}


app_cap_bootstrap <- function(B, kind, session = NULL) {
  cap <- app_max_bootstrap(kind)
  B <- max(0, as.integer(B %||% 0), na.rm = TRUE)
  if (B > cap) {
    shiny::showNotification(
      paste0("This shared server runs at most ", cap, " bootstrap ",
             "resamples; using ", cap, ". Install the R package to run ",
             "more on your own computer."),
      type = "warning", duration = 8, session = session %||%
        shiny::getDefaultReactiveDomain())
    B <- cap
  }
  B
}


# Link that opens a new GitHub issue with the version filled in.

app_issue_link <- function(title = "Problem in metaboTypeR beta") {
  url <- app_feedback_url()
  if (is.null(url)) return(NULL)
  if (!grepl("github\\.com/.+/issues/?$", url)) return(url)
  body <- paste0(
    "**What were you doing?**\n\n\n",
    "**What happened, and what did you expect?**\n\n\n",
    "**Tab and settings** (or a screenshot)\n\n\n",
    "---\nmetaboTypeR ", app_version(), ", R ",
    paste(R.version$major, R.version$minor, sep = "."),
    if (app_is_hosted()) ", hosted app" else ", local app")
  paste0(sub("/$", "", url), "/new?title=", utils::URLencode(title, TRUE),
         "&body=", utils::URLencode(body, TRUE))
}


app_beta_banner <- function() {
  if (!app_is_beta()) return(NULL)
  link <- app_issue_link()
  shiny::div(
    class = "mt-beta-banner",
    shiny::tags$span(class = "badge bg-warning text-dark me-2", "BETA"),
    paste0("metaboTypeR ", app_version(),
           " is being tested. Results and settings may change between ",
           "versions. "),
    if (!is.null(link)) {
      shiny::tags$a(href = link, target = "_blank", rel = "noopener",
                    "Report a problem")
    }
  )
}


app_beta_css <- function() {
  paste(
    ".mt-beta-banner { padding: 6px 16px; font-size: 0.85rem;",
    "  border-bottom: 1px solid rgba(224, 164, 58, 0.45);",
    "  background: rgba(224, 164, 58, 0.12); }",
    ".mt-beta-banner a { font-weight: 600; }",
    sep = "\n"
  )
}


# ------------------------------------------------------------
# About page
# ------------------------------------------------------------

app_about_ui <- function() {

  link <- app_issue_link()

  bslib::nav_panel(
    "About",
    value = "about",
    shiny::div(
      class = "container-lg py-3",
      style = "max-width: 900px;",
      shiny::h3(paste("metaboTypeR", app_version(),
                      if (app_is_beta()) "beta")),
      shiny::p(
        "Analysis of Promethion indirect calorimetry data: align runs,",
        " compare energy expenditure, feeding, drinking and movement",
        " between groups, follow rhythms and trajectories, split energy",
        " expenditure into its components, and find what drives a",
        " phenotype."
      ),
      if (app_is_beta()) {
        bslib::card(
          bslib::card_header("Testing the beta"),
          shiny::tags$ol(
            shiny::tags$li(shiny::HTML(paste0(
              "On <strong>1. Import &amp; align</strong>, press ",
              "<strong>Try with example data</strong> (simulated: 4 runs, ",
              "24 mice, sham vs burn at RT and TN), or download the ",
              "example files and upload them yourself to practise the ",
              "import."))),
            shiny::tags$li(shiny::HTML(paste0(
              "Press <strong>Use this data</strong>, then work through ",
              "Outcomes, Rhythms, Trajectories, EE components, Drivers ",
              "and Mediation."))),
            shiny::tags$li(
              "Then try your own macro output files, start times,",
              "metadata and DEXA export."),
            shiny::tags$li(paste0(
              "Tell us what was unclear, wrong or missing",
              if (!is.null(link)) " with the link below", ". Include ",
              "the tab, your settings and a screenshot if you can."))
          ),
          if (!is.null(link)) {
            shiny::div(
              shiny::tags$a(class = "btn btn-primary", href = link,
                            target = "_blank", rel = "noopener",
                            shiny::icon("bug"), " Report a problem"))
          }
        )
      },
      if (app_is_hosted()) {
        bslib::card(
          bslib::card_header("Your data on this server"),
          shiny::p(
            "Files you upload are processed in your session only. The",
            " app does not save them or share them with other users;",
            " they are discarded when you close the page or the session",
            " times out. Results are kept only if you download them."
          ),
          shiny::p(
            "This is a shared server with limited memory: uploads are",
            " limited to ", getOption("metaboTypeR.max_upload_mb", 200),
            " MB and long analyses (many bootstrap resamples) are capped.",
            " For unpublished data you prefer not to upload, or for",
            " larger analyses, install the R package and run the same",
            " app on your own computer:"
          ),
          shiny::tags$pre(paste0(
            "install.packages(\"pak\")\n",
            "pak::pak(\"", app_github_repo() %||% "<github-owner>/metaboTypeR",
            "\")\n",
            "metaboTypeR::launch_metaboTypeR()"))
        )
      },
      bslib::card(
        bslib::card_header("Every analysis is also an R function"),
        shiny::p(
          "Each tab calls a documented package function, so results",
          " can be reproduced in a script: mt_import_runs(),",
          " mt_phase_table(), mt_compare_outcome(), mt_rhythm_table(),",
          " mt_compare_trajectory(), mt_ee_decomposition(),",
          " mt_run_driver_workflow(), mt_mediation(),",
          " mt_compare_windows()."
        )
      )
    )
  )
}


# ------------------------------------------------------------
# Example data on the Import tab
# ------------------------------------------------------------

app_demo_ui <- function() {
  shiny::div(
    class = "alert alert-secondary small py-2 mb-3",
    shiny::strong("New here? "),
    "Try the app with simulated data.",
    shiny::div(
      class = "d-flex gap-2 mt-2 flex-wrap",
      shiny::actionButton("demo_import", "Try with example data",
                          class = "btn-sm btn-primary",
                          icon = shiny::icon("flask")),
      shiny::downloadButton("demo_download", "Example files",
                            class = "btn-sm")
    )
  )
}


app_demo_server <- function(input, output, session, imported,
                            import_error) {

  shiny::observeEvent(input$demo_import, {
    import_error(NULL)
    out <- shiny::withProgress(
      message = "Importing the example experiment", value = 0.4,
      tryCatch(mt_demo_import(), error = function(e) {
        import_error(conditionMessage(e))
        NULL
      })
    )
    if (!is.null(out)) {
      out$notes <- c(paste(
        "Example data: simulated, not from real animals (4 runs, 24 mice,",
        "sham vs burn at RT and TN, DEXA lean mass, 3.8 kcal/g diet)."),
        out$notes)
    }
    imported(out)
  })

  output$demo_download <- shiny::downloadHandler(
    filename = function() "metaboTypeR_example_files.zip",
    content = function(file) {
      dir <- tempfile("metabotyper_demo")
      files <- mt_demo_files(dir)
      old <- setwd(dir)
      on.exit(setwd(old), add = TRUE)
      status <- utils::zip(file, basename(files), flags = "-q")
      if (!identical(as.integer(status), 0L) || !file.exists(file)) {
        stop("Could not create the zip file on this server.",
             call. = FALSE)
      }
    },
    contentType = "application/zip"
  )
}
