# ============================================================
# app_outcomes_ui.R
# metaboTypeR
#
# "Outcomes" tab: energy expenditure, RER, water loss, feeding,
# drinking and movement per light/dark phase or per day, with
# group comparisons adjusted for body mass.
# ============================================================

app_outcomes_ui <- function() {

  bslib::nav_panel(
    "Outcomes",
    value = "outcomes",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 330,
        guide_link("outcomes"),
        shiny::selectInput("oc_domain", "Measure", choices = NULL),
        shiny::selectInput("oc_outcome", "Outcome", choices = NULL),
        shiny::uiOutput("oc_description"),
        shiny::radioButtons(
          "oc_level", "Summarize",
          choices = c("Per light/dark phase" = "phase",
                      "Per day (light + dark)" = "day"),
          selected = "phase"
        ),
        shiny::selectizeInput("oc_factors", "Compare groups by",
                              choices = NULL, multiple = TRUE),
        shiny::sliderInput("oc_days", "Experimental days",
                           min = 1, max = 2, value = c(1, 2), step = 1),
        shiny::selectInput("oc_cov", "Adjust for (ANCOVA)",
                           choices = c("None" = "")),
        bslib::accordion(
          open = FALSE,
          bslib::accordion_panel(
            "Model options",
            shiny::radioButtons(
              "oc_day_model", "Experimental day in the model",
              choices = c("Linear trend" = "linear",
                          "Each day separately" = "factor",
                          "Leave out" = "none"),
              selected = "linear"
            ),
            shiny::checkboxInput("oc_run_effect",
                                 "Run as a random effect (3+ runs)", TRUE),
            shiny::helpText(
              "Phases with fewer than 10 hours of data (partial",
              "phases at the start and end of a run) are left out."
            )
          ),
          bslib::accordion_panel(
            "Early vs late",
            shiny::checkboxInput("oc_windows_on",
                                 "Also compare two time windows", FALSE),
            window_inputs("oc_w"),
            shiny::helpText(
              "Tests whether group differences change between the",
              "windows (e.g. acute vs chronic) in one model."
            )
          )
        ),
        shiny::actionButton("oc_run", "Compare groups",
                            class = "btn-primary w-100 mt-2",
                            icon = shiny::icon("chart-column"))
      ),
      shiny::uiOutput("oc_status"),
      bslib::layout_columns(
        col_widths = c(7, 5),
        bslib::card(
          bslib::card_header(
            class = "d-flex justify-content-between align-items-center",
            "Over time",
            shiny::div(class = "small",
                       shiny::checkboxInput("oc_show_animals",
                                            "Show each animal", FALSE))
          ),
          hover_plot_output("oc_time_plot", "340px")
        ),
        bslib::card(
          bslib::card_header("Per animal"),
          hover_plot_output("oc_animal_plot", "340px"),
          shiny::helpText("Each point is one animal's mean over the",
                          "selected days. Point at a dot to see which",
                          "animal it is.")
        )
      ),
      shiny::uiOutput("oc_results"),
      shiny::uiOutput("oc_windows_results"),
      bslib::card(
        bslib::card_header("Download"),
        shiny::div(
          class = "d-flex gap-2 flex-wrap",
          shiny::downloadButton("oc_dl_phase", "Phase table (.csv)"),
          shiny::downloadButton("oc_dl_day", "Daily table (.csv)"),
          shiny::downloadButton("oc_dl_results",
                                "Comparison results (.csv)")
        )
      )
    )
  )
}
