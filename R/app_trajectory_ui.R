# ============================================================
# app_trajectory_ui.R
# metaboTypeR
#
# "Trajectories" tab: how an outcome or rhythm metric changes
# over experimental days, and whether groups differ in that
# change.
# ============================================================

app_trajectory_ui <- function() {

  bslib::nav_panel(
    "Trajectories",
    value = "trajectories",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 340,
        guide_link("trajectories"),
        shiny::radioButtons(
          "tr_source", "Follow",
          choices = c("An outcome" = "outcome",
                      "A rhythm metric" = "rhythm"),
          selected = "outcome", inline = TRUE
        ),
        shiny::conditionalPanel(
          "input.tr_source == 'outcome'",
          shiny::selectInput("tr_domain", "Measure", choices = NULL),
          shiny::selectInput("tr_outcome", "Outcome", choices = NULL),
          shiny::radioButtons(
            "tr_level", "Per",
            choices = c("Day" = "day", "Light phase" = "Light",
                        "Dark phase" = "Dark"),
            selected = "day", inline = TRUE
          )
        ),
        shiny::conditionalPanel(
          "input.tr_source == 'rhythm'",
          shiny::selectInput("tr_rh_variable", "Variable", choices = NULL),
          shiny::selectInput("tr_rh_metric", "Rhythm metric",
                             choices = NULL)
        ),
        shiny::selectizeInput("tr_factors", "Compare groups by",
                              choices = NULL, multiple = TRUE),
        shiny::sliderInput("tr_days", "Experimental days",
                           min = 1, max = 3, value = c(1, 3), step = 1),
        shiny::radioButtons(
          "tr_scale", "Show",
          choices = c("Values" = "raw",
                      "Change from a reference day" = "change",
                      "% change from a reference day" = "percent"),
          selected = "raw"
        ),
        shiny::conditionalPanel(
          "input.tr_scale != 'raw'",
          shiny::numericInput("tr_ref_day", "Reference day", 1, step = 1)
        ),
        shiny::selectInput("tr_cov", "Adjust for (ANCOVA)",
                           choices = c("None" = "")),
        bslib::accordion(
          open = FALSE,
          bslib::accordion_panel(
            "Model options",
            shiny::radioButtons(
              "tr_time", "Shape over time",
              choices = c("Smooth curve (spline)" = "spline",
                          "Each day separately" = "factor",
                          "Straight line" = "linear"),
              selected = "spline"
            ),
            shiny::conditionalPanel(
              "input.tr_time == 'spline'",
              shiny::sliderInput("tr_df", "Curve flexibility (df)",
                                 min = 2, max = 6, value = 3, step = 1)
            ),
            shiny::checkboxInput("tr_slope",
                                 "Random day slope per animal", TRUE),
            shiny::checkboxInput("tr_run_effect",
                                 "Run as a random effect (3+ runs)", TRUE),
            shiny::radioButtons(
              "tr_contrasts", "Day-by-day comparisons",
              choices = c("First factor within the others" = "first",
                          "All pairs of groups" = "all"),
              selected = "first"
            ),
            shiny::helpText(
              "The group x day test asks whether the groups change",
              "differently over time. With two or more factors, the",
              "first is compared within each level of the others (e.g.",
              "burn vs sham at each housing temperature)."
            )
          )
        ),
        shiny::actionButton("tr_run", "Fit trajectories",
                            class = "btn-primary w-100 mt-2",
                            icon = shiny::icon("chart-line"))
      ),
      shiny::uiOutput("tr_status"),
      bslib::card(
        bslib::card_header("Trajectory"),
        shiny::plotOutput("tr_plot", height = "380px"),
        shiny::uiOutput("tr_plot_note")
      ),
      shiny::uiOutput("tr_results"),
      bslib::card(
        bslib::card_header("Download"),
        shiny::div(
          class = "d-flex gap-2 flex-wrap",
          shiny::downloadButton("tr_dl_data", "Data used (.csv)"),
          shiny::downloadButton("tr_dl_results", "Trajectory results (.csv)")
        )
      )
    )
  )
}
