# ============================================================
# app_rhythm_ui.R
# metaboTypeR
#
# "Rhythms" tab: daily rhythm of an hourly variable, with
# cosinor metrics per animal and day, rhythm stability, and
# group comparisons.
# ============================================================

app_rhythm_ui <- function() {

  bslib::nav_panel(
    "Rhythms",
    value = "rhythms",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 330,
        guide_link("rhythms"),
        shiny::selectInput("rh_variable", "Variable", choices = NULL),
        shiny::selectInput("rh_metric", "Rhythm metric", choices = NULL),
        shiny::uiOutput("rh_description"),
        shiny::selectizeInput("rh_factors", "Compare groups by",
                              choices = NULL, multiple = TRUE),
        shiny::sliderInput("rh_days", "Experimental days",
                           min = 1, max = 2, value = c(1, 2), step = 1),
        bslib::accordion(
          open = FALSE,
          bslib::accordion_panel(
            "Model options",
            shiny::radioButtons(
              "rh_day_model", "Experimental day in the model",
              choices = c("Linear trend" = "linear",
                          "Each day separately" = "factor",
                          "Leave out" = "none"),
              selected = "linear"
            ),
            shiny::checkboxInput("rh_run_effect",
                                 "Run as a random effect (3+ runs)", TRUE),
            shiny::numericInput("rh_min_hours",
                                "Hours needed for a day", 20,
                                min = 12, max = 24),
            shiny::helpText(
              "Days with fewer hourly values are left out. Stability",
              "(IS, IV) needs at least 2 such days per animal."
            )
          )
        ),
        shiny::actionButton("rh_run", "Compare groups",
                            class = "btn-primary w-100 mt-2",
                            icon = shiny::icon("chart-column"))
      ),
      shiny::uiOutput("rh_status"),
      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(
          bslib::card_header(
            class = "d-flex justify-content-between align-items-center",
            "Average 24-hour profile",
            shiny::div(class = "small",
                       shiny::checkboxInput("rh_show_animals",
                                            "Show each animal", FALSE))
          ),
          hover_plot_output("rh_profile_plot", "320px"),
          shiny::helpText("Mean per hour after lights-on over the",
                          "selected days; grey = dark phase.")
        ),
        bslib::card(
          bslib::card_header(shiny::textOutput("rh_metric_title",
                                               inline = TRUE)),
          hover_plot_output("rh_metric_plot", "320px")
        )
      ),
      shiny::uiOutput("rh_results"),
      bslib::card(
        bslib::card_header("Download"),
        shiny::div(
          class = "d-flex gap-2 flex-wrap",
          shiny::downloadButton("rh_dl_daily",
                                "Rhythm metrics per day (.csv)"),
          shiny::downloadButton("rh_dl_stability",
                                "Rhythm stability per animal (.csv)"),
          shiny::downloadButton("rh_dl_results",
                                "Comparison results (.csv)")
        )
      )
    )
  )
}
