# ============================================================
# app_ee_ui.R
# metaboTypeR
#
# "EE components" tab: within-animal decomposition of energy
# expenditure into resting, activity and food-related parts;
# thermoregulatory cost of housing temperature; energy balance
# check against body mass change.
# ============================================================

app_ee_ui <- function() {

  bslib::nav_panel(
    "EE components",
    value = "ee",
    bslib::navset_card_underline(
      id = "ee_section",

      # --------------------------------------------------------
      # Decomposition
      # --------------------------------------------------------

      bslib::nav_panel(
        "Decomposition",
        value = "decomp",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 330,
            guide_link("ee"),
            shiny::selectInput("ee_metric", "Component", choices = NULL),
            shiny::uiOutput("ee_description"),
            shiny::selectizeInput("ee_factors", "Compare groups by",
                                  choices = NULL, multiple = TRUE),
            shiny::sliderInput("ee_days", "Experimental days",
                               min = 1, max = 2, value = c(1, 2),
                               step = 1),
            shiny::selectInput("ee_cov", "Adjust for (ANCOVA)",
                               choices = c("None" = "")),
            bslib::accordion(
              open = FALSE,
              bslib::accordion_panel(
                "Decomposition options",
                shiny::radioButtons(
                  "ee_unit", "Fit the regression",
                  choices = c("Once per animal over the selected days" =
                                "animal",
                              "Per animal and day" = "day"),
                  selected = "animal"
                ),
                shiny::selectInput("ee_activity", "Activity measure",
                                   choices = NULL),
                shiny::checkboxInput("ee_use_food",
                                     "Include food intake (TEF)", TRUE),
                shiny::numericInput("ee_food_lag",
                                    "Hours of food counted per hour", 2,
                                    min = 1, max = 4),
                shiny::numericInput("ee_min_hours",
                                    "Hours needed per fit", 18,
                                    min = 8, max = 300)
              ),
              bslib::accordion_panel(
                "Model options",
                shiny::radioButtons(
                  "ee_day_model", "Experimental day in the model",
                  choices = c("Linear trend" = "linear",
                              "Each day separately" = "factor",
                              "Leave out" = "none"),
                  selected = "linear"
                ),
                shiny::checkboxInput("ee_run_effect",
                                     "Run as a random effect (3+ runs)",
                                     TRUE)
              )
            ),
            shiny::actionButton("ee_run", "Compare groups",
                                class = "btn-primary w-100 mt-2",
                                icon = shiny::icon("chart-column"))
          ),
          shiny::uiOutput("ee_status"),
          shiny::div(
            class = "alert alert-light border small",
            "Each animal's hourly EE is regressed on its hourly activity",
            " and the food it ate in the current and preceding hours.",
            " The intercept is EE at rest without recent feeding; the",
            " slopes are the cost of moving and of eating. Activity and",
            " feeding often fall in the same hours, so the food term is",
            " imprecise: compare groups rather than single animals."
          ),
          bslib::layout_columns(
            col_widths = c(6, 6),
            bslib::card(
              bslib::card_header("Where the energy goes"),
              shiny::plotOutput("ee_share_plot", height = "320px"),
              shiny::helpText("Mean share of EE per group: resting,",
                              "activity and food.")
            ),
            bslib::card(
              bslib::card_header(
                class = "d-flex justify-content-between align-items-center",
                shiny::textOutput("ee_metric_title", inline = TRUE),
                shiny::div(class = "small",
                           shiny::checkboxInput("ee_show_animals",
                                                "Show each animal", FALSE))
              ),
              hover_plot_output("ee_metric_plot", "320px")
            )
          ),
          shiny::uiOutput("ee_results"),
          bslib::card(
            bslib::card_header("Download"),
            shiny::div(
              class = "d-flex gap-2 flex-wrap",
              shiny::downloadButton("ee_dl_table",
                                    "EE components (.csv)"),
              shiny::downloadButton("ee_dl_results",
                                    "Comparison results (.csv)")
            )
          )
        )
      ),

      # --------------------------------------------------------
      # Thermoregulatory cost
      # --------------------------------------------------------

      bslib::nav_panel(
        "Thermoregulatory cost",
        value = "thermo",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 330,
            shiny::selectInput("th_outcome", "Energy outcome",
                               choices = NULL),
            shiny::selectInput("th_housing", "Housing temperature column",
                               choices = NULL),
            shiny::selectInput("th_warm", "Warmer (reference) level",
                               choices = NULL),
            shiny::selectizeInput("th_by", "Within each level of",
                                  choices = NULL, multiple = TRUE),
            shiny::sliderInput("th_days", "Experimental days",
                               min = 1, max = 2, value = c(1, 2),
                               step = 1),
            shiny::selectInput("th_cov", "Adjust for (ANCOVA)",
                               choices = c("None" = "")),
            shiny::checkboxInput("th_run_effect",
                                 "Run as a random effect (3+ runs)", TRUE),
            shiny::actionButton("th_run", "Estimate cost",
                                class = "btn-primary w-100 mt-2",
                                icon = shiny::icon("temperature-low"))
          ),
          shiny::div(
            class = "alert alert-light border small",
            "Extra energy spent at the cooler housing temperature, as",
            " the difference in estimated means (cooler minus warmer)",
            " within each group and phase. If each run was housed at a",
            " single temperature, housing is confounded with run: the",
            " cost then rests on few runs and its CI is wide."
          ),
          shiny::uiOutput("th_results")
        )
      ),

      # --------------------------------------------------------
      # Energy balance
      # --------------------------------------------------------

      bslib::nav_panel(
        "Energy balance",
        value = "balance",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 330,
            shiny::sliderInput("eb_days", "Experimental days",
                               min = 1, max = 2, value = c(1, 2),
                               step = 1),
            shiny::helpText(
              "Energy balance = food eaten x diet kcal/g minus total",
              "EE (from hourly kcal/hr), per day. Set the diet on the",
              "Import & align tab."
            )
          ),
          shiny::uiOutput("eb_status"),
          bslib::layout_columns(
            col_widths = c(7, 5),
            bslib::card(
              bslib::card_header("Energy balance vs body mass change"),
              hover_plot_output("eb_plot", "360px")
            ),
            bslib::card(
              bslib::card_header("What it means"),
              shiny::uiOutput("eb_summary")
            )
          )
        )
      )
    )
  )
}
