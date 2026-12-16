# ============================================================
# app_ui.R
# metaboTypeR
#
# User interface for the phenotype-driver Shiny app.
# ============================================================

app_ui <- function() {

  theme <- bslib::bs_theme(
    version = 5,
    primary = "#2F6DB5"
  )

  bslib::page_navbar(
    title = "metaboTypeR",
    id = "nav",
    theme = theme,
    fillable = FALSE,

    app_import_ui(),

    # ----------------------------------------------------------
    # 2. Data
    # ----------------------------------------------------------

    bslib::nav_panel(
      "2. Data",
      value = "data",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          width = 320,
          shiny::radioButtons(
            "source", "Data source",
            choices = c("Simulated demo data" = "demo",
                        "Imported in step 1" = "imported",
                        "Upload processed data" = "upload"),
            selected = "demo"
          ),
          shiny::conditionalPanel(
            "input.source == 'imported'",
            shiny::helpText(
              "Uses the aligned, QC'd data from the Import & align tab."
            )
          ),
          shiny::conditionalPanel(
            "input.source == 'upload'",
            shiny::fileInput(
              "file", NULL,
              accept = c(".csv", ".tsv", ".txt", ".rds"),
              placeholder = ".csv, .tsv or .rds"
            ),
            shiny::helpText(
              "One row per animal per time bin (for example hourly),",
              "after QC. An .rds file can hold a data frame or a",
              "metabo_analysis object."
            )
          ),
          shiny::hr(),
          shiny::h6("Study structure"),
          shiny::selectInput("subject_var", "Animal ID column",
                             choices = NULL),
          shiny::selectInput("day_var", "Experimental day column",
                             choices = NULL),
          shiny::selectInput("time_var", "Experimental hour column",
                             choices = NULL),
          shiny::selectInput("group_var", "Group column",
                             choices = NULL)
        ),
        shiny::uiOutput("data_status"),
        bslib::layout_column_wrap(
          width = 1 / 3,
          fill = FALSE,
          bslib::value_box("Rows", shiny::textOutput("n_rows")),
          bslib::value_box("Animals", shiny::textOutput("n_subjects")),
          bslib::value_box("Days", shiny::textOutput("n_days"))
        ),
        bslib::card(
          bslib::card_header("Columns"),
          shiny::tableOutput("column_table")
        ),
        bslib::card(
          bslib::card_header("First rows"),
          shiny::div(style = "overflow-x: auto;",
                     shiny::tableOutput("preview"))
        )
      )
    ),

    app_outcomes_ui(),

    app_rhythm_ui(),

    app_trajectory_ui(),

    app_ee_ui(),

    # ----------------------------------------------------------
    # 4. Drivers (attribution setup)
    # ----------------------------------------------------------

    bslib::nav_panel(
      "Drivers",
      value = "model",
      bslib::layout_columns(
        col_widths = c(7, 5),
        bslib::card(
          bslib::card_header("What do you want to explain?"),
          shiny::selectInput("outcome", "Phenotype (outcome)",
                             choices = NULL),
          shiny::selectizeInput(
            "adjustment", "Adjust for",
            choices = NULL, multiple = TRUE,
            options = list(placeholder = "e.g. sex, exp.day")
          ),
          shiny::helpText(
            "Held constant in every model and never attributed.",
            "Must include the day column, which also gets a",
            "random slope per animal."
          ),
          shiny::selectizeInput(
            "drivers", "Experimental drivers",
            choices = NULL, multiple = TRUE,
            options = list(placeholder = "e.g. injury, housing_temp")
          ),
          shiny::helpText(
            "What you manipulated: treatment, genotype, diet,",
            "temperature."
          ),
          shiny::selectizeInput(
            "mechanisms", "Physiological mechanisms",
            choices = NULL, multiple = TRUE,
            options = list(placeholder = "e.g. food intake, activity")
          ),
          shiny::helpText(
            "Measured physiology that may carry the drivers' effect:",
            "food intake, activity, body mass. Attributed after",
            "adjusting for the drivers."
          ),
          shiny::checkboxInput(
            "include_general",
            "Also attribute all drivers and mechanisms together",
            value = FALSE
          ),
          bslib::accordion(
            open = FALSE,
            class = "mb-3",
            bslib::accordion_panel(
              "Interactions",
              shiny::selectizeInput(
                "interactions",
                "Does one factor change the effect of another?",
                choices = NULL, multiple = TRUE,
                options = list(placeholder = "e.g. injury \u00d7 housing_temp")
              ),
              shiny::helpText(
                "Pairs of drivers or adjustment variables, e.g. injury x",
                "housing, diet x injury, injury x treatment. Each",
                "interaction is attributed as its own driver, and its",
                "effect is shown within each level of the second variable."
              )
            ),
            bslib::accordion_panel(
              "Runs and subgroups",
              shiny::selectInput("drv_run_var",
                                 "Run as a random effect (3+ runs)",
                                 choices = c("(none)" = "")),
              shiny::selectInput("drv_split_by",
                                 "Analyse separately within each level of",
                                 choices = c("(none)" = "")),
              shiny::helpText(
                "Splitting by a factor (e.g. housing temperature) runs",
                "the whole attribution within each level, so that factor",
                "cannot take the shares. Moving it to 'Adjust for' does",
                "the same in one model."
              )
            ),
            bslib::accordion_panel(
              "Confidence intervals",
              shiny::numericInput("drv_bootstrap",
                                  "Bootstrap resamples of animals",
                                  value = 0, min = 0, max = 500, step = 10),
              shiny::helpText(
                "0 = none. Every model is refitted per resample: 50",
                "resamples of hourly data can take 10-30 minutes.",
                "Use 200+ for a final report."
              )
            )
          ),
          shiny::uiOutput("spec_messages"),
          shiny::actionButton(
            "run", "Run attribution",
            class = "btn-primary btn-lg",
            icon = shiny::icon("play")
          )
        ),
        bslib::card(
          bslib::card_header("How this works"),
          shiny::p(
            "Each model is a linear mixed model with a random",
            "intercept and day slope per animal. Variance explained",
            "is the Nakagawa marginal R\u00b2 of the fixed effects."
          ),
          shiny::tags$ol(
            shiny::tags$li(
              shiny::strong("Drivers: "),
              "how much extra R\u00b2 the experimental factors add",
              "beyond the adjustment variables."
            ),
            shiny::tags$li(
              shiny::strong("Mechanisms: "),
              "how much more the physiological variables add once",
              "the drivers are already in the model."
            )
          ),
          shiny::p(
            "Within each step, the gain is split between variables",
            "with a Shapley decomposition: every combination of",
            "variables is fitted and each variable gets its average",
            "contribution. Shares always add up to the gain."
          ),
          shiny::p(
            shiny::strong("Shares are not effect sizes. "),
            "A factor with a large effect, such as housing",
            "temperature, can take almost all the share while another,",
            "such as injury, has a smaller but consistent and",
            "significant effect. The results also give each driver's",
            "effect in the outcome's units, and each share as a",
            "percentage of the variance left after the adjustment",
            "variables."
          ),
          shiny::p(
            shiny::em(
              "Shapley shares describe variance explained, not",
              "causal effects."
            )
          ),
          shiny::uiOutput("run_size")
        )
      )
    ),

    # ----------------------------------------------------------
    # 3. Results
    # ----------------------------------------------------------

    bslib::nav_panel(
      "Driver results",
      value = "results",
      shiny::uiOutput("results_body")
    ),

    bslib::nav_spacer(),
    bslib::nav_item(
      shiny::tags$span(
        class = "navbar-text small",
        paste0("v", utils::packageVersion("metaboTypeR"))
      )
    )
  )
}
