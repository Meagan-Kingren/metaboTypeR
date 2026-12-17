# ============================================================
# app_ui.R
# metaboTypeR
#
# User interface for the phenotype-driver Shiny app.
# ============================================================

app_ui <- function() {

  theme <- app_bs_theme()

  bslib::page_navbar(
    title = "metaboTypeR",
    id = "nav",
    theme = theme,
    fillable = FALSE,
    header = shiny::tagList(
      shiny::tags$head(shiny::tags$style(shiny::HTML(
        paste(app_css(), app_beta_css(), app_guide_css(), sep = "\n")))),
      app_beta_banner()
    ),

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
          guide_link("import"),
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
          guide_link("drivers"),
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
              "Time windows",
              shiny::checkboxInput("drv_windows_on",
                                   "Attribute separately in two windows",
                                   FALSE),
              window_inputs("drv_w"),
              shiny::helpText(
                "E.g. acute vs chronic: shows whether the drivers and",
                "mechanisms shift over the experiment. Uses the day",
                "column."
              )
            ),
            bslib::accordion_panel(
              "Within vs between animals",
              shiny::checkboxInput(
                "drv_within_between",
                "Split each mechanism into between- and within-animal parts",
                FALSE),
              shiny::helpText(
                "Between: do animals that eat more (on average) spend",
                "more energy? Within: does an animal spend more in the",
                "hours it eats more? Doubles the number of mechanisms."
              )
            ),
            bslib::accordion_panel(
              "Confidence intervals",
              shiny::numericInput("drv_bootstrap",
                                  "Bootstrap resamples of animals",
                                  value = 0, min = 0,
                                  max = min(500, app_max_bootstrap("drivers")),
                                  step = 10),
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

    app_mediation_ui(),

    bslib::nav_spacer(),

    app_guide_ui(),

    app_about_ui(),
    bslib::nav_item(
      shiny::tags$span(
        class = "navbar-text small",
        paste0("v", app_version(), if (app_is_beta()) " beta")
      )
    )
  )
}



# ------------------------------------------------------------
# Light and dark Bootstrap themes
# ------------------------------------------------------------

app_bs_theme <- function() {
  if (app_mode() == "dark") {
    bslib::bs_theme(
      version = 5,
      bg = "#0f1216",
      fg = "#e4e7eb",
      primary = "#4A86D8",
      secondary = "#4b5563",
      success = "#5FA35D",
      info = "#4BA3C7",
      warning = "#E0A43A",
      danger = "#E06C5F",
      "card-bg" = "#161a20",
      "card-border-color" = "#262c35",
      "input-bg" = "#1b2027",
      "input-border-color" = "#353c46",
      "border-color" = "#2b313a",
      "navbar-bg" = "#0b0d10",
      "table-striped-bg" = "rgba(255, 255, 255, 0.035)",
      "accordion-bg" = "#161a20",
      "accordion-button-active-bg" = "#1d2836",
      "accordion-button-active-color" = "#e4e7eb"
    )
  } else {
    bslib::bs_theme(version = 5, primary = "#2F6DB5")
  }
}


app_css <- function() {
  if (app_mode() != "dark") return(app_hover_css())
  paste(
    app_hover_css(),
    # light alerts and backgrounds would glare on a dark page
    ".alert-light { background-color: #1b2027; color: #d6dbe1;",
    "  border-color: #2b313a !important; }",
    ".alert-info { background-color: #13283a; color: #cfe3f5;",
    "  border-color: #1f4566; }",
    ".alert-warning { background-color: #33270f; color: #f1dcb0;",
    "  border-color: #5c4518; }",
    ".alert-danger { background-color: #3a1715; color: #f3c9c4;",
    "  border-color: #6b2722; }",
    ".alert-secondary { background-color: #20252c; color: #d6dbe1;",
    "  border-color: #333a44; }",
    ".bg-light { background-color: #1b2027 !important; }",
    ".text-muted { color: #9aa4b1 !important; }",
    ".card-header { background-color: #1b2027; }",
    ".selectize-input, .selectize-dropdown { background: #1b2027 !important;",
    "  color: #e4e7eb !important; border-color: #353c46 !important; }",
    ".selectize-input input { color: #e4e7eb !important; }",
    ".selectize-dropdown .active { background: #24415f !important; }",
    ".selectize-input .item { color: #e4e7eb; }",
    ".irs--shiny .irs-line { background: #2b313a; border-color: #2b313a; }",
    ".irs--shiny .irs-grid-text, .irs--shiny .irs-min, .irs--shiny .irs-max",
    "  { color: #9aa4b1; background: transparent; }",
    ".shiny-file-input-progress .progress-bar { background-color: #4A86D8; }",
    ".form-control::placeholder { color: #7c8693; }",
    ".shiny-notification { background: #1b2027; color: #e4e7eb;",
    "  border-color: #353c46; }",
    "pre, code { background: #1b2027; color: #e4e7eb; }",
    ".accordion-button::after { filter: invert(0.8) grayscale(1); }",
    ".accordion-button:not(.collapsed)::after { filter: invert(0.8) grayscale(1); }",
    ".btn-default, .btn-outline-secondary { color: #d6dbe1;",
    "  border-color: #3a424d; background-color: #1b2027; }",
    ".btn-default:hover { background-color: #24415f; color: #fff; }",
    sep = "\n"
  )
}
