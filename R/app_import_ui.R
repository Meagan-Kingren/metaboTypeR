# ============================================================
# app_import_ui.R
# metaboTypeR
#
# "Import & align" tab: upload macro files from one or more
# runs, give each its timestamp column and start time, then
# align, trim, add metadata, exclude animals and run QC.
# ============================================================

app_import_ui <- function() {

  bslib::nav_panel(
    "1. Import & align",
    value = "import",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 340,
        guide_link("import"),
        app_demo_ui(),
        shiny::fileInput(
          "macro_files", "Macro output files (one per run)",
          multiple = TRUE, accept = c(".csv", ".txt"),
          placeholder = "Select one or more .csv files"
        ),
        shiny::selectInput("imp_animal_col", "Animal (cage) column",
                           choices = NULL),
        shiny::fileInput(
          "start_table", "Optional: start-time table",
          accept = ".csv", placeholder = "run_id or file, start_time"
        ),
        bslib::accordion(
          open = FALSE,
          bslib::accordion_panel(
            "Time window",
            shiny::numericInput("win_start", "Keep from hour", 0),
            shiny::numericInput("win_end", "Up to (not including) hour",
                                NA),
            shiny::helpText("Leave blank for no limit. Hours count from",
                            "each run's start time.")
          ),
          bslib::accordion_panel(
            "Metadata",
            shiny::fileInput("metadata_file", NULL, accept = ".csv",
                             placeholder = "Animal metadata .csv"),
            shiny::selectInput("meta_id_col", "Animal column in metadata",
                               choices = NULL),
            shiny::helpText("For example sex, group, treatment. Matched",
                            "to the animal column of the data files.")
          ),
          bslib::accordion_panel(
            "Body composition (DEXA)",
            shiny::fileInput("bodycomp_file", NULL, accept = ".csv",
                             placeholder = "Lean / fat mass .csv"),
            shiny::selectInput("bc_id_col", "Animal column", choices = NULL),
            shiny::div(
              class = "d-flex gap-2",
              shiny::selectInput("bc_lean_col", "Lean mass (g)",
                                 choices = NULL),
              shiny::selectInput("bc_fat_col", "Fat mass (g)",
                                 choices = NULL)
            ),
            shiny::helpText(
              "One row per animal, e.g. a DEXA or EchoMRI scan before the",
              "experiment. Exports with two header rows (measure, then",
              "Pre/Post) are read as e.g. 'Lean (g) Pre'; the Pre",
              "columns are picked by default. Matched on the animal",
              "column or subject.id.",
              "Lean/fat mass columns in the metadata file are used if no",
              "file is given. Energy expenditure is then adjusted for lean",
              "mass by default."
            )
          ),
          bslib::accordion_panel(
            "Diet",
            shiny::radioButtons(
              "diet_mode", "Is there one diet for all animals?",
              choices = c("Not specified" = "none",
                          "Yes, one diet" = "one",
                          "No, diets differ by group" = "by_group"),
              selected = "none"
            ),
            shiny::conditionalPanel(
              "input.diet_mode == 'one'",
              shiny::numericInput("diet_kcal", "Diet energy (kcal/g)",
                                  value = NA, min = 1, max = 10,
                                  step = 0.01)
            ),
            shiny::conditionalPanel(
              "input.diet_mode == 'by_group'",
              shiny::selectInput("diet_by", "Diet groups are defined by",
                                 choices = NULL),
              shiny::uiOutput("diet_levels")
            ),
            shiny::helpText(
              "Use the metabolizable energy from the diet's data sheet.",
              "Energy intake (food x kcal/g) and energy balance (intake",
              "minus expenditure) are then added to the outcomes."
            )
          ),
          bslib::accordion_panel(
            "Circadian summary",
            shiny::fileInput("circadian_file", NULL, accept = ".csv",
                             placeholder = "Macro circadian .csv"),
            shiny::selectInput("circ_id_col", "Animal column",
                               choices = NULL),
            shiny::div(
              class = "d-flex gap-2",
              shiny::selectInput("circ_day_col", "Day column",
                                 choices = NULL),
              shiny::selectInput("circ_cycle_col", "Cycle column",
                                 choices = NULL)
            ),
            shiny::helpText(
              "The macro's 12-hour light/dark summaries. Its days are",
              "counted from each file's first timestamp; they are",
              "renumbered from each run's start time before merging.",
              "The animal column is matched to subject.id, so the",
              "metadata usually needs to be uploaded too."
            )
          ),
          bslib::accordion_panel(
            "Exclusions",
            shiny::selectInput("excl_col", "Exclude by column",
                               choices = c("(none)" = "")),
            shiny::selectizeInput("excl_values", "Values to exclude",
                                  choices = NULL, multiple = TRUE),
            shiny::selectizeInput("excl_animals", "Animals to exclude",
                                  choices = NULL, multiple = TRUE)
          ),
          bslib::accordion_panel(
            "QC settings",
            shiny::checkboxInput("do_qc", "Run QC", TRUE),
            shiny::div(
              class = "d-flex gap-2",
              shiny::numericInput("lights_on", "Lights on (h)", 7,
                                  min = 0, max = 23),
              shiny::numericInput("lights_off", "Lights off (h)", 19,
                                  min = 0, max = 23)
            ),
            shiny::div(
              class = "d-flex gap-2",
              shiny::numericInput("rer_min", "RER min", 0.6, step = 0.05),
              shiny::numericInput("rer_max", "RER max", 1.2, step = 0.05)
            ),
            shiny::numericInput("max_food_event",
                                "Max food per time bin (g)", 1,
                                step = 0.1),
            shiny::numericInput("max_water_event",
                                "Max water per time bin (g)", 1,
                                step = 0.1),
            shiny::numericInput("max_bodymass", "Max body mass (g)", 50),
            shiny::numericInput("bodymass_deviation",
                                "Body mass deviation from rolling median",
                                0.05, step = 0.01)
          )
        ),
        shiny::actionButton("build", "Align and QC",
                            class = "btn-primary w-100 mt-2",
                            icon = shiny::icon("gears"))
      ),
      shiny::uiOutput("import_intro"),
      bslib::card(
        bslib::card_header("Runs: timestamp column and start time"),
        shiny::uiOutput("run_rows"),
        shiny::helpText(
          "Each run's start time becomes hour 0. Experimental minute,",
          "hour and day are counted from it, so runs recorded on",
          "different dates line up."
        )
      ),
      shiny::uiOutput("import_results")
    )
  )
}
