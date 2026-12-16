# ============================================================
# app_import_server.R
# metaboTypeR
#
# Server logic for the "Import & align" tab. Returns a
# reactive holding the latest metabo_import result.
# ============================================================

app_import_server <- function(input, output, session) {

  # ----------------------------------------------------------
  # Uploaded macro files
  # ----------------------------------------------------------

  macro <- shiny::reactive({
    shiny::req(input$macro_files)
    f <- input$macro_files
    tryCatch({
      files <- lapply(seq_len(nrow(f)), function(i) {
        app_read_macro(f$datapath[i], f$name[i])
      })
      names(files) <- make.unique(f$name)
      list(files = files, error = NULL)
    }, error = function(e) {
      list(files = NULL, error = conditionMessage(e))
    })
  })

  macro_files <- shiny::reactive({
    m <- macro()
    shiny::req(m$files)
    m$files
  })

  start_table <- shiny::reactive({
    if (is.null(input$start_table)) return(NULL)
    tab <- tryCatch(
      utils::read.csv(input$start_table$datapath, check.names = FALSE,
                      stringsAsFactors = FALSE,
                      fileEncoding = "UTF-8-BOM"),
      error = function(e) NULL
    )
    if (is.null(tab) || !"start_time" %in% names(tab)) return(NULL)
    tab[!is.na(tab$start_time) & nzchar(tab$start_time), , drop = FALSE]
  })

  metadata <- shiny::reactive({
    if (is.null(input$metadata_file)) return(NULL)
    tryCatch(
      utils::read.csv(input$metadata_file$datapath, check.names = FALSE,
                      stringsAsFactors = FALSE,
                      fileEncoding = "UTF-8-BOM"),
      error = function(e) NULL
    )
  })

  body_comp <- shiny::reactive({
    if (is.null(input$bodycomp_file)) return(NULL)
    tryCatch(mt_read_body_composition(input$bodycomp_file$datapath),
             error = function(e) NULL)
  })

  shiny::observeEvent(body_comp(), {
    bc <- body_comp()
    cols <- names(bc)[nzchar(names(bc))]
    guess <- guess_body_composition_cols(bc)
    shiny::updateSelectInput(
      session, "bc_id_col", choices = cols,
      selected = {
        id <- app_guess_column(cols, c("Animal", "animal", "subject.id",
                                       "Animal #", "Animal ID", "ID",
                                       "Mouse"))
        if (!nzchar(id)) {
          id <- grep("animal|mouse|subject|^id", cols, value = TRUE,
                     ignore.case = TRUE)[1]
        }
        id
      }
    )
    shiny::updateSelectInput(session, "bc_lean_col",
                             choices = c("(none)" = "", cols),
                             selected = guess[["lean"]])
    shiny::updateSelectInput(session, "bc_fat_col",
                             choices = c("(none)" = "", cols),
                             selected = guess[["fat"]])
  })

  # ----------------------------------------------------------
  # Diet
  # ----------------------------------------------------------

  diet_group_columns <- shiny::reactive({
    cols <- character()
    meta <- metadata()
    if (!is.null(meta)) {
      cols <- names(meta)[vapply(meta, function(x) {
        !is.numeric(x) && length(unique(x)) >= 2 && length(unique(x)) <= 20
      }, logical(1))]
    }
    if (!is.null(input$macro_files)) {
      d <- macro_files()[[1]]
      more <- names(d)[vapply(d, function(x) {
        !is.numeric(x) && length(unique(x)) >= 2 && length(unique(x)) <= 20
      }, logical(1))]
      cols <- c(cols, more)
    }
    setdiff(unique(cols), c("DateTime", input$imp_animal_col))
  })

  shiny::observe({
    cols <- diet_group_columns()
    shiny::updateSelectInput(
      session, "diet_by", choices = cols,
      selected = if (isTRUE(shiny::isolate(input$diet_by) %in% cols)) {
        shiny::isolate(input$diet_by)
      } else app_guess_column(cols, c("diet", "Diet", "group", "treatment"))
    )
  })

  diet_levels <- shiny::reactive({
    shiny::req(input$diet_by)
    meta <- metadata()
    vals <- if (!is.null(meta) && input$diet_by %in% names(meta)) {
      meta[[input$diet_by]]
    } else {
      unlist(lapply(macro_files(), function(d) d[[input$diet_by]]))
    }
    lv <- sort(unique(as.character(stats::na.omit(vals))))
    if (identical(input$excl_col, input$diet_by)) {
      lv <- setdiff(lv, input$excl_values)
    }
    lv
  })

  output$diet_levels <- shiny::renderUI({
    lv <- diet_levels()
    shiny::tagList(
      shiny::p(class = "small mb-1", "kcal/g for each group:"),
      lapply(seq_along(lv), function(i) {
        shiny::numericInput(paste0("diet_kcal_", i), lv[i], value = NA,
                            min = 1, max = 10, step = 0.01)
      })
    )
  })

  diet_spec <- shiny::reactive({
    mode <- input$diet_mode %||% "none"
    if (mode == "one") {
      k <- input$diet_kcal
      if (is.null(k) || is.na(k)) {
        stop("Enter the diet's kcal/g, or set Diet to 'Not specified'.",
             call. = FALSE)
      }
      list(kcal = k, by = NULL)
    } else if (mode == "by_group") {
      lv <- diet_levels()
      k <- vapply(seq_along(lv), function(i) {
        v <- input[[paste0("diet_kcal_", i)]]
        if (is.null(v)) NA_real_ else as.numeric(v)
      }, numeric(1))
      if (anyNA(k)) {
        stop("Enter kcal/g for every diet group: ",
             paste(lv[is.na(k)], collapse = ", "), ".", call. = FALSE)
      }
      list(kcal = stats::setNames(k, lv), by = input$diet_by)
    } else {
      list(kcal = NULL, by = NULL)
    }
  })

  circadian <- shiny::reactive({
    if (is.null(input$circadian_file)) return(NULL)
    tryCatch(
      utils::read.csv(input$circadian_file$datapath, check.names = FALSE,
                      stringsAsFactors = FALSE,
                      fileEncoding = "UTF-8-BOM"),
      error = function(e) NULL
    )
  })

  shiny::observeEvent(circadian(), {
    cols <- names(circadian())
    cols <- cols[nzchar(cols)]
    shiny::updateSelectInput(
      session, "circ_id_col", choices = cols,
      selected = app_guess_column(cols, c("Animal", "animal",
                                          "subject.id", "ID"))
    )
    shiny::updateSelectInput(
      session, "circ_day_col", choices = cols,
      selected = app_guess_column(cols, c("Day", "day", "exp.day"))
    )
    shiny::updateSelectInput(
      session, "circ_cycle_col", choices = cols,
      selected = app_guess_column(cols, c("Cycle", "cycle"))
    )
  })

  output$import_intro <- shiny::renderUI({
    if (is.null(input$macro_files)) {
      return(shiny::div(
        class = "alert alert-info",
        shiny::strong("Start here if you have macro output files. "),
        "Upload one .csv per run, set each run's start time, then",
        "press Align and QC. If your data is already aligned and",
        "QC'd, go straight to the Data tab."
      ))
    }
    m <- macro()
    if (!is.null(m$error)) {
      return(shiny::div(class = "alert alert-danger",
                        shiny::strong("Could not read the files: "),
                        m$error))
    }
    NULL
  })

  # Animal column choices, from the columns shared by all files.
  shiny::observeEvent(macro_files(), {
    shared <- Reduce(intersect, lapply(macro_files(), names))
    shiny::updateSelectInput(
      session, "imp_animal_col", choices = shared,
      selected = app_guess_column(shared, c("Animal", "animal", "Cage",
                                            "cage", "subject.id"))
    )
  })

  shiny::observeEvent(metadata(), {
    cols <- names(metadata())
    cols <- cols[nzchar(cols)]
    shiny::updateSelectInput(
      session, "meta_id_col", choices = cols,
      selected = app_guess_column(cols, c("Animal", "animal", "Cage"))
    )
  })

  # ----------------------------------------------------------
  # One row of inputs per file
  # ----------------------------------------------------------

  output$run_rows <- shiny::renderUI({

    if (is.null(input$macro_files)) {
      return(shiny::p(class = "text-muted mb-0",
                      "No files uploaded yet."))
    }

    files <- macro_files()
    starts <- start_table()
    animal_col <- shiny::isolate(input$imp_animal_col)

    rows <- lapply(seq_along(files), function(i) {

      d <- files[[i]]
      fname <- names(files)[i]
      label <- tools::file_path_sans_ext(fname)
      dt_col <- app_guess_datetime_col(d)
      info <- app_describe_macro(d, dt_col, animal_col)

      start <- app_format_time(info$first)
      from_table <- FALSE

      if (!is.null(starts)) {
        key <- if ("file" %in% names(starts)) {
          match(fname, starts$file)
        } else NA_integer_
        if (is.na(key) && "run_id" %in% names(starts)) {
          key <- match(label, starts$run_id)
          if (is.na(key)) {
            # TS_run1 -> run1 style labels
            key <- match(TRUE, vapply(starts$run_id, function(r) {
              nzchar(r) && grepl(paste0("(^|[^A-Za-z0-9])", r, "$"),
                                 label)
            }, logical(1)))
            if (!is.na(key)) label <- starts$run_id[key]
          }
        }
        if (!is.na(key)) {
          start <- as.character(starts$start_time[key])
          from_table <- TRUE
        }
      }

      text_cols <- names(d)[!vapply(d, is.numeric, logical(1))]

      bslib::card(
        class = "mb-2",
        bslib::card_body(
          padding = 10,
          shiny::div(
            class = "small text-muted mb-1",
            shiny::strong(fname), " \u2014 ",
            format(info$rows, big.mark = ","), " rows, ",
            info$animals, " animals, ",
            app_format_time(info$first), " to ",
            app_format_time(info$last),
            if (info$blank > 0) {
              shiny::span(class = "text-warning",
                          paste0(" (", info$blank, " blank timestamps)"))
            },
            if (info$unparsed > 0) {
              shiny::span(class = "text-danger",
                          paste0(" (", info$unparsed,
                                 " timestamps unreadable)"))
            }
          ),
          bslib::layout_columns(
            col_widths = c(3, 4, 5),
            shiny::textInput(paste0("run_label_", i), "Run label",
                             label),
            shiny::selectInput(paste0("run_dt_", i), "Timestamp column",
                               choices = text_cols, selected = dt_col),
            shiny::textInput(
              paste0("run_start_", i),
              if (from_table) "Start time (from table)" else
                "Start time (default: first timestamp)",
              start
            )
          )
        )
      )
    })

    shiny::tagList(rows)
  })

  # Exclusion choices once metadata or files change.
  shiny::observe({
    files <- macro_files()
    animal_col <- input$imp_animal_col
    shiny::req(animal_col)
    animals <- sort(unique(unlist(lapply(files, function(d) {
      as.character(d[[animal_col]])
    }))))
    meta <- metadata()
    cols <- c(Reduce(intersect, lapply(files, names)),
              if (!is.null(meta)) names(meta))
    cols <- setdiff(unique(cols[nzchar(cols)]), animal_col)
    keep_cols <- cols[vapply(cols, function(cl) {
      vals <- if (!is.null(meta) && cl %in% names(meta)) meta[[cl]] else
        files[[1]][[cl]]
      n <- length(unique(vals))
      n >= 2 && n <= 30
    }, logical(1))]
    shiny::updateSelectInput(session, "excl_col",
                             choices = c("(none)" = "", keep_cols),
                             selected = shiny::isolate(input$excl_col))
    shiny::updateSelectizeInput(session, "excl_animals",
                                choices = animals,
                                selected = shiny::isolate(input$excl_animals))
  })

  shiny::observeEvent(input$excl_col, {
    cl <- input$excl_col
    vals <- character()
    if (nzchar(cl)) {
      meta <- metadata()
      vals <- if (!is.null(meta) && cl %in% names(meta)) {
        meta[[cl]]
      } else {
        unlist(lapply(macro_files(), function(d) d[[cl]]))
      }
      vals <- sort(unique(as.character(vals[!is.na(vals)])))
    }
    shiny::updateSelectizeInput(session, "excl_values", choices = vals)
  })

  # ----------------------------------------------------------
  # Build
  # ----------------------------------------------------------

  imported <- shiny::reactiveVal(NULL)
  import_error <- shiny::reactiveVal(NULL)

  app_demo_server(input, output, session, imported, import_error)

  shiny::observeEvent(input$build, {

    files <- macro_files()
    n <- length(files)

    runs <- data.frame(
      file = names(files),
      run_id = vapply(seq_len(n), function(i) {
        input[[paste0("run_label_", i)]] %||% ""
      }, character(1)),
      datetime_col = vapply(seq_len(n), function(i) {
        input[[paste0("run_dt_", i)]] %||% ""
      }, character(1)),
      start_time = vapply(seq_len(n), function(i) {
        input[[paste0("run_start_", i)]] %||% ""
      }, character(1)),
      stringsAsFactors = FALSE
    )

    meta <- metadata()
    win <- c(input$win_start, input$win_end)
    win <- vapply(win, function(x) {
      if (is.null(x) || length(x) == 0 || is.na(x)) NA_real_ else
        as.numeric(x)
    }, numeric(1))

    import_error(NULL)

    out <- shiny::withProgress(message = "Aligning runs", value = 0.3, {
      tryCatch({
        diet <- diet_spec()
        mt_import_runs(
          files = files,
          runs = runs,
          animal_col = input$imp_animal_col,
          window_hours = win,
          metadata = meta,
          metadata_col = input$meta_id_col %||% "Animal",
          exclude_col = input$excl_col,
          exclude_values = as.character(input$excl_values),
          exclude_animals = as.character(input$excl_animals),
          qc = isTRUE(input$do_qc),
          body_composition = body_comp(),
          body_composition_id = input$bc_id_col %||% "Animal",
          lean_col = input$bc_lean_col %||% "",
          fat_col = input$bc_fat_col %||% "",
          diet_kcal_per_g = diet$kcal,
          diet_by = diet$by,
          circadian = circadian(),
          circadian_id_col = input$circ_id_col %||% "Animal",
          circadian_day_col = input$circ_day_col %||% "Day",
          circadian_cycle_col = input$circ_cycle_col %||% "Cycle",
          config = metabo_config(
            lights_on = input$lights_on,
            lights_off = input$lights_off,
            rer_min = input$rer_min,
            rer_max = input$rer_max,
            max_food_event = input$max_food_event,
            max_water_event = input$max_water_event,
            max_bodymass = input$max_bodymass,
            bodymass_deviation = input$bodymass_deviation
          )
        )},
        error = function(e) {
          import_error(conditionMessage(e))
          NULL
        }
      )
    })

    imported(out)
  })

  # ----------------------------------------------------------
  # Results of the import
  # ----------------------------------------------------------

  output$import_results <- shiny::renderUI({

    if (!is.null(import_error())) {
      return(shiny::div(class = "alert alert-danger",
                        shiny::strong("Import stopped: "),
                        import_error()))
    }

    imp <- imported()
    if (is.null(imp)) return(NULL)

    d <- imp$data
    numeric_cols <- names(d)[vapply(d, is.numeric, logical(1))]
    numeric_cols <- setdiff(numeric_cols, c("exp.min", "exp.hour",
                                            "exp.day"))
    animal_cols <- intersect(c("subject.id", "Animal"), names(d))
    other_cols <- intersect(c("group", "injury", "housing_temp", "sex"),
                            names(d))
    by_cols <- c("Run" = "run_id",
                 stats::setNames(animal_cols,
                                 paste0("Animal (", animal_cols, ")")),
                 stats::setNames(other_cols, other_cols))

    shiny::tagList(
      shiny::div(
        class = "alert alert-success",
        shiny::strong("Aligned: "),
        format(nrow(d), big.mark = ","), " rows from ",
        length(unique(d$subject.id)), " animals in ",
        nrow(imp$runs), " run(s). ",
        if (length(imp$excluded_animals)) {
          paste0(length(imp$excluded_animals), " animal(s) excluded. ")
        },
        shiny::actionButton("use_import",
                            "Use this dataset for attribution",
                            class = "btn-success btn-sm ms-2",
                            icon = shiny::icon("arrow-right"))
      ),
      if (length(imp$notes)) {
        shiny::div(class = "alert alert-warning small",
                   shiny::tags$ul(class = "mb-0",
                                  lapply(imp$notes, shiny::tags$li)))
      },
      bslib::card(
        bslib::card_header("Alignment check"),
        bslib::layout_columns(
          col_widths = c(4, 4, 4),
          shiny::selectInput(
            "tl_var", "Variable", choices = numeric_cols,
            selected = app_guess_column(numeric_cols,
                                        c("kcal_hr_M", "kcal_hr",
                                          "VO2_M"))
          ),
          shiny::selectInput("tl_by", "Colour by", choices = by_cols),
          shiny::div()
        ),
        hover_plot_output("timeline", "330px"),
        shiny::helpText("Mean per hour. Grey bands are dark phase.",
                        "If runs are aligned, their daily rhythms line up.",
                        "Colour by the animal column and point at a line",
                        "to find an animal.")
      ),
      bslib::card(
        bslib::card_header("Runs"),
        shiny::div(style = "overflow-x: auto; white-space: nowrap;",
                   shiny::tableOutput("run_summary"))
      ),
      bslib::layout_columns(
        col_widths = c(5, 7),
        bslib::card(
          bslib::card_header("Rows kept at each step"),
          shiny::tableOutput("step_table")
        ),
        if (!is.null(imp$qc_log)) bslib::card(
          bslib::card_header("QC: values set to missing"),
          shiny::tableOutput("qc_table"),
          shiny::helpText(
            "Out-of-range values become NA. For food, water and",
            "activity, cumulative totals (_QC) skip removed events;",
            "per-bin amounts are in the _event columns."
          )
        )
      ),
      if (!is.null(imp$circadian_agreement)) {
        agr <- imp$circadian_agreement
        weak <- agr$Run[agr$Agree_pct < 90]
        bslib::card(
          bslib::card_header("Circadian merge check"),
          if (length(weak)) {
            shiny::div(
              class = "alert alert-warning small mb-2",
              shiny::strong("Check: "),
              paste(weak, collapse = ", "),
              if (length(weak) == 1) " has" else " have",
              " fewer than 90% of 12-hour phases where the circadian",
              " Avg_EE matches the hourly data."
            )
          },
          shiny::div(style = "overflow-x: auto;",
                     shiny::tableOutput("circ_agreement")),
          shiny::helpText(
            "For each 12-hour phase, the macro's Avg_EE is compared with",
            "the mean hourly kcal_hr_M (agreement = within 10%). Low",
            "agreement in most phases of a run suggests a wrong start",
            "time; in a few phases, gaps or exclusions in the macro's",
            "minute data. Day offset = days between the file's first",
            "day and the start day."
          )
        )
      },
      bslib::card(
        bslib::card_header("Download"),
        shiny::div(
          class = "d-flex gap-2",
          shiny::downloadButton("dl_aligned_csv", "Aligned data (.csv)"),
          shiny::downloadButton("dl_aligned_rds", "Aligned data (.rds)")
        )
      )
    )
  })

  timeline_plot <- shiny::reactive({
    imp <- imported()
    shiny::req(imp, input$tl_var, input$tl_by)
    app_plot_timeline(imp$data, input$tl_var, input$tl_by,
                      lights_on = input$lights_on,
                      lights_off = input$lights_off)
  })
  register_hover_plot(input, output, "timeline", timeline_plot)

  output$run_summary <- shiny::renderTable({
    shiny::req(imported())
    tab <- imported()$runs
    names(tab) <- gsub("_", " ", names(tab))
    tab
  }, digits = 2, striped = TRUE, spacing = "s")

  output$step_table <- shiny::renderTable({
    shiny::req(imported())
    s <- imported()$steps
    data.frame(
      Step = c(imported = "Read from files",
               aligned = "Timestamp readable",
               in_window = "Inside time window",
               after_exclusions = "After exclusions")[names(s)],
      Rows = format(unname(s), big.mark = ",")
    )
  }, striped = TRUE, spacing = "s")

  output$qc_table <- shiny::renderTable({
    shiny::req(imported()$qc_log)
    log <- imported()$qc_log
    names(log) <- c("Variable", "Removed", "Total", "%")
    log
  }, striped = TRUE, spacing = "s", digits = 2)

  output$circ_agreement <- shiny::renderTable({
    imp <- imported()
    shiny::req(imp$circadian_agreement)
    agr <- imp$circadian_agreement
    off <- imp$circadian_offsets
    pct <- function(x) ifelse(is.na(x), "", sprintf("%.1f", x))
    data.frame(
      Run = agr$Run,
      Phases = as.integer(agr$Phases),
      `Agree %` = pct(agr$Agree_pct),
      `Light %` = pct(agr$Light_pct),
      `Dark %` = pct(agr$Dark_pct),
      Correlation = ifelse(is.na(agr$Correlation), "",
                           sprintf("%.3f", agr$Correlation)),
      `Day offset` = as.integer(off$offset_days[match(agr$Run, off$run)]),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, spacing = "s", align = "lrrrrrr")

  output$dl_aligned_csv <- shiny::downloadHandler(
    filename = function() "metaboTypeR_aligned.csv",
    content = function(file) {
      utils::write.csv(imported()$data, file, row.names = FALSE)
    }
  )

  output$dl_aligned_rds <- shiny::downloadHandler(
    filename = function() "metaboTypeR_aligned.rds",
    content = function(file) saveRDS(imported(), file)
  )

  imported
}
