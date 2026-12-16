# ============================================================
# app_server.R
# metaboTypeR
#
# Server logic for the phenotype-driver Shiny app.
# ============================================================

app_server <- function(input, output, session) {

  # ----------------------------------------------------------
  # 1. Data
  # ----------------------------------------------------------

  demo_data <- mt_example_attribution_data()

  imported <- app_import_server(input, output, session)

  shiny::observeEvent(input$use_import, {
    shiny::updateRadioButtons(session, "source", selected = "imported")
    bslib::nav_select("nav", "data", session = session)
  })

  raw_data <- shiny::reactive({
    if (identical(input$source, "imported")) {
      shiny::req(imported())
      imported()$data
    } else if (identical(input$source, "upload")) {
      shiny::req(input$file)
      app_read_upload(input$file$datapath, input$file$name)
    } else {
      demo_data
    }
  })

  # Errors while reading are shown instead of crashing.
  data_ok <- shiny::reactive({
    tryCatch(
      list(data = raw_data(), error = NULL),
      error = function(e) {
        if (inherits(e, "shiny.silent.error")) stop(e)
        list(data = NULL, error = conditionMessage(e))
      }
    )
  })

  current_data <- shiny::reactive({
    res <- data_ok()
    shiny::req(res$data)
    res$data
  })

  output$data_status <- shiny::renderUI({
    if (identical(input$source, "imported") && is.null(imported())) {
      return(shiny::div(class = "alert alert-info",
                        "Nothing imported yet: use the Import & align tab."))
    }
    if (identical(input$source, "upload") && is.null(input$file)) {
      return(shiny::div(class = "alert alert-info",
                        "Choose a file to upload."))
    }
    res <- data_ok()
    if (!is.null(res$error)) {
      return(shiny::div(class = "alert alert-danger",
                        shiny::strong("Could not read the file: "),
                        res$error))
    }
    if (identical(input$source, "demo")) {
      shiny::div(
        class = "alert alert-secondary",
        "Simulated data: 24 mice, 5 days, hourly. Two experimental",
        "factors (injury, housing temperature) and three",
        "physiological variables. Values are made up for the demo."
      )
    }
  })

  # Update column choices whenever a new dataset arrives.
  shiny::observeEvent(current_data(), {

    d <- current_data()
    cols <- names(d)
    numeric_cols <- cols[vapply(d, is.numeric, logical(1))]
    is_demo <- identical(input$source, "demo")

    subject <- app_guess_column(cols, c("subject.id", "subject",
                                        "Animal", "animal", "ID"))
    day <- app_guess_column(cols, c("exp.day", "day", "Day"))
    hour <- app_guess_column(cols, c("exp.hour", "hour", "Hour"))
    group <- app_guess_column(cols, c("group", "Group"))

    shiny::updateSelectInput(session, "subject_var",
                             choices = cols, selected = subject)
    shiny::updateSelectInput(session, "day_var",
                             choices = numeric_cols, selected = day)
    shiny::updateSelectInput(session, "time_var",
                             choices = numeric_cols, selected = hour)
    shiny::updateSelectInput(session, "group_var",
                             choices = cols, selected = group)

    outcome <- if (is_demo) "kcal_hr" else app_guess_column(
      numeric_cols, c("kcal_hr_M", "kcal_hr", "EE", "Avg_EE", "TEE"))

    shiny::updateSelectInput(session, "outcome",
                             choices = numeric_cols, selected = outcome)

    sex_col <- app_guess_column(cols, c("sex", "Sex", "SEX"))
    adjustment <- unique(c(sex_col[nzchar(sex_col)],
                           day[nzchar(day)]))

    drivers <- intersect(
      c("injury", "housing_temp", "treatment", "genotype", "diet"),
      cols
    )

    # Prefer per-bin QC events over cumulative totals: they do
    # not depend on where each animal's series starts.
    mechanisms <- if (is_demo) {
      c("Food_g", "Activity_m", "BodyMass_g")
    } else if (all(c("Food_event", "PedMeters_event") %in% cols)) {
      intersect(c("Food_event", "BodyMass_QC", "PedMeters_event"), cols)
    } else {
      intersect(c("Food_QC", "BodyMass_QC", "PedMeters_QC"), cols)
    }

    shiny::updateSelectizeInput(session, "adjustment",
                                choices = cols, selected = adjustment)
    shiny::updateSelectizeInput(session, "drivers",
                                choices = cols, selected = drivers)
    shiny::updateSelectizeInput(session, "mechanisms",
                                choices = cols, selected = mechanisms)

    runs <- app_guess_column(cols, c("run_id", "run", "Run", "cohort"))
    shiny::updateSelectInput(session, "drv_run_var",
                             choices = c("(none)" = "", cols),
                             selected = runs)
    categorical <- cols[vapply(d, function(x) {
      !is.numeric(x) && length(unique(x)) >= 2 && length(unique(x)) <= 12
    }, logical(1))]
    shiny::updateSelectInput(session, "drv_split_by",
                             choices = c("(none)" = "", categorical),
                             selected = "")
  })

  # Interaction choices: every pair of drivers and adjustment
  # variables (other than the day column).
  shiny::observe({
    d <- current_data()
    vars <- unique(c(as.character(input$drivers),
                     setdiff(as.character(input$adjustment),
                             input$day_var)))
    vars <- intersect(vars, names(d))
    pairs <- if (length(vars) >= 2) utils::combn(vars, 2, simplify = FALSE)
             else list()
    values <- vapply(pairs, paste, character(1), collapse = ":")
    labels <- vapply(pairs, paste, character(1), collapse = " \u00d7 ")
    keep <- shiny::isolate(input$interactions)
    shiny::updateSelectizeInput(
      session, "interactions",
      choices = stats::setNames(values, labels),
      selected = intersect(keep, values)
    )
  })

  outcomes <- app_outcomes_server(input, output, session, current_data)
  app_rhythm_server(input, output, session, current_data)
  app_trajectory_server(input, output, session, current_data,
                        outcomes$phase_table)
  app_ee_server(input, output, session, current_data,
                outcomes$phase_table)
  app_mediation_server(input, output, session, outcomes$phase_table)

  # Driver windows follow the day column's range.
  shiny::observe({
    d <- current_data()
    shiny::req(input$day_var %in% names(d))
    days <- range(floor(d[[input$day_var]]), na.rm = TRUE)
    shiny::req(all(is.finite(days)))
    shiny::isolate(update_window_sliders(session, input, "drv_w", days))
  })

  output$n_rows <- shiny::renderText({
    format(nrow(current_data()), big.mark = ",")
  })

  output$n_subjects <- shiny::renderText({
    shiny::req(input$subject_var %in% names(current_data()))
    length(unique(current_data()[[input$subject_var]]))
  })

  output$n_days <- shiny::renderText({
    shiny::req(input$day_var %in% names(current_data()))
    length(unique(stats::na.omit(current_data()[[input$day_var]])))
  })

  output$column_table <- shiny::renderTable({
    tab <- app_column_summary(current_data())
    names(tab) <- c("Column", "Type", "% missing", "Distinct values")
    tab
  }, striped = TRUE, spacing = "s")

  output$preview <- shiny::renderTable({
    utils::head(current_data(), 6)
  }, striped = TRUE, spacing = "xs")

  # ----------------------------------------------------------
  # 2. Model specification
  # ----------------------------------------------------------

  spec <- shiny::reactive({
    list(
      outcome = input$outcome %||% "",
      subject_var = input$subject_var %||% "",
      group_var = input$group_var %||% "",
      day_var = input$day_var %||% "",
      time_var = input$time_var %||% "",
      adjustment = as.character(input$adjustment),
      drivers = as.character(input$drivers),
      mechanisms = as.character(input$mechanisms),
      include_general = isTRUE(input$include_general),
      interactions = as.character(input$interactions),
      run_var = input$drv_run_var %||% "",
      split_by = input$drv_split_by %||% "",
      bootstrap = as.integer(min(
        app_max_bootstrap("drivers"),
        max(0, as.integer(input$drv_bootstrap %||% 0), na.rm = TRUE))),
      windows = if (isTRUE(input$drv_windows_on)) {
        tryCatch(read_windows(input, "drv_w"), error = function(e) NULL)
      },
      within_between = isTRUE(input$drv_within_between)
    )
  })

  spec_problems <- shiny::reactive({
    app_check_spec(current_data(), spec())
  })

  output$spec_messages <- shiny::renderUI({
    problems <- spec_problems()
    if (length(problems) == 0L) {
      return(NULL)
    }
    shiny::div(
      class = "alert alert-warning",
      shiny::tags$ul(
        class = "mb-0",
        lapply(problems, shiny::tags$li)
      )
    )
  })

  output$run_size <- shiny::renderUI({
    s <- spec()
    shiny::req(length(spec_problems()) == 0L)
    n_drv <- length(s$drivers) + length(s$interactions)
    n_mech <- length(s$mechanisms) * (1 + isTRUE(s$within_between))
    n_models <- (if (n_drv) 2^n_drv else 0) +
      (if (n_mech) 2^n_mech else 0) +
      (if (s$include_general && n_drv &&
           length(s$mechanisms)) {
        2^(n_drv + n_mech)
      } else 0)
    parts <- if (nzchar(s$split_by)) {
      length(unique(stats::na.omit(current_data()[[s$split_by]])))
    } else 1
    parts <- parts * max(1, length(s$windows))
    n_models <- n_models * parts * (1 + s$bootstrap)
    used <- nrow(app_common_rows(current_data(), s))
    shiny::div(
      class = "alert alert-light mb-0",
      shiny::strong("This run: "),
      paste0(
        format(used, big.mark = ","), " complete rows (",
        format(nrow(current_data()) - used, big.mark = ","),
        " dropped for missing values), ",
        format(n_models, big.mark = ","), " mixed models",
        if (parts > 1) paste0(" (", parts, " separate parts)"),
        if (s$bootstrap > 0) paste0(", including ", s$bootstrap,
                                    " bootstrap resamples"),
        "."
      )
    )
  })

  # ----------------------------------------------------------
  # 3. Run
  # ----------------------------------------------------------

  result <- shiny::reactiveVal(NULL)
  run_error <- shiny::reactiveVal(NULL)

  shiny::observeEvent(input$run, {

    if (length(spec_problems()) > 0L) {
      shiny::showNotification(
        "Fix the highlighted problems before running.",
        type = "warning"
      )
      return()
    }

    run_error(NULL)

    out <- shiny::withProgress(
      message = "Fitting models",
      value = 0,
      {
        s <- spec()
        n_steps <- (length(s$drivers) > 0) + (length(s$mechanisms) > 0) +
          (s$include_general && length(s$drivers) > 0 &&
             length(s$mechanisms) > 0) + 1 + s$bootstrap / 5
        if (nzchar(s$split_by)) {
          n_steps <- n_steps *
            length(unique(stats::na.omit(current_data()[[s$split_by]])))
        }
        n_steps <- n_steps * max(1, length(s$windows))
        tryCatch(
          mt_run_driver_workflow(
            current_data(), spec(),
            progress = function(msg) {
              shiny::incProgress(1 / (n_steps + 1), detail = msg)
            }
          ),
          error = function(e) {
            run_error(conditionMessage(e))
            NULL
          }
        )
      }
    )

    result(out)
    bslib::nav_select("nav", "results", session = session)
  })

  # ----------------------------------------------------------
  # 4. Results
  # ----------------------------------------------------------

  # With a split analysis, one part is shown at a time.
  shown <- shiny::reactive({
    r <- result()
    shiny::req(r)
    if (inherits(r, "metabo_app_split")) {
      part <- input$results_part
      if (is.null(part) || !part %in% names(r$results)) {
        part <- names(r$results)[1]
      }
      r$results[[part]]
    } else r
  })

  output$results_body <- shiny::renderUI({

    if (!is.null(run_error())) {
      return(shiny::div(
        class = "alert alert-danger mt-3",
        shiny::strong("The analysis stopped with an error: "),
        run_error()
      ))
    }

    full <- result()

    if (is.null(full)) {
      return(shiny::div(
        class = "alert alert-info mt-3",
        "Set up the model on the Drivers tab and press Run attribution."
      ))
    }

    split_picker <- if (inherits(full, "metabo_app_split")) {
      bslib::card(
        class = "mt-3",
        bslib::card_header(paste0(
          "Analysed separately by ",
          paste(c(if (nzchar(full$split_by)) full$split_by,
                  if (length(full$windows)) "time window"),
                collapse = " and "))),
        shiny::radioButtons(
          "results_part", NULL, choices = names(full$results),
          selected = shiny::isolate(input$results_part) %||%
            names(full$results)[1],
          inline = TRUE),
        if (length(full$notes)) {
          shiny::p(class = "text-muted small mb-0",
                   paste(full$notes, collapse = " "))
        }
      )
    }

    r <- shown()
    att <- r$analysis$attribution

    partition_card <- function(nm, title, subtitle) {
      if (is.null(att[[nm]])) return(NULL)
      n_vars <- length(att[[nm]]$explanatory_covariates)
      bslib::card(
        bslib::card_header(title),
        shiny::p(class = "text-muted small mb-1", subtitle),
        shiny::plotOutput(paste0("plot_", nm),
                          height = paste0(90 + 55 * n_vars, "px"))
      )
    }

    all_warnings <- unlist(r$warnings, use.names = FALSE)

    effects_card <- if (!is.null(r$effects) && nrow(r$effects)) {
      bslib::card(
        bslib::card_header("Effect sizes: how large is each driver's effect?"),
        shiny::p(class = "text-muted small mb-1",
                 "Estimated difference between groups in ", r$spec$outcome,
                 " from one mixed model with all drivers, adjusted for the",
                 " same variables. Interactions show the first variable's",
                 " effect within each level of the second."),
        shiny::plotOutput("plot_effects",
                          height = paste0(80 + 42 * nrow(r$effects), "px")),
        shiny::div(style = "overflow-x: auto;",
                   shiny::tableOutput("effects_table"))
      )
    }

    shiny::tagList(
      split_picker,
      bslib::card(
        class = "mt-3",
        bslib::card_header("Summary"),
        shiny::tags$ul(lapply(app_headline(r), shiny::tags$li)),
        shiny::p(
          class = "text-muted small mb-0",
          format(r$n_obs, big.mark = ","), " observations from ",
          r$n_subjects, " animals; ",
          format(r$n_dropped, big.mark = ","),
          " rows dropped for missing values."
        )
      ),
      bslib::layout_columns(
        col_widths = c(5, 7),
        bslib::card(
          bslib::card_header("Variance explained, step by step"),
          shiny::plotOutput("plot_ladder", height = "360px")
        ),
        shiny::div(
          partition_card(
            "driver", "Which drivers matter",
            "Split of the drivers' gain in R\u00b2."
          ),
          partition_card(
            "mechanism", "Which mechanisms matter",
            "Split of the mechanisms' gain, after adjusting for drivers."
          )
        )
      ),
      effects_card,
      partition_card(
        "general", "All variables together",
        "Drivers and mechanisms competing for the same variance."
      ),
      bslib::card(
        bslib::card_header("Shares, step by step"),
        shiny::p(class = "text-muted small mb-1",
                 "Percent: share of each step's gain. Of remaining",
                 " variance: share of the variance not explained by the",
                 " adjustment variables (for mechanisms, also the",
                 " drivers)."),
        shiny::div(style = "overflow-x: auto;",
                   shiny::tableOutput("partition_table"))
      ),
      bslib::card(
        bslib::card_header("Diagnostics"),
        shiny::div(style = "overflow-x: auto;",
                   shiny::tableOutput("summary_table")),
        if (length(all_warnings) > 0L) {
          shiny::div(
            class = "alert alert-warning small",
            shiny::strong("Model warnings: "),
            paste0(length(all_warnings), " warning(s), ",
                   length(unique(all_warnings)), " distinct: "),
            shiny::tags$ul(lapply(unique(all_warnings), shiny::tags$li))
          )
        }
      ),
      bslib::card(
        bslib::card_header("Download"),
        shiny::div(
          class = "d-flex gap-2 flex-wrap",
          shiny::downloadButton("dl_partitions", "Attribution table (.csv)"),
          shiny::downloadButton("dl_effects", "Effect sizes (.csv)"),
          shiny::downloadButton("dl_summary", "Model summary (.csv)"),
          shiny::downloadButton("dl_analysis",
                                "Full analysis object (.rds)")
        )
      )
    )
  })

  output$plot_ladder <- shiny::renderPlot({
    app_plot_ladder(shown())
  }, res = 96)

  output$plot_effects <- shiny::renderPlot({
    r <- shown()
    shiny::req(r$effects)
    app_plot_driver_effects(r$effects, r$spec$outcome)
  }, res = 96)

  output$effects_table <- shiny::renderTable({
    r <- shown()
    shiny::req(r$effects)
    e <- r$effects
    out <- data.frame(
      Driver = e$Variable, Comparison = e$Comparison, Within = e$Within,
      Difference = sprintf("%.3g", e$Estimate),
      `95% CI` = sprintf("%.3g to %.3g", e$lower.CL, e$upper.CL),
      check.names = FALSE, stringsAsFactors = FALSE)
    if ("Per_day" %in% names(e)) {
      out$`Per day (x 24)` <- sprintf("%.3g", e$Per_day)
    }
    out$p <- format_p(e$p)
    out
  }, striped = TRUE, spacing = "s")

  output$partition_table <- shiny::renderTable({
    p <- app_partitions(shown())
    out <- data.frame(
      Step = p$Analysis, Variable = p$Label,
      R2_share = sprintf("%.4f", p$Shapley_R2),
      `% of gain` = ifelse(is.finite(p$Percent),
                           sprintf("%.1f", p$Percent), "-"),
      `% of remaining variance` = sprintf("%.2f", p$Remaining_pct),
      check.names = FALSE, stringsAsFactors = FALSE)
    names(out)[names(out) == "R2_share"] <- "R\u00b2 share"
    if ("Percent_lower" %in% names(p)) {
      out$`95% CI (% of gain)` <- sprintf("%.0f to %.0f",
                                           p$Percent_lower, p$Percent_upper)
    }
    out
  }, striped = TRUE, spacing = "s")

  for (nm in c("driver", "mechanism", "general")) {
    local({
      this <- nm
      output[[paste0("plot_", this)]] <- shiny::renderPlot({
        app_plot_partition(shown(), this)
      }, res = 96)
    })
  }

  output$summary_table <- shiny::renderTable({
    tab <- app_summary_table(shown())
    tab$Seconds <- round(tab$Seconds, 1)
    tab
  }, digits = 4, striped = TRUE, spacing = "s")

  output$dl_partitions <- shiny::downloadHandler(
    filename = function() "metaboTypeR_attribution.csv",
    content = function(file) {
      utils::write.csv(app_driver_export(result(), app_partitions), file,
                       row.names = FALSE)
    }
  )

  output$dl_summary <- shiny::downloadHandler(
    filename = function() "metaboTypeR_model_summary.csv",
    content = function(file) {
      utils::write.csv(app_driver_export(result(), app_summary_table),
                       file, row.names = FALSE)
    }
  )

  output$dl_effects <- shiny::downloadHandler(
    filename = function() "metaboTypeR_driver_effects.csv",
    content = function(file) {
      utils::write.csv(app_driver_export(result(), function(r) r$effects),
                       file, row.names = FALSE)
    }
  )

  output$dl_analysis <- shiny::downloadHandler(
    filename = function() "metaboTypeR_analysis.rds",
    content = function(file) {
      r <- result()
      saveRDS(if (inherits(r, "metabo_app_split")) {
        lapply(r$results, `[[`, "analysis")
      } else r$analysis, file)
    }
  )
}

