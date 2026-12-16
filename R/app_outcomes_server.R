# ============================================================
# app_outcomes_server.R
# metaboTypeR
#
# Server logic for the "Outcomes" tab. `current_data` is the
# reactive dataset chosen on the Data tab.
# ============================================================

app_outcomes_server <- function(input, output, session, current_data) {

  # ----------------------------------------------------------
  # Phase and daily tables
  # ----------------------------------------------------------

  phase_result <- shiny::reactive({
    d <- current_data()
    subject <- input$subject_var
    shiny::req(subject, subject %in% names(d))
    tryCatch(
      list(table = mt_phase_table(
        d, subject_var = subject,
        lights_on = input$lights_on %||% 7,
        lights_off = input$lights_off %||% 19
      ), error = NULL),
      error = function(e) list(table = NULL, error = conditionMessage(e))
    )
  })

  phase_table <- shiny::reactive({
    r <- phase_result()
    shiny::req(r$table)
    r$table
  })

  daily_table <- shiny::reactive({
    mt_daily_table(phase_table())
  })

  active_table <- shiny::reactive({
    if (identical(input$oc_level, "day")) daily_table() else phase_table()
  })

  catalog <- shiny::reactive(attr(phase_table(), "catalog"))

  output$oc_status <- shiny::renderUI({
    r <- phase_result()
    if (!is.null(r$error)) {
      return(shiny::div(
        class = "alert alert-warning mt-2",
        shiny::strong("Outcomes are not available: "), r$error,
        " Import data on the Import & align tab (with the circadian",
        " file for energy components and feeding bouts) or upload",
        " processed data on the Data tab."
      ))
    }
    notes <- attr(r$table, "notes")
    cat_ <- attr(r$table, "catalog")
    no_circ <- !any(cat_$source == "circadian")
    shiny::tagList(
      if (no_circ) {
        shiny::div(
          class = "alert alert-info small",
          "Only hourly outcomes are available. Add the circadian",
          "summary file on the Import & align tab for TEE, REE,",
          "basal and active EE, feeding and drinking bouts, and",
          "sleep."
        )
      },
      if (length(notes)) {
        shiny::div(
          class = "alert alert-warning small",
          shiny::strong("Data checks: "),
          shiny::tags$ul(class = "mb-0", lapply(notes, shiny::tags$li))
        )
      }
    )
  })

  # ----------------------------------------------------------
  # Choices
  # ----------------------------------------------------------

  shiny::observeEvent(catalog(), {
    domains <- unique(catalog()$domain)
    shiny::updateSelectInput(
      session, "oc_domain", choices = domains,
      selected = if (isTRUE(input$oc_domain %in% domains)) {
        input$oc_domain
      } else domains[1]
    )

    vars <- attr(phase_table(), "animal_vars")
    default <- intersect(c("injury", "housing_temp", "treatment",
                           "genotype", "diet"), vars)
    if (!length(default)) {
      default <- setdiff(vars, c("group", "sex", "Sex"))[1]
    }
    shiny::updateSelectizeInput(session, "oc_factors", choices = vars,
                                selected = default)

    days <- range(phase_table()$exp.phase_day[phase_table()$Full])
    shiny::updateSliderInput(session, "oc_days", min = days[1],
                             max = days[2], value = days)
    update_window_sliders(session, input, "oc_w", days)
  })

  shiny::observeEvent(list(input$oc_domain, catalog()), {
    cat_ <- catalog()
    shiny::req(input$oc_domain)
    rows <- cat_[cat_$domain == input$oc_domain, , drop = FALSE]
    choices <- stats::setNames(
      rows$key,
      ifelse(nzchar(rows$unit), paste0(rows$label, " (", rows$unit, ")"),
             rows$label)
    )
    shiny::updateSelectInput(session, "oc_outcome", choices = choices,
                             selected = rows$key[1])
  })

  shiny::observeEvent(list(input$oc_outcome, active_table()), {
    row <- catalog()[catalog()$key == input$oc_outcome, , drop = FALSE]
    if (nrow(row)) {
      tab <- active_table()
      shiny::updateSelectInput(
        session, "oc_cov", choices = covariate_choices(tab),
        selected = default_covariate(tab, row$body_mass))
    }
  })

  outcome_info <- shiny::reactive({
    shiny::req(input$oc_outcome)
    row <- catalog()[catalog()$key == input$oc_outcome, , drop = FALSE]
    shiny::req(nrow(row) == 1L)
    unit <- row$unit
    if (identical(input$oc_level, "day") && row$daily == "sum" &&
        nzchar(unit)) {
      unit <- paste0(unit, "/day")
    } else if (identical(input$oc_level, "phase") &&
               row$daily == "sum" && nzchar(unit)) {
      unit <- paste0(unit, " per phase")
    }
    list(row = row,
         label = if (nzchar(unit)) paste0(row$label, " (", unit, ")")
                 else row$label)
  })

  output$oc_description <- shiny::renderUI({
    info <- outcome_info()
    shiny::div(
      class = "small text-muted mb-3",
      info$row$description,
      shiny::br(),
      shiny::span(
        if (info$row$source == "circadian") "Source: macro circadian file" else
          "Source: hourly data",
        " \u00b7 column ", shiny::code(info$row$column)
      )
    )
  })

  # ----------------------------------------------------------
  # Descriptive plots
  # ----------------------------------------------------------

  oc_time_plot <- shiny::reactive({
    shiny::req(input$oc_outcome %in% names(active_table()),
               length(input$oc_factors) > 0)
    app_plot_outcome_time(active_table(), input$oc_outcome,
                          input$oc_factors, outcome_info()$label,
                          input$oc_days,
                          show_animals = isTRUE(input$oc_show_animals))
  })
  register_hover_plot(input, output, "oc_time_plot", oc_time_plot)

  oc_animal_plot <- shiny::reactive({
    shiny::req(input$oc_outcome %in% names(active_table()),
               length(input$oc_factors) > 0)
    app_plot_outcome_animals(active_table(), input$oc_outcome,
                             input$oc_factors, outcome_info()$label,
                             input$oc_days)
  })
  register_hover_plot(input, output, "oc_animal_plot", oc_animal_plot)

  # ----------------------------------------------------------
  # Group comparison
  # ----------------------------------------------------------

  comparison <- shiny::reactiveVal(NULL)
  comparison_error <- shiny::reactiveVal(NULL)

  # A new outcome or setting clears the previous result.
  shiny::observeEvent(
    list(input$oc_outcome, input$oc_level, input$oc_factors,
         input$oc_days, input$oc_cov, input$oc_day_model,
         input$oc_run_effect,
         phase_table()),
    {
      comparison(NULL)
      comparison_error(NULL)
      windows_result(NULL)
      windows_error(NULL)
    },
    ignoreInit = TRUE
  )

  windows_result <- shiny::reactiveVal(NULL)
  windows_error <- shiny::reactiveVal(NULL)

  shiny::observeEvent(input$oc_run, {
    windows_result(NULL)
    windows_error(NULL)
    if (!isTRUE(input$oc_windows_on)) return()
    out <- shiny::withProgress(message = "Comparing windows", value = 0.5, {
      tryCatch(
        mt_compare_windows(
          active_table(), input$oc_outcome, factors = input$oc_factors,
          windows = read_windows(input, "oc_w"),
          covariates = parse_covariates(input$oc_cov),
          run_effect = !isFALSE(input$oc_run_effect)
        ),
        error = function(e) {
          windows_error(conditionMessage(e))
          NULL
        }
      )
    })
    windows_result(out)
  }, priority = -1)

  output$oc_windows_results <- shiny::renderUI({
    if (!is.null(windows_error())) {
      return(shiny::div(class = "alert alert-danger",
                        shiny::strong("Window comparison failed: "),
                        windows_error()))
    }
    r <- windows_result()
    if (is.null(r)) return(NULL)
    a <- r$anova
    tests <- a[grepl("Window", a$Effect) & a$Effect != "Window", ]
    bslib::card(
      bslib::card_header("Early vs late"),
      shiny::p(class = "small mb-1", paste0(
        "Group differences in each window, from one mixed model with ",
        "window as a within-animal factor. ",
        paste(sprintf("%s: p = %s", gsub(":", " x ", tests$Effect),
                      format_p(tests$`Pr(>F)`)), collapse = "; "),
        " (does the effect differ between windows?).")),
      shiny::plotOutput("oc_windows_plot", height = "300px"),
      shiny::div(style = "overflow-x: auto;",
                 shiny::tableOutput("oc_windows_table"))
    )
  })

  output$oc_windows_plot <- shiny::renderPlot({
    r <- windows_result()
    shiny::req(r)
    app_plot_window_effects(r, outcome_info()$label)
  }, res = 96)

  output$oc_windows_table <- shiny::renderTable({
    r <- windows_result()
    shiny::req(r)
    e <- r$effects
    data.frame(Factor = e$Factor, Window = paste0(e$Window, " (days ",
                                                  e$Days, ")"),
               Comparison = e$Comparison,
               Difference = sprintf("%+.3g", e$Estimate),
               `95% CI` = sprintf("%.3g to %.3g", e$lower.CL, e$upper.CL),
               p = format_p(e$p), check.names = FALSE)
  }, striped = TRUE, spacing = "s")

  shiny::observeEvent(input$oc_run, {

    comparison_error(NULL)

    out <- shiny::withProgress(message = "Fitting mixed model", value = 0.5, {
      tryCatch(
        mt_compare_outcome(
          active_table(),
          outcome = input$oc_outcome,
          factors = input$oc_factors,
          covariates = parse_covariates(input$oc_cov),
          day = input$oc_day_model %||% "linear",
          day_range = input$oc_days,
          run_effect = !isFALSE(input$oc_run_effect)
        ),
        error = function(e) {
          comparison_error(conditionMessage(e))
          NULL
        }
      )
    })

    comparison(out)
  })

  output$oc_results <- shiny::renderUI({
    comparison_results_ui(comparison(), comparison_error(), "oc",
                          input$subject_var,
                          adjust = nzchar(input$oc_cov %||% ""))
  })

  register_comparison_outputs(output, "oc", comparison,
                              function() outcome_info()$label)

  # ----------------------------------------------------------
  # Downloads
  # ----------------------------------------------------------

  output$oc_dl_phase <- shiny::downloadHandler(
    filename = function() "metaboTypeR_phase_outcomes.csv",
    content = function(file) {
      utils::write.csv(as.data.frame(phase_table()), file,
                       row.names = FALSE)
    }
  )

  output$oc_dl_day <- shiny::downloadHandler(
    filename = function() "metaboTypeR_daily_outcomes.csv",
    content = function(file) {
      utils::write.csv(as.data.frame(daily_table()), file,
                       row.names = FALSE)
    }
  )

  output$oc_dl_results <- shiny::downloadHandler(
    filename = function() {
      paste0("metaboTypeR_", input$oc_outcome, "_comparison.csv")
    },
    content = function(file) {
      r <- comparison()
      shiny::req(r)
      utils::write.csv(app_comparison_export(r), file, row.names = FALSE)
    }
  )

  list(phase_table = phase_table, comparison = comparison)
}


format_p <- function(p) {
  ifelse(is.na(p), "",
         ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
}


# One long table holding the ANOVA, means and contrasts.

app_comparison_export <- function(r) {

  bm <- r$body_mass

  info <- data.frame(
    Section = "Model",
    Term = c("Outcome", "Formula", "Animals", "Observations",
             "Body mass column", "Mean body mass (g)",
             "Body mass slope"),
    Value = c(r$outcome, r$formula, r$n_subjects, r$n_obs,
              bm$column %||% "none",
              if (is.na(bm$mean)) "" else signif(bm$mean, 4),
              if (is.na(bm$slope)) "" else signif(bm$slope, 4)),
    stringsAsFactors = FALSE
  )

  a <- r$anova
  anova_rows <- data.frame(
    Section = "ANOVA",
    Term = a$Effect,
    Value = sprintf("F(%d, %.1f) = %.3f, p = %.4g", as.integer(a$NumDF),
                    a$DenDF, a$`F value`, a$`Pr(>F)`),
    stringsAsFactors = FALSE
  )

  e <- r$emmeans
  group_cols <- intersect(c(r$factors, "Phase"), names(e))
  emm_rows <- data.frame(
    Section = "Estimated mean",
    Term = do.call(paste, c(lapply(group_cols, function(g) e[[g]]),
                            sep = " / ")),
    Value = sprintf("%.4g (95%% CI %.4g to %.4g)", e$Mean, e$lower.CL,
                    e$upper.CL),
    stringsAsFactors = FALSE
  )

  ct <- r$contrasts
  con_rows <- data.frame(
    Section = "Pairwise difference",
    Term = paste0(ct$contrast,
                  if ("Phase" %in% names(ct)) paste0(" [", ct$Phase, "]")
                  else ""),
    Value = sprintf("%.4g (95%% CI %.4g to %.4g), p = %.4g", ct$estimate,
                    ct$lower.CL, ct$upper.CL, ct$p.value),
    stringsAsFactors = FALSE
  )

  rbind(info, anova_rows, emm_rows, con_rows)
}


readable_formula <- function(r, subject_var = "animal") {
  f <- gsub("\\s+", " ", r$formula)
  f <- sub("^\\.y", r$outcome, f)
  cov <- r$covariates
  if (!is.null(cov) && nrow(cov)) {
    for (i in seq_len(nrow(cov))) {
      f <- replace_internal(f, cov$Term[i], cov$Column[i])
    }
  }
  f <- replace_internal(f, ".mass", "body_mass")
  f <- replace_internal(f, ".day", "day")
  f <- replace_internal(f, ".run", "run")
  replace_internal(f, ".subject", subject_var %||% "animal")
}
