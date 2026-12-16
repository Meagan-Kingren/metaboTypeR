# ============================================================
# app_trajectory_server.R
# metaboTypeR
#
# Server logic for the "Trajectories" tab. `phase_table` comes
# from the Outcomes tab.
# ============================================================

app_trajectory_server <- function(input, output, session, current_data,
                                  phase_table) {

  lights <- shiny::reactive({
    c(on = input$lights_on %||% 7, off = input$lights_off %||% 19)
  })

  daily_table <- shiny::reactive(mt_daily_table(phase_table()))
  catalog <- shiny::reactive(attr(phase_table(), "catalog"))

  # ----------------------------------------------------------
  # Choices
  # ----------------------------------------------------------

  shiny::observeEvent(catalog(), {
    domains <- unique(catalog()$domain)
    shiny::updateSelectInput(
      session, "tr_domain", choices = domains,
      selected = if (isTRUE(input$tr_domain %in% domains)) {
        input$tr_domain
      } else if ("Body mass" %in% domains) "Body mass" else domains[1]
    )
  })

  shiny::observeEvent(list(input$tr_domain, catalog()), {
    shiny::req(input$tr_domain)
    rows <- catalog()[catalog()$domain == input$tr_domain, , drop = FALSE]
    shiny::updateSelectInput(
      session, "tr_outcome",
      choices = stats::setNames(
        rows$key,
        ifelse(nzchar(rows$unit), paste0(rows$label, " (", rows$unit, ")"),
               rows$label)),
      selected = if (isTRUE(input$tr_outcome %in% rows$key)) {
        input$tr_outcome
      } else rows$key[1]
    )
  })

  shiny::observeEvent(list(input$tr_outcome, input$tr_source,
                           source_table()), {
    row <- catalog()[catalog()$key == input$tr_outcome, , drop = FALSE]
    tab <- source_table()
    adjust <- identical(input$tr_source, "outcome") && nrow(row) == 1L &&
      isTRUE(row$body_mass)
    shiny::updateSelectInput(session, "tr_cov",
                             choices = covariate_choices(tab),
                             selected = default_covariate(tab, adjust))
  })

  shiny::observeEvent(current_data(), {
    d <- current_data()
    v <- mt_rhythm_variables()
    ok <- vapply(v$columns, function(spec) {
      any(strsplit(spec, "|", fixed = TRUE)[[1]] %in% names(d))
    }, logical(1))
    v <- v[ok, , drop = FALSE]
    shiny::updateSelectInput(
      session, "tr_rh_variable",
      choices = stats::setNames(v$key, v$label),
      selected = if (isTRUE(input$tr_rh_variable %in% v$key)) {
        input$tr_rh_variable
      } else v$key[1]
    )
    m <- mt_rhythm_metrics()
    m <- m[m$level == "day", , drop = FALSE]
    shiny::updateSelectInput(
      session, "tr_rh_metric", choices = stats::setNames(m$key, m$label),
      selected = if (isTRUE(input$tr_rh_metric %in% m$key)) {
        input$tr_rh_metric
      } else "Amplitude"
    )
  })

  # ----------------------------------------------------------
  # Table being followed
  # ----------------------------------------------------------

  rhythm_result <- shiny::reactive({
    shiny::req(input$tr_rh_variable, input$subject_var)
    l <- lights()
    tryCatch(
      list(table = mt_rhythm_table(
        current_data(), input$tr_rh_variable,
        subject_var = input$subject_var,
        lights_on = l[["on"]], lights_off = l[["off"]]
      ), error = NULL),
      error = function(e) list(table = NULL, error = conditionMessage(e))
    )
  })

  source_table <- shiny::reactive({
    if (identical(input$tr_source, "rhythm")) {
      r <- rhythm_result()
      shiny::validate(shiny::need(is.null(r$error), r$error))
      r$table
    } else if (identical(input$tr_level, "day")) {
      daily_table()
    } else {
      phase_table()
    }
  })

  outcome_key <- shiny::reactive({
    if (identical(input$tr_source, "rhythm")) input$tr_rh_metric else
      input$tr_outcome
  })

  outcome_label <- shiny::reactive({
    if (identical(input$tr_source, "rhythm")) {
      m <- mt_rhythm_metrics()
      v <- mt_rhythm_variables()
      row <- m[m$key == input$tr_rh_metric, , drop = FALSE]
      vrow <- v[v$key == input$tr_rh_variable, , drop = FALSE]
      shiny::req(nrow(row) == 1L, nrow(vrow) == 1L)
      unit <- if (row$unit == "variable") vrow$unit else row$unit
      lab <- paste0(vrow$label, ": ", row$label)
    } else {
      row <- catalog()[catalog()$key == input$tr_outcome, , drop = FALSE]
      shiny::req(nrow(row) == 1L)
      unit <- row$unit
      if (row$daily == "sum" && nzchar(unit)) {
        unit <- paste0(unit, if (identical(input$tr_level, "day")) "/day"
                       else " per phase")
      }
      lab <- row$label
    }
    if (!identical(input$tr_scale, "raw")) {
      lab <- paste0(if (input$tr_scale == "percent") "% change in " else
        "Change in ", lab, " from day ", input$tr_ref_day)
      if (input$tr_scale == "percent") unit <- ""
    }
    if (nzchar(unit)) paste0(lab, " (", unit, ")") else lab
  })

  shiny::observeEvent(source_table(), {
    tab <- source_table()
    vars <- attr(tab, "animal_vars")
    default <- if (length(input$tr_factors) &&
                   isTRUE(all(input$tr_factors %in% vars))) {
      input$tr_factors
    } else {
      d <- intersect(c("injury", "housing_temp", "treatment", "genotype",
                       "diet"), vars)
      if (length(d)) d else setdiff(vars, c("group", "sex", "Sex"))[1]
    }
    shiny::updateSelectizeInput(session, "tr_factors", choices = vars,
                                selected = default)
    days <- range(tab$exp.phase_day)
    keep <- if (length(input$tr_days) == 2 && input$tr_days[2] > 3 &&
                all(input$tr_days >= days[1] & input$tr_days <= days[2])) {
      input$tr_days
    } else days
    shiny::updateSliderInput(session, "tr_days", min = days[1],
                             max = days[2], value = keep)
    shiny::updateNumericInput(session, "tr_ref_day",
                              value = input$tr_ref_day %||% days[1],
                              min = days[1], max = days[2])
  })

  output$tr_status <- shiny::renderUI({
    if (identical(input$tr_source, "rhythm")) {
      r <- rhythm_result()
      if (!is.null(r$error)) {
        return(shiny::div(class = "alert alert-warning",
                          shiny::strong("Rhythm metrics are not available: "),
                          r$error))
      }
    }
    NULL
  })

  # ----------------------------------------------------------
  # Fit
  # ----------------------------------------------------------

  trajectory <- shiny::reactiveVal(NULL)
  trajectory_error <- shiny::reactiveVal(NULL)

  shiny::observeEvent(
    list(input$tr_source, input$tr_outcome, input$tr_level,
         input$tr_rh_variable, input$tr_rh_metric, input$tr_factors,
         input$tr_days, input$tr_scale, input$tr_ref_day, input$tr_cov,
         input$tr_run_effect,
         input$tr_time, input$tr_df, input$tr_slope, input$tr_contrasts,
         current_data()),
    {
      trajectory(NULL)
      trajectory_error(NULL)
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(input$tr_run, {
    trajectory_error(NULL)
    tab <- source_table()
    out <- shiny::withProgress(message = "Fitting trajectories",
                               value = 0.5, {
      tryCatch(
        mt_compare_trajectory(
          tab,
          outcome = outcome_key(),
          factors = input$tr_factors,
          time = input$tr_time %||% "spline",
          df = input$tr_df %||% 3,
          phase = if (identical(input$tr_source, "outcome") &&
                      !identical(input$tr_level, "day")) {
            input$tr_level
          } else NULL,
          covariates = parse_covariates(input$tr_cov),
          run_effect = !isFALSE(input$tr_run_effect),
          reference_day = if (identical(input$tr_scale, "raw")) NULL else
            input$tr_ref_day,
          scale = if (identical(input$tr_scale, "percent")) "percent" else
            "change",
          day_range = input$tr_days,
          random_slope = isTRUE(input$tr_slope),
          contrasts = input$tr_contrasts %||% "first"
        ),
        error = function(e) {
          trajectory_error(conditionMessage(e))
          NULL
        }
      )
    })
    trajectory(out)
  })

  # ----------------------------------------------------------
  # Display
  # ----------------------------------------------------------

  output$tr_plot <- shiny::renderPlot({
    shiny::req(length(input$tr_factors) > 0)
    r <- trajectory()
    if (!is.null(r)) {
      return(app_plot_trajectory(r, outcome_label()))
    }
    tab <- source_table()
    if (!identical(input$tr_source, "rhythm") &&
        !identical(input$tr_level, "day")) {
      tab <- tab[tab$Phase == input$tr_level, , drop = FALSE]
    }
    shiny::req(outcome_key() %in% names(tab))
    app_plot_outcome_time(tab, outcome_key(), input$tr_factors,
                          outcome_label(), input$tr_days)
  }, res = 96)

  output$tr_plot_note <- shiny::renderUI({
    shiny::p(
      class = "small text-muted mb-0",
      if (is.null(trajectory())) {
        "Group means \u00b1 SE. Press Fit trajectories for model estimates."
      } else {
        "Lines and bands: model estimates with 95% CI. Points: observed group means \u00b1 SE."
      }
    )
  })

  output$tr_results <- shiny::renderUI({

    if (!is.null(trajectory_error())) {
      return(shiny::div(class = "alert alert-danger",
                        shiny::strong("The model could not be fitted: "),
                        trajectory_error()))
    }

    r <- trajectory()
    if (is.null(r)) return(NULL)

    div_days <- trajectory_divergent_days(r)

    shiny::tagList(
      if (length(r$notes)) {
        shiny::div(class = "alert alert-info small",
                   shiny::tags$ul(class = "mb-0",
                                  lapply(r$notes, shiny::tags$li)))
      },
      bslib::card(
        bslib::card_header("Do the groups change differently over time?"),
        shiny::p(
          class = "small mb-2",
          format(r$n_obs, big.mark = ","), " observations from ",
          r$n_subjects, " animals; ",
          if (r$random_slope) "random intercept and day slope per animal" else
            "random intercept per animal",
          if (isTRUE(r$run_effect)) ", random intercept per run. " else ". ",
          covariate_sentence(r$covariates),
          if (isTRUE(r$singular)) {
            shiny::span(class = "text-danger",
                        "The fit is singular: treat with caution.")
          }
        ),
        if (!is.null(r$slope_check)) slope_check_line(r$slope_check),
        shiny::p(class = "small text-muted mb-2", "Model: ",
                 shiny::code(readable_trajectory_formula(r, input$subject_var))),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::div(
            shiny::h6("ANOVA (type III, Satterthwaite)"),
            shiny::tableOutput("tr_anova"),
            shiny::helpText("Rows with ':Day' test whether trajectories",
                            "differ in shape between groups.")
          ),
          shiny::div(
            shiny::h6("Days with a group difference (p < 0.05)"),
            if (nrow(div_days)) {
              shiny::tableOutput("tr_div_days")
            } else {
              shiny::p(class = "small text-muted",
                       "No day with a significant pairwise difference.")
            }
          )
        )
      ),
      bslib::card(
        bslib::card_header(if (identical(r$contrast_type, "first") &&
                               length(r$factors) > 1) {
          paste0("Difference in ", r$factors[1], " on each day, within ",
                 paste(r$factors[-1], collapse = " and "))
        } else "Group differences on each day (Tukey adjusted within day)"),
        shiny::div(style = "overflow-x: auto; max-height: 380px;",
                   shiny::tableOutput("tr_contrasts"))
      )
    )
  })

  output$tr_anova <- shiny::renderTable({
    shiny::req(trajectory())
    a <- trajectory()$anova
    data.frame(Effect = a$Effect, `F` = sprintf("%.2f", a$`F value`),
               df = sprintf("%d, %.0f", as.integer(a$NumDF), a$DenDF),
               p = format_p(a$`Pr(>F)`), check.names = FALSE)
  }, striped = TRUE, spacing = "s")

  output$tr_div_days <- shiny::renderTable({
    shiny::req(trajectory())
    dv <- trajectory_divergent_days(trajectory())
    names(dv) <- c("Comparison", "Days")
    dv
  }, striped = TRUE, spacing = "s")

  output$tr_contrasts <- shiny::renderTable({
    shiny::req(trajectory())
    ct <- trajectory()$contrasts
    data.frame(Day = as.integer(ct$Day), Comparison = ct$contrast,
               Difference = signif(ct$estimate, 3),
               `95% CI` = sprintf("%.3g to %.3g", ct$lower.CL, ct$upper.CL),
               p = format_p(ct$p.value), check.names = FALSE)
  }, striped = TRUE, spacing = "s")

  output$tr_dl_data <- shiny::downloadHandler(
    filename = function() paste0("metaboTypeR_trajectory_", outcome_key(),
                                 "_data.csv"),
    content = function(file) {
      r <- trajectory()
      shiny::req(r)
      d <- r$data
      d <- d[, !grepl("^\\.", names(d)), drop = FALSE]
      utils::write.csv(d, file, row.names = FALSE)
    }
  )

  output$tr_dl_results <- shiny::downloadHandler(
    filename = function() paste0("metaboTypeR_trajectory_", outcome_key(),
                                 "_results.csv"),
    content = function(file) {
      r <- trajectory()
      shiny::req(r)
      utils::write.csv(trajectory_export(r), file, row.names = FALSE)
    }
  )

  trajectory
}


readable_trajectory_formula <- function(r, subject_var = "animal") {
  f <- gsub("\\s+", " ", r$formula)
  f <- sub("^\\.y", r$outcome, f)
  cov <- r$covariates
  if (!is.null(cov) && nrow(cov)) {
    for (i in seq_len(nrow(cov))) {
      f <- replace_internal(f, cov$Term[i], cov$Column[i])
    }
  }
  f <- gsub("splines::ns\\(\\.t, df = ([0-9]+)\\)", "spline(day, df = \\1)", f)
  f <- gsub("factor\\(\\.t\\)", "factor(day)", f)
  f <- replace_internal(f, ".tc", "day")
  f <- replace_internal(f, ".t", "day")
  f <- replace_internal(f, ".mass", "body_mass")
  f <- replace_internal(f, ".run", "run")
  replace_internal(f, ".subject", subject_var %||% "animal")
}


trajectory_export <- function(r) {

  a <- r$anova
  e <- r$emmeans
  ct <- r$contrasts
  groups <- intersect(r$factors, names(e))

  rbind(
    data.frame(Section = "Model", Day = NA, Term = c("Outcome", "Formula",
               "Scale", "Animals", "Observations"),
               Value = c(r$outcome, r$formula, r$scale, r$n_subjects,
                         r$n_obs), stringsAsFactors = FALSE),
    data.frame(Section = "ANOVA", Day = NA, Term = a$Effect,
               Value = sprintf("F(%d, %.1f) = %.3f, p = %.4g",
                               as.integer(a$NumDF), a$DenDF, a$`F value`,
                               a$`Pr(>F)`), stringsAsFactors = FALSE),
    data.frame(Section = "Estimated mean", Day = e$Day,
               Term = do.call(paste, c(lapply(groups, function(g) e[[g]]),
                                       sep = " / ")),
               Value = sprintf("%.4g (95%% CI %.4g to %.4g)", e$Mean,
                               e$lower.CL, e$upper.CL),
               stringsAsFactors = FALSE),
    data.frame(Section = "Group difference", Day = ct$Day, Term = ct$contrast,
               Value = sprintf("%.4g (95%% CI %.4g to %.4g), p = %.4g",
                               ct$estimate, ct$lower.CL, ct$upper.CL,
                               ct$p.value), stringsAsFactors = FALSE)
  )
}
