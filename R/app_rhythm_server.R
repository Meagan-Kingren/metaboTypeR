# ============================================================
# app_rhythm_server.R
# metaboTypeR
#
# Server logic for the "Rhythms" tab.
# ============================================================

app_rhythm_server <- function(input, output, session, current_data) {

  lights <- shiny::reactive({
    c(on = input$lights_on %||% 7, off = input$lights_off %||% 19)
  })

  available <- shiny::reactive({
    d <- current_data()
    vars <- mt_rhythm_variables()
    ok <- vapply(vars$columns, function(spec) {
      any(strsplit(spec, "|", fixed = TRUE)[[1]] %in% names(d))
    }, logical(1))
    vars[ok, , drop = FALSE]
  })

  shiny::observeEvent(available(), {
    v <- available()
    choices <- stats::setNames(
      v$key, ifelse(nzchar(v$unit), paste0(v$label, " (", v$unit, ")"),
                    v$label))
    shiny::updateSelectInput(
      session, "rh_variable", choices = choices,
      selected = if (isTRUE(input$rh_variable %in% v$key)) {
        input$rh_variable
      } else v$key[1]
    )
    m <- mt_rhythm_metrics()
    shiny::updateSelectInput(
      session, "rh_metric",
      choices = stats::setNames(m$key, m$label),
      selected = if (isTRUE(input$rh_metric %in% m$key)) {
        input$rh_metric
      } else "Amplitude"
    )
  })

  # ----------------------------------------------------------
  # Tables
  # ----------------------------------------------------------

  daily_result <- shiny::reactive({
    shiny::req(input$rh_variable, input$subject_var)
    l <- lights()
    tryCatch(
      list(table = mt_rhythm_table(
        current_data(), input$rh_variable,
        subject_var = input$subject_var,
        lights_on = l[["on"]], lights_off = l[["off"]],
        min_hours = input$rh_min_hours %||% 20
      ), error = NULL),
      error = function(e) list(table = NULL, error = conditionMessage(e))
    )
  })

  daily_table <- shiny::reactive({
    r <- daily_result()
    shiny::req(r$table)
    r$table
  })

  stability_result <- shiny::reactive({
    shiny::req(daily_table())
    l <- lights()
    tryCatch(
      list(table = mt_rhythm_stability(
        current_data(), input$rh_variable,
        subject_var = input$subject_var,
        lights_on = l[["on"]], lights_off = l[["off"]],
        day_range = input$rh_days,
        min_hours = input$rh_min_hours %||% 20
      ), error = NULL),
      error = function(e) list(table = NULL, error = conditionMessage(e))
    )
  })

  metric_info <- shiny::reactive({
    m <- mt_rhythm_metrics()
    shiny::req(input$rh_metric %in% m$key)
    row <- m[m$key == input$rh_metric, , drop = FALSE]
    v <- available()[available()$key == input$rh_variable, , drop = FALSE]
    unit <- if (row$unit == "variable") v$unit else row$unit
    list(row = row,
         stability = row$level == "animal",
         label = if (nzchar(unit)) paste0(row$label, " (", unit, ")")
                 else row$label)
  })

  metric_table <- shiny::reactive({
    if (metric_info()$stability) {
      r <- stability_result()
      shiny::validate(shiny::need(is.null(r$error), r$error))
      r$table
    } else {
      daily_table()
    }
  })

  shiny::observeEvent(daily_table(), {
    vars <- attr(daily_table(), "animal_vars")
    default <- if (isTRUE(all(input$rh_factors %in% vars)) &&
                   length(input$rh_factors)) {
      input$rh_factors
    } else {
      d <- intersect(c("injury", "housing_temp", "treatment", "genotype",
                       "diet"), vars)
      if (length(d)) d else setdiff(vars, c("group", "sex", "Sex"))[1]
    }
    shiny::updateSelectizeInput(session, "rh_factors", choices = vars,
                                selected = default)
    days <- range(daily_table()$exp.phase_day)
    keep <- if (length(input$rh_days) == 2 &&
                all(input$rh_days >= days[1] & input$rh_days <= days[2]) &&
                !identical(as.numeric(input$rh_days), c(1, 2))) {
      input$rh_days
    } else days
    shiny::updateSliderInput(session, "rh_days", min = days[1],
                             max = days[2], value = keep)
  })

  output$rh_status <- shiny::renderUI({
    if (!nrow(available())) {
      return(shiny::div(
        class = "alert alert-warning mt-2",
        "No hourly variables for rhythm analysis were found. Import",
        " data on the Import & align tab."
      ))
    }
    r <- daily_result()
    if (!is.null(r$error)) {
      return(shiny::div(class = "alert alert-warning mt-2",
                        shiny::strong("Rhythms are not available: "),
                        r$error))
    }
    NULL
  })

  output$rh_description <- shiny::renderUI({
    info <- metric_info()
    shiny::div(
      class = "small text-muted mb-3",
      info$row$description,
      if (info$stability) {
        shiny::tagList(shiny::br(),
                       "One value per animal over the selected days.")
      } else {
        shiny::tagList(shiny::br(),
                       "One value per animal per day (lights-on to",
                       "lights-on).")
      }
    )
  })

  output$rh_metric_title <- shiny::renderText({
    if (metric_info()$stability) "Per animal" else "Over days"
  })

  # ----------------------------------------------------------
  # Plots
  # ----------------------------------------------------------

  rh_profile_plot <- shiny::reactive({
    shiny::req(length(input$rh_factors) > 0, daily_table())
    l <- lights()
    prof <- mt_daily_profile(
      current_data(), input$rh_variable,
      subject_var = input$subject_var,
      lights_on = l[["on"]], lights_off = l[["off"]],
      day_range = input$rh_days
    )
    v <- available()[available()$key == input$rh_variable, , drop = FALSE]
    app_plot_daily_profile(
      prof, input$rh_factors, input$subject_var,
      if (nzchar(v$unit)) paste0(v$label, " (", v$unit, ")") else v$label,
      dark_start = (l[["off"]] - l[["on"]]) %% 24,
      show_animals = isTRUE(input$rh_show_animals)
    )
  })
  register_hover_plot(input, output, "rh_profile_plot", rh_profile_plot)

  rh_metric_plot <- shiny::reactive({
    shiny::req(length(input$rh_factors) > 0)
    tab <- metric_table()
    shiny::req(input$rh_metric %in% names(tab))
    if (metric_info()$stability) {
      app_plot_outcome_animals(tab, input$rh_metric, input$rh_factors,
                               metric_info()$label)
    } else {
      app_plot_outcome_time(tab, input$rh_metric, input$rh_factors,
                            metric_info()$label, input$rh_days,
                            show_animals = isTRUE(input$rh_show_animals))
    }
  })
  register_hover_plot(input, output, "rh_metric_plot", rh_metric_plot)

  # ----------------------------------------------------------
  # Comparison
  # ----------------------------------------------------------

  comparison <- shiny::reactiveVal(NULL)
  comparison_error <- shiny::reactiveVal(NULL)

  shiny::observeEvent(
    list(input$rh_variable, input$rh_metric, input$rh_factors,
         input$rh_days, input$rh_day_model, input$rh_min_hours,
         input$rh_run_effect,
         current_data()),
    {
      comparison(NULL)
      comparison_error(NULL)
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(input$rh_run, {
    comparison_error(NULL)
    out <- shiny::withProgress(message = "Fitting model", value = 0.5, {
      tryCatch(
        mt_compare_outcome(
          metric_table(),
          outcome = input$rh_metric,
          factors = input$rh_factors,
          covariates = character(),
          run_effect = !isFALSE(input$rh_run_effect),
          day = input$rh_day_model %||% "linear",
          day_range = if (metric_info()$stability) NULL else input$rh_days
        ),
        error = function(e) {
          comparison_error(conditionMessage(e))
          NULL
        }
      )
    })
    comparison(out)
  })

  output$rh_results <- shiny::renderUI({
    comparison_results_ui(comparison(), comparison_error(), "rh",
                          input$subject_var)
  })

  register_comparison_outputs(output, "rh", comparison,
                              function() metric_info()$label)

  # ----------------------------------------------------------
  # Downloads
  # ----------------------------------------------------------

  output$rh_dl_daily <- shiny::downloadHandler(
    filename = function() {
      paste0("metaboTypeR_rhythm_", input$rh_variable, "_daily.csv")
    },
    content = function(file) {
      utils::write.csv(as.data.frame(daily_table()), file,
                       row.names = FALSE)
    }
  )

  output$rh_dl_stability <- shiny::downloadHandler(
    filename = function() {
      paste0("metaboTypeR_rhythm_", input$rh_variable, "_stability.csv")
    },
    content = function(file) {
      r <- stability_result()
      shiny::req(r$table)
      utils::write.csv(as.data.frame(r$table), file, row.names = FALSE)
    }
  )

  output$rh_dl_results <- shiny::downloadHandler(
    filename = function() {
      paste0("metaboTypeR_rhythm_", input$rh_variable, "_",
             input$rh_metric, "_comparison.csv")
    },
    content = function(file) {
      r <- comparison()
      shiny::req(r)
      utils::write.csv(app_comparison_export(r), file, row.names = FALSE)
    }
  )

  list(daily_table = daily_table, comparison = comparison)
}
