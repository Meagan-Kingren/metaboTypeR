# ============================================================
# app_ee_server.R
# metaboTypeR
#
# Server logic for the "EE components" tab.
# ============================================================

app_ee_server <- function(input, output, session, current_data,
                          phase_table) {

  lights <- shiny::reactive({
    c(on = input$lights_on %||% 7, off = input$lights_off %||% 19)
  })

  default_factors <- function(vars, current) {
    if (length(current) && isTRUE(all(current %in% vars))) return(current)
    d <- intersect(c("injury", "housing_temp", "treatment", "genotype",
                     "diet"), vars)
    if (length(d)) d else setdiff(vars, c("group", "sex", "Sex"))[1]
  }

  keep_range <- function(current, days) {
    if (length(current) == 2 &&
        all(current >= days[1] & current <= days[2]) &&
        !identical(as.numeric(current), c(1, 2))) current else days
  }

  # ----------------------------------------------------------
  # Decomposition
  # ----------------------------------------------------------

  activity_cols <- shiny::reactive({
    d <- current_data()
    cand <- c("Pedestrian distance (m/hr)" = "PedMeters_event",
              "All distance, incl. fine (m/hr)" = "AllMeters_event")
    cand[cand %in% names(d)]
  })

  food_col <- shiny::reactive({
    d <- current_data()
    intersect("Food_event", names(d))[1]
  })

  shiny::observeEvent(activity_cols(), {
    a <- activity_cols()
    shiny::updateSelectInput(
      session, "ee_activity", choices = a,
      selected = if (isTRUE(input$ee_activity %in% a)) input$ee_activity
                 else a[1])
  })

  data_days <- shiny::reactive({
    d <- current_data()
    shiny::req(nrow(d) > 0)
    l <- lights()
    d <- tryCatch(add_phase_columns(d, l[["on"]], l[["off"]]),
                  error = function(e) NULL)
    shiny::req(d, any(is.finite(d$exp.phase_day)))
    range(floor(d$exp.phase_day), na.rm = TRUE)
  })

  shiny::observeEvent(data_days(), {
    days <- data_days()
    for (id in c("ee_days", "th_days", "eb_days")) {
      shiny::updateSliderInput(session, id, min = days[1], max = days[2],
                               value = keep_range(input[[id]], days))
    }
  })

  ee_result <- shiny::reactive({
    shiny::req(input$ee_activity, input$subject_var)
    l <- lights()
    use_food <- isTRUE(input$ee_use_food) && !is.na(food_col())
    unit <- input$ee_unit %||% "animal"
    tryCatch(
      list(table = mt_ee_decomposition(
        current_data(),
        activity = input$ee_activity,
        food = if (use_food) food_col() else NULL,
        ee = "kcal_hr_M",
        food_lag = input$ee_food_lag %||% 2,
        unit = unit,
        subject_var = input$subject_var,
        lights_on = l[["on"]], lights_off = l[["off"]],
        day_range = if (unit == "animal") input$ee_days else NULL,
        min_hours = input$ee_min_hours %||% 18
      ), error = NULL),
      error = function(e) list(table = NULL, error = conditionMessage(e))
    )
  })

  ee_table <- shiny::reactive({
    r <- ee_result()
    shiny::req(r$table)
    r$table
  })

  shiny::observeEvent(ee_table(), {
    tab <- ee_table()
    cat <- attr(tab, "catalog")
    shiny::updateSelectInput(
      session, "ee_metric",
      choices = stats::setNames(cat$key, cat$label),
      selected = if (isTRUE(input$ee_metric %in% cat$key)) input$ee_metric
                 else "Resting_EE")
    vars <- attr(tab, "animal_vars")
    shiny::updateSelectizeInput(session, "ee_factors", choices = vars,
                                selected = default_factors(vars,
                                                           input$ee_factors))
  })

  metric_row <- shiny::reactive({
    cat <- attr(ee_table(), "catalog")
    shiny::req(input$ee_metric %in% cat$key)
    cat[cat$key == input$ee_metric, , drop = FALSE]
  })

  metric_label <- function() {
    row <- metric_row()
    if (nzchar(row$unit)) paste0(row$label, " (", row$unit, ")")
    else row$label
  }

  shiny::observeEvent(list(ee_table(), input$ee_metric), {
    shiny::req(input$ee_metric)
    tab <- ee_table()
    row <- metric_row()
    shiny::updateSelectInput(session, "ee_cov",
                             choices = covariate_choices(tab),
                             selected = default_covariate(tab,
                                                          row$body_mass))
  })

  per_day <- shiny::reactive((input$ee_unit %||% "animal") == "day")

  output$ee_status <- shiny::renderUI({
    r <- ee_result()
    if (!is.null(r$error)) {
      return(shiny::div(class = "alert alert-warning mt-2",
                        shiny::strong("EE components are not available: "),
                        r$error))
    }
    if (!isTRUE(input$ee_use_food) || is.na(food_col())) {
      return(shiny::div(class = "alert alert-info small mt-2",
                        "Food intake is not included, so EE after eating",
                        " is counted as resting EE."))
    }
    NULL
  })

  output$ee_description <- shiny::renderUI({
    row <- metric_row()
    shiny::div(class = "small text-muted mb-3", row$description,
               shiny::br(),
               if (per_day()) "One value per animal per day." else
                 "One value per animal over the selected days.")
  })

  output$ee_metric_title <- shiny::renderText({
    if (per_day()) "Over days" else "Per animal"
  })

  output$ee_share_plot <- shiny::renderPlot({
    shiny::req(length(input$ee_factors) > 0)
    tab <- ee_table()
    if (per_day()) {
      tab <- tab[tab$exp.phase_day >= input$ee_days[1] &
                   tab$exp.phase_day <= input$ee_days[2], , drop = FALSE]
    }
    app_plot_ee_shares(tab, input$ee_factors)
  }, res = 96)

  ee_metric_plot <- shiny::reactive({
    shiny::req(length(input$ee_factors) > 0)
    tab <- ee_table()
    shiny::req(input$ee_metric %in% names(tab))
    if (per_day()) {
      app_plot_outcome_time(tab, input$ee_metric, input$ee_factors,
                            metric_label(), input$ee_days,
                            show_animals = isTRUE(input$ee_show_animals))
    } else {
      app_plot_outcome_animals(tab, input$ee_metric, input$ee_factors,
                               metric_label())
    }
  })
  register_hover_plot(input, output, "ee_metric_plot", ee_metric_plot)

  comparison <- shiny::reactiveVal(NULL)
  comparison_error <- shiny::reactiveVal(NULL)

  shiny::observeEvent(
    list(ee_table(), input$ee_metric, input$ee_factors, input$ee_days,
         input$ee_cov, input$ee_day_model, input$ee_run_effect),
    {
      comparison(NULL)
      comparison_error(NULL)
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(input$ee_run, {
    comparison_error(NULL)
    out <- shiny::withProgress(message = "Fitting model", value = 0.5, {
      tryCatch(
        mt_compare_outcome(
          ee_table(),
          outcome = input$ee_metric,
          factors = input$ee_factors,
          covariates = parse_covariates(input$ee_cov),
          run_effect = !isFALSE(input$ee_run_effect),
          day = if (per_day()) input$ee_day_model %||% "linear" else "none",
          day_range = if (per_day()) input$ee_days else NULL
        ),
        error = function(e) {
          comparison_error(conditionMessage(e))
          NULL
        }
      )
    })
    comparison(out)
  })

  output$ee_results <- shiny::renderUI({
    comparison_results_ui(comparison(), comparison_error(), "ee",
                          input$subject_var,
                          adjust = nzchar(input$ee_cov %||% ""))
  })

  register_comparison_outputs(output, "ee", comparison, metric_label)

  output$ee_dl_table <- shiny::downloadHandler(
    filename = function() "metaboTypeR_ee_components.csv",
    content = function(file) {
      utils::write.csv(as.data.frame(ee_table()), file, row.names = FALSE)
    }
  )

  output$ee_dl_results <- shiny::downloadHandler(
    filename = function() {
      paste0("metaboTypeR_ee_", input$ee_metric, "_comparison.csv")
    },
    content = function(file) {
      r <- comparison()
      shiny::req(r)
      utils::write.csv(app_comparison_export(r), file, row.names = FALSE)
    }
  )

  # ----------------------------------------------------------
  # Thermoregulatory cost
  # ----------------------------------------------------------

  th_table <- shiny::reactive({
    pt <- phase_table()
    shiny::req(pt)
    mt_daily_table(pt)
  })

  shiny::observeEvent(th_table(), {
    tab <- th_table()
    cat <- attr(tab, "catalog")
    energy <- cat[cat$domain == "Energy expenditure" &
                    cat$key %in% names(tab), , drop = FALSE]
    shiny::updateSelectInput(
      session, "th_outcome",
      choices = stats::setNames(energy$key, paste0(energy$label, " (",
                                                   energy$unit, ")")),
      selected = if (isTRUE(input$th_outcome %in% energy$key))
        input$th_outcome else energy$key[1])
    vars <- attr(tab, "animal_vars")
    two <- vars[vapply(vars, function(v) {
      length(unique(stats::na.omit(tab[[v]]))) == 2
    }, logical(1))]
    guess <- app_guess_column(two, c("housing_temp", "housing", "temp",
                                     "Temperature"))
    shiny::updateSelectInput(
      session, "th_housing", choices = two,
      selected = if (isTRUE(input$th_housing %in% two)) input$th_housing
                 else guess)
  })

  shiny::observeEvent(list(th_table(), input$th_housing), {
    shiny::req(input$th_housing)
    tab <- th_table()
    lv <- sort(unique(as.character(stats::na.omit(tab[[input$th_housing]]))))
    warm <- if (isTRUE(input$th_warm %in% lv)) input$th_warm else {
      w <- grep("^TN|thermo|30", lv, value = TRUE, ignore.case = TRUE)
      if (length(w)) w[1] else lv[length(lv)]
    }
    shiny::updateSelectInput(session, "th_warm", choices = lv,
                             selected = warm)
    others <- setdiff(attr(tab, "animal_vars"), input$th_housing)
    sel <- intersect(input$th_by, others)
    if (!length(sel)) sel <- intersect(c("injury", "treatment", "genotype"),
                                       others)
    shiny::updateSelectizeInput(session, "th_by", choices = others,
                                selected = sel)
  })

  shiny::observeEvent(list(th_table(), input$th_outcome), {
    shiny::req(input$th_outcome)
    tab <- th_table()
    cat <- attr(tab, "catalog")
    bm <- cat$body_mass[cat$key == input$th_outcome]
    shiny::updateSelectInput(session, "th_cov",
                             choices = covariate_choices(tab),
                             selected = default_covariate(tab, bm))
  })

  thermo <- shiny::reactiveVal(NULL)
  thermo_error <- shiny::reactiveVal(NULL)

  shiny::observeEvent(
    list(th_table(), input$th_outcome, input$th_housing, input$th_warm,
         input$th_by, input$th_days, input$th_cov, input$th_run_effect),
    {
      thermo(NULL)
      thermo_error(NULL)
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(input$th_run, {
    thermo_error(NULL)
    out <- shiny::withProgress(message = "Fitting model", value = 0.5, {
      tryCatch(
        mt_thermoregulatory_cost(
          th_table(), input$th_outcome,
          housing = input$th_housing, warm = input$th_warm,
          by = input$th_by,
          covariates = parse_covariates(input$th_cov),
          run_effect = !isFALSE(input$th_run_effect),
          day_range = input$th_days
        ),
        error = function(e) {
          thermo_error(conditionMessage(e))
          NULL
        }
      )
    })
    thermo(out)
  })

  output$th_results <- shiny::renderUI({
    if (!is.null(thermo_error())) {
      return(shiny::div(class = "alert alert-danger",
                        shiny::strong("The model could not be fitted: "),
                        thermo_error()))
    }
    r <- thermo()
    if (is.null(r)) {
      return(shiny::div(class = "alert alert-light border",
                        "Press ", shiny::strong("Estimate cost"),
                        " to fit the model."))
    }
    shiny::tagList(
      bslib::card(
        bslib::card_header("Cost of the cooler temperature"),
        shiny::plotOutput("th_plot", height = "300px"),
        shiny::div(style = "overflow-x: auto;",
                   shiny::tableOutput("th_table"))
      ),
      comparison_results_body(r$comparison, "th", input$subject_var)
    )
  })

  th_label <- function() {
    tab <- th_table()
    cat <- attr(tab, "catalog")
    row <- cat[cat$key == input$th_outcome, , drop = FALSE]
    paste0(row$label, " (", row$unit, ")")
  }

  output$th_plot <- shiny::renderPlot({
    r <- thermo()
    shiny::req(r)
    app_plot_thermo_cost(r, th_label())
  }, res = 96)

  output$th_table <- shiny::renderTable({
    r <- thermo()
    shiny::req(r)
    ct <- r$cost
    out <- ct[, setdiff(names(ct), c("Difference", "lower.CL", "upper.CL",
                                     "p", "Warm_mean", "Percent")),
              drop = FALSE]
    out$`Extra EE` <- signif(ct$Difference, 3)
    out$`95% CI` <- sprintf("%.3g to %.3g", ct$lower.CL, ct$upper.CL)
    out$`% of warm EE` <- sprintf("%.0f%%", ct$Percent)
    out$p <- format_p(ct$p)
    out
  }, striped = TRUE, spacing = "s")

  register_comparison_outputs(output, "th", shiny::reactive({
    r <- thermo()
    shiny::req(r)
    r$comparison
  }), th_label)

  # ----------------------------------------------------------
  # Energy balance
  # ----------------------------------------------------------

  eb_result <- shiny::reactive({
    tab <- th_table()
    if (!"EnergyBalance" %in% names(tab)) {
      return(list(error = paste(
        "No diet was set, so energy intake and balance are not",
        "available. Set the diet's kcal/g on the Import & align tab.")))
    }
    tryCatch(mt_energy_balance_check(tab, input$eb_days),
             error = function(e) list(error = conditionMessage(e)))
  })

  output$eb_status <- shiny::renderUI({
    r <- eb_result()
    if (!is.null(r$error)) {
      return(shiny::div(class = "alert alert-warning mt-2", r$error))
    }
    NULL
  })

  eb_plot <- shiny::reactive({
    r <- eb_result()
    shiny::req(is.null(r$error))
    app_plot_energy_balance(r, th_table())
  })
  register_hover_plot(input, output, "eb_plot", eb_plot)

  output$eb_summary <- shiny::renderUI({
    r <- eb_result()
    shiny::req(is.null(r$error))
    expected <- 1 / 9.4
    mean_eb <- mean(r$animals$EnergyBalance, na.rm = TRUE)
    mean_dm <- mean(r$animals$MassChange, na.rm = TRUE)
    shiny::div(
      class = "small",
      shiny::p(sprintf(
        "On average animals were %s by %.1f kcal/day and %s %.2f g/day.",
        if (mean_eb >= 0) "in surplus" else "in deficit", abs(mean_eb),
        if (mean_dm >= 0) "gained" else "lost", abs(mean_dm)),
        if (mean_eb > 1 && mean_dm > 0) sprintf(
          " Storing %.1f kcal/day as tissue would need roughly %.2f-%.2f g/day of gain (fat to lean), so intake looks too high or EE too low.",
          mean_eb, mean_eb / 9.4, mean_eb / 1.5)),
      shiny::p(sprintf(
        "Across %d animals, each extra kcal/day of balance went with %.4f g/day of mass change (95%% CI %.4f to %.4f; r = %.2f).",
        r$n, r$slope, r$slope_ci[1], r$slope_ci[2], r$r)),
      shiny::p(sprintf(
        "If the surplus were stored as fat (about 9.4 kcal/g), the slope would be near %.3f g per kcal; lean tissue (about 1 kcal/g wet mass) would give a steeper slope.",
        expected)),
      shiny::p(
        "A slope near zero, or animals in positive balance that lose",
        " mass, points to unmeasured losses (spillage counted as",
        " eaten, faeces, a wrong kcal/g) or to calorimetry drift.",
        " Mean balance per animal over the selected days is plotted",
        " against its body mass trend."
      )
    )
  })

  list(ee_table = ee_table)
}
