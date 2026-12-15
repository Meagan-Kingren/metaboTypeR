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

  shiny::observeEvent(input$oc_outcome, {
    row <- catalog()[catalog()$key == input$oc_outcome, , drop = FALSE]
    if (nrow(row)) {
      shiny::updateCheckboxInput(session, "oc_adjust",
                                 value = isTRUE(row$body_mass))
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

  output$oc_time_plot <- shiny::renderPlot({
    shiny::req(input$oc_outcome %in% names(active_table()),
               length(input$oc_factors) > 0)
    app_plot_outcome_time(active_table(), input$oc_outcome,
                          input$oc_factors, outcome_info()$label,
                          input$oc_days)
  }, res = 96)

  output$oc_animal_plot <- shiny::renderPlot({
    shiny::req(input$oc_outcome %in% names(active_table()),
               length(input$oc_factors) > 0)
    app_plot_outcome_animals(active_table(), input$oc_outcome,
                             input$oc_factors, outcome_info()$label,
                             input$oc_days)
  }, res = 96)

  # ----------------------------------------------------------
  # Group comparison
  # ----------------------------------------------------------

  comparison <- shiny::reactiveVal(NULL)
  comparison_error <- shiny::reactiveVal(NULL)

  # A new outcome or setting clears the previous result.
  shiny::observeEvent(
    list(input$oc_outcome, input$oc_level, input$oc_factors,
         input$oc_days, input$oc_adjust, input$oc_day_model,
         phase_table()),
    {
      comparison(NULL)
      comparison_error(NULL)
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(input$oc_run, {

    comparison_error(NULL)

    out <- shiny::withProgress(message = "Fitting mixed model", value = 0.5, {
      tryCatch(
        mt_compare_outcome(
          active_table(),
          outcome = input$oc_outcome,
          factors = input$oc_factors,
          body_mass = if (isTRUE(input$oc_adjust)) {
            c("BodyMass_hourly", "BodyMass")[
              c("BodyMass_hourly", "BodyMass") %in%
                names(active_table())][1]
          } else NULL,
          day = input$oc_day_model %||% "linear",
          day_range = input$oc_days
        ),
        error = function(e) {
          comparison_error(conditionMessage(e))
          NULL
        }
      )
    })

    if (isTRUE(input$oc_adjust) && !is.null(out) &&
        is.null(out$body_mass$column)) {
      comparison_error("No body mass column is available for adjustment.")
    }

    comparison(out)
  })

  output$oc_results <- shiny::renderUI({

    if (!is.null(comparison_error())) {
      return(shiny::div(class = "alert alert-danger",
                        shiny::strong("The model could not be fitted: "),
                        comparison_error()))
    }

    r <- comparison()

    if (is.null(r)) {
      return(shiny::div(
        class = "alert alert-light border",
        "Press ", shiny::strong("Compare groups"), " to fit a mixed",
        " model with a random intercept per animal",
        if (isTRUE(input$oc_adjust)) " and body mass as a covariate",
        "."
      ))
    }

    bm <- r$body_mass

    shiny::tagList(
      bslib::card(
        bslib::card_header("Group comparison"),
        shiny::p(
          class = "small mb-2",
          format(r$n_obs, big.mark = ","), " observations from ",
          r$n_subjects, " animals. ",
          if (!is.null(bm$column)) {
            sprintf(paste0("Adjusted for body mass (%s): means are at ",
                           "the average body mass of %.1f g; each extra",
                           " gram adds %.4g to the outcome."),
                    bm$column, bm$mean, bm$slope)
          } else "Not adjusted for body mass. ",
          if (isTRUE(r$singular)) {
            shiny::span(class = "text-danger",
                        " The fit is singular: treat with caution.")
          }
        ),
        shiny::p(class = "small text-muted mb-2",
                 "Model: ", shiny::code(readable_formula(r, input$subject_var))),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::div(
            shiny::h6("Estimated means (95% CI)"),
            shiny::plotOutput("oc_emm_plot", height = "300px")
          ),
          shiny::div(
            shiny::h6("ANOVA (type III, Satterthwaite)"),
            shiny::div(style = "overflow-x: auto;",
                       shiny::tableOutput("oc_anova"))
          )
        )
      ),
      bslib::card(
        bslib::card_header("Pairwise differences (Tukey adjusted)"),
        shiny::div(style = "overflow-x: auto; max-height: 360px;",
                   shiny::tableOutput("oc_contrasts"))
      )
    )
  })

  output$oc_emm_plot <- shiny::renderPlot({
    shiny::req(comparison())
    app_plot_emmeans(comparison(), outcome_info()$label)
  }, res = 96)

  output$oc_anova <- shiny::renderTable({
    shiny::req(comparison())
    a <- comparison()$anova
    data.frame(
      Effect = a$Effect,
      `F` = sprintf("%.2f", a$`F value`),
      df = sprintf("%d, %.0f", as.integer(a$NumDF), a$DenDF),
      p = format_p(a$`Pr(>F)`),
      check.names = FALSE
    )
  }, striped = TRUE, spacing = "s")

  output$oc_contrasts <- shiny::renderTable({
    shiny::req(comparison())
    ct <- comparison()$contrasts
    out <- data.frame(Comparison = ct$contrast, check.names = FALSE)
    if ("Phase" %in% names(ct)) out$Phase <- ct$Phase
    out$Difference <- signif(ct$estimate, 3)
    out$`95% CI` <- sprintf("%.3g to %.3g", ct$lower.CL, ct$upper.CL)
    out$p <- format_p(ct$p.value)
    out
  }, striped = TRUE, spacing = "s")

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
  f <- r$formula
  f <- sub("^\\.y", r$outcome, f)
  f <- gsub("\\.mass", "body_mass", f)
  f <- gsub("\\.day", "day", f)
  gsub("\\.subject", subject_var %||% "animal", f)
}
