# ============================================================
# app_mediation.R
# metaboTypeR
#
# Time-window inputs shared by several tabs, the "Early vs
# late" card of the Outcomes tab, and the "Mediation" tab.
# ============================================================


# ------------------------------------------------------------
# Window inputs
# ------------------------------------------------------------

window_inputs <- function(prefix) {
  row <- function(i, name, value) {
    shiny::div(
      class = "mb-2",
      shiny::textInput(paste0(prefix, "_n", i), NULL, value = name,
                       width = "100%"),
      shiny::sliderInput(paste0(prefix, "_d", i), NULL, min = 1, max = 14,
                         value = value, step = 1, width = "100%")
    )
  }
  shiny::tagList(row(1, "Acute", c(1, 3)), row(2, "Chronic", c(7, 14)))
}


update_window_sliders <- function(session, input, prefix, days) {
  defaults <- list(c(days[1], min(days[1] + 2, days[2])),
                   c(min(days[1] + 6, days[2]), days[2]))
  for (i in 1:2) {
    id <- paste0(prefix, "_d", i)
    cur <- input[[id]]
    keep <- length(cur) == 2 && all(cur >= days[1] & cur <= days[2])
    shiny::updateSliderInput(session, id, min = days[1], max = days[2],
                             value = if (keep) cur else defaults[[i]])
  }
}


read_windows <- function(input, prefix) {
  w <- list()
  for (i in 1:2) {
    nm <- trimws(input[[paste0(prefix, "_n", i)]] %||% "")
    if (!nzchar(nm)) nm <- paste("Window", i)
    w[[nm]] <- as.numeric(input[[paste0(prefix, "_d", i)]])
  }
  if (length(w) < 2) {
    stop("Give the two windows different names.", call. = FALSE)
  }
  w
}


# ------------------------------------------------------------
# Plots
# ------------------------------------------------------------

# Group differences in each window, with 95% CI.

app_plot_window_effects <- function(result, label) {

  e <- result$effects
  e$Window <- factor(e$Window, levels = names(result$windows))
  e$Row <- paste0(e$Factor, ": ", e$Comparison)

  ggplot2::ggplot(e, ggplot2::aes(x = Window, y = Estimate,
                                  colour = Row, group = Row)) +
    ggplot2::geom_hline(yintercept = 0, colour = app_ink()$ref) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lower.CL, ymax = upper.CL),
                           width = 0.12,
                           position = ggplot2::position_dodge(0.3)) +
    ggplot2::geom_point(size = 2.8,
                        position = ggplot2::position_dodge(0.3)) +
    ggplot2::geom_line(position = ggplot2::position_dodge(0.3),
                       alpha = 0.6) +
    ggplot2::labs(x = NULL, y = wrap_label(paste("Difference in", label),
                                           34),
                  colour = NULL) +
    app_theme(base_size = 13) +
    ggplot2::theme(legend.position = "bottom",
                   panel.grid.minor = ggplot2::element_blank())
}


# Total, direct and indirect effects with intervals.

app_plot_mediation <- function(result) {

  e <- result$effects
  e$Part <- paste0(e$Window, if (any(nzchar(e$Subgroup)))
    paste0(" \u00b7 ", e$Subgroup) else "")
  if (length(unique(e$Comparison)) > 1) {
    e$Part <- paste0(e$Part, " \u00b7 ", e$Comparison)
  }
  if (all(e$Window == "All")) {
    e$Part <- sub("^All( \u00b7 )?", "", e$Part)
    if (all(!nzchar(e$Part))) e$Part <- e$Comparison
  }
  e$Path <- factor(e$Path, levels = rev(unique(e$Path)))
  e$Type <- ifelse(e$Path == "Total", "Total",
                   ifelse(e$Path == "Direct", "Direct", "Indirect"))
  ink <- app_ink()

  ggplot2::ggplot(e, ggplot2::aes(x = Estimate, y = Path, colour = Type)) +
    ggplot2::geom_vline(xintercept = 0, colour = ink$ref) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lower, xmax = upper),
                           width = 0.25, orientation = "y",
                           na.rm = TRUE) +
    ggplot2::geom_point(size = 2.8) +
    ggplot2::scale_colour_manual(
      values = c(Total = ink$text, Direct = app_colors[["adjustment"]],
                 Indirect = app_colors[["mechanism"]]),
      guide = "none") +
    ggplot2::facet_wrap(~ Part, ncol = 1, scales = "free_y") +
    ggplot2::labs(
      x = paste0("Effect on ", result$outcome,
                 if (nzchar(result$outcome_unit))
                   paste0(" (", result$outcome_unit,
                          if (is.null(result$phase)) " per day" else
                            paste0(" per ", tolower(result$phase),
                                   " phase"), ")")),
      y = NULL) +
    app_theme(base_size = 13) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}


# Plain-language summary of a mediation result.

mediation_summary <- function(result) {
  e <- result$effects
  parts <- split(e, paste(e$Window, e$Subgroup, e$Comparison, sep = "\r"))
  unit <- paste0(result$outcome_unit,
                 if (is.null(result$phase)) " per day" else
                   paste0(" per ", tolower(result$phase), " phase"))
  lines <- vapply(parts, function(x) {
    tot <- x[x$Path == "Total", ]
    dir <- x[x$Path == "Direct", ]
    ind <- x[startsWith(x$Path, "Via"), ]
    where <- paste(c(if (x$Window[1] != "All")
      paste0(x$Window[1], " (days ", x$Days[1], ")"),
      if (nzchar(x$Subgroup[1])) x$Subgroup[1]), collapse = ", ")
    ci <- function(r) if (is.finite(r$lower)) {
      sprintf(" (95%% CI %.2f to %.2f)", r$lower, r$upper)
    } else ""
    sig <- ind[is.finite(ind$lower) & (ind$lower > 0 | ind$upper < 0), ]
    paste0(
      if (nzchar(where)) paste0(where, ": ") else "",
      x$Comparison[1], " changes ", result$outcome, " by ",
      sprintf("%+.2f", tot$Estimate), " ", unit, ci(tot), ". ",
      if (nrow(sig)) {
        paste0("Of this, ", paste(sprintf(
          "%+.2f (%.0f%%) runs through %s", sig$Estimate,
          100 * sig$Proportion, sig$Mediator), collapse = "; "), ". ")
      } else {
        "No mediator carries a clear share of it. "
      },
      sprintf("The direct part (not through the mediators) is %+.2f%s.",
              dir$Estimate, ci(dir)))
  }, character(1))
  unname(lines)
}


# ------------------------------------------------------------
# Mediation tab
# ------------------------------------------------------------

labelled_choices <- function(cat_) {
  if (is.null(cat_) || !nrow(cat_)) return(character())
  stats::setNames(cat_$key, ifelse(nzchar(cat_$unit),
                                   paste0(cat_$label, " (", cat_$unit, ")"),
                                   cat_$label))
}

app_mediation_ui <- function() {

  bslib::nav_panel(
    "Mediation",
    value = "mediation",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 340,
        guide_link("mediation"),
        shiny::selectInput("med_outcome", "Outcome", choices = NULL),
        shiny::selectInput(
          "med_phase", "Phase",
          choices = c("Whole day" = "", "Dark" = "Dark", "Light" = "Light")),
        shiny::selectInput("med_treatment", "Treatment", choices = NULL),
        shiny::selectizeInput("med_mediators", "Possible mediators",
                              choices = NULL, multiple = TRUE),
        shiny::helpText(
          "Measured variables the treatment might act through, e.g.",
          "food intake, activity, body mass."),
        shiny::selectizeInput("med_factors", "Adjust for other factors",
                              choices = NULL, multiple = TRUE),
        shiny::selectInput("med_cov", "Adjust for (covariate)",
                           choices = c("None" = "")),
        shiny::selectInput("med_by", "Separately within each level of",
                           choices = c("(none)" = "")),
        shiny::radioButtons(
          "med_time", "Time",
          choices = c("One period" = "one",
                      "Compare two windows" = "windows"),
          selected = "one", inline = TRUE),
        shiny::conditionalPanel(
          "input.med_time == 'one'",
          shiny::sliderInput("med_days", "Experimental days", min = 1,
                             max = 2, value = c(1, 2), step = 1)
        ),
        shiny::conditionalPanel(
          "input.med_time == 'windows'",
          window_inputs("med_w")
        ),
        shiny::numericInput("med_B", "Bootstrap resamples", value = 1000,
                            min = 0,
                            max = min(5000, app_max_bootstrap("mediation")),
                            step = 100),
        shiny::actionButton("med_run", "Estimate mediation",
                            class = "btn-primary w-100 mt-2",
                            icon = shiny::icon("diagram-project"))
      ),
      shiny::div(
        class = "alert alert-light border small",
        shiny::strong("What this shows. "),
        "How much of the treatment's effect on the outcome goes along",
        " with a change in each mediator (indirect effect = effect of",
        " the treatment on the mediator x effect of the mediator on",
        " the outcome), and how much remains (direct effect). Each",
        " animal contributes its mean over the selected days; run is",
        " adjusted for when there are 3 or more runs. Mediation shows",
        " how an effect is shared, not proof of mechanism: it assumes",
        " nothing unmeasured drives both mediator and outcome."
      ),
      shiny::uiOutput("med_results")
    )
  )
}


app_mediation_server <- function(input, output, session, phase_table) {

  tables <- shiny::reactive({
    pt <- phase_table()
    shiny::req(pt)
    list(phase = pt, daily = mt_daily_table(pt))
  })

  shiny::observeEvent(tables(), {
    pt <- tables()$phase
    cat_ <- attr(pt, "catalog")
    cat_ <- cat_[cat_$key %in% names(pt), , drop = FALSE]
    energy <- cat_[cat_$domain %in% c("Energy expenditure",
                                      "Energy balance"), ]
    shiny::updateSelectInput(
      session, "med_outcome",
      choices = labelled_choices(energy),
      selected = if (isTRUE(input$med_outcome %in% energy$key))
        input$med_outcome else
          intersect(c("TEE", "TEE_hourly", energy$key), energy$key)[1])

    med <- cat_[cat_$domain %in% c("Feeding", "Drinking", "Movement",
                                   "Body mass", "RER", "Water loss"), ]
    shiny::updateSelectizeInput(
      session, "med_mediators",
      choices = labelled_choices(med),
      selected = if (length(input$med_mediators))
        intersect(input$med_mediators, med$key) else
          intersect(c("Food", "PedMeters"), med$key))

    vars <- attr(pt, "animal_vars")
    treat <- if (isTRUE(input$med_treatment %in% vars)) input$med_treatment
      else app_guess_column(vars, c("injury", "treatment", "genotype",
                                    "diet"))
    if (!nzchar(treat)) treat <- vars[1]
    shiny::updateSelectInput(session, "med_treatment", choices = vars,
                             selected = treat)
    shiny::updateSelectInput(session, "med_by",
                             choices = c("(none)" = "", vars),
                             selected = input$med_by %||% "")

    days <- range(pt$exp.phase_day[pt$Full], na.rm = TRUE)
    shiny::updateSliderInput(session, "med_days", min = days[1],
                             max = days[2], value = days)
    update_window_sliders(session, input, "med_w", days)
  })

  shiny::observeEvent(list(tables(), input$med_treatment, input$med_by), {
    pt <- tables()$phase
    vars <- setdiff(attr(pt, "animal_vars"),
                    c(input$med_treatment, input$med_by, "group", "Sex",
                      "sex"))
    sel <- intersect(input$med_factors, vars)
    if (!length(sel)) sel <- intersect(c("housing_temp", "diet",
                                         "treatment", "genotype"), vars)
    shiny::updateSelectizeInput(session, "med_factors", choices = vars,
                                selected = sel)
  })

  shiny::observeEvent(list(tables(), input$med_outcome), {
    shiny::req(input$med_outcome)
    pt <- tables()$phase
    cat_ <- attr(pt, "catalog")
    bm <- cat_$body_mass[cat_$key == input$med_outcome]
    shiny::updateSelectInput(session, "med_cov",
                             choices = covariate_choices(pt),
                             selected = default_covariate(pt, bm))
  })

  result <- shiny::reactiveVal(NULL)
  error <- shiny::reactiveVal(NULL)

  shiny::observeEvent(input$med_run, {
    error(NULL)
    out <- shiny::withProgress(
      message = "Estimating mediation", value = 0.4,
      tryCatch({
        phase <- input$med_phase %||% ""
        tab <- if (nzchar(phase)) tables()$phase else tables()$daily
        mt_mediation(
          tab, outcome = input$med_outcome,
          treatment = input$med_treatment,
          mediators = input$med_mediators,
          factors = input$med_factors,
          covariates = parse_covariates(input$med_cov),
          day_range = if (input$med_time == "one") input$med_days,
          windows = if (input$med_time == "windows") {
            read_windows(input, "med_w")
          },
          phase = if (nzchar(phase)) phase,
          by = if (nzchar(input$med_by %||% "")) input$med_by,
          B = app_cap_bootstrap(input$med_B, "mediation", session)
        )
      }, error = function(e) {
        error(conditionMessage(e))
        NULL
      })
    )
    result(out)
  })

  output$med_results <- shiny::renderUI({
    if (!is.null(error())) {
      return(shiny::div(class = "alert alert-danger",
                        shiny::strong("Could not estimate: "), error()))
    }
    r <- result()
    if (is.null(r)) {
      return(shiny::div(class = "alert alert-light border",
                        "Choose the outcome, treatment and mediators, ",
                        "then press ", shiny::strong("Estimate mediation"),
                        "."))
    }
    n_parts <- length(unique(paste(r$effects$Window, r$effects$Subgroup,
                                   r$effects$Comparison)))
    shiny::tagList(
      bslib::card(
        bslib::card_header("Summary"),
        shiny::tags$ul(lapply(mediation_summary(r), shiny::tags$li)),
        if (length(r$notes)) {
          shiny::p(class = "text-muted small mb-0",
                   paste(r$notes, collapse = " "))
        }
      ),
      bslib::card(
        bslib::card_header("Total, direct and indirect effects"),
        shiny::plotOutput(
          "med_plot",
          height = paste0(60 + n_parts * (50 + 34 * (2 + length(r$mediators))),
                          "px")),
        shiny::div(style = "overflow-x: auto;",
                   shiny::tableOutput("med_table"))
      ),
      bslib::card(
        bslib::card_header("Paths: treatment to mediator (a), mediator to outcome (b)"),
        shiny::div(style = "overflow-x: auto;",
                   shiny::tableOutput("med_paths")),
        shiny::helpText("Indirect effect = a x b. b is adjusted for the",
                        "treatment and the other mediators.")
      ),
      bslib::card(
        bslib::card_header("Download"),
        shiny::div(class = "d-flex gap-2 flex-wrap",
                   shiny::downloadButton("med_dl", "Mediation (.csv)"),
                   shiny::downloadButton("med_dl_paths", "Paths (.csv)"))
      )
    )
  })

  output$med_plot <- shiny::renderPlot({
    r <- result()
    shiny::req(r)
    app_plot_mediation(r)
  }, res = 96)

  output$med_table <- shiny::renderTable({
    r <- result()
    shiny::req(r)
    e <- r$effects
    data.frame(
      Window = ifelse(e$Window == "All", "", paste0(e$Window, " (",
                                                    e$Days, ")")),
      Subgroup = e$Subgroup, Comparison = e$Comparison, Path = e$Path,
      Effect = sprintf("%+.3f", e$Estimate),
      `95% CI` = ifelse(is.finite(e$lower),
                        sprintf("%.3f to %.3f", e$lower, e$upper), "-"),
      `% of total` = ifelse(e$Path == "Total", "100",
                            sprintf("%.0f", round(100 * e$Proportion) + 0)),
      p = ifelse(is.finite(e$p), format_p(e$p), "-"),
      Animals = e$n_animals,
      check.names = FALSE, stringsAsFactors = FALSE)
  }, striped = TRUE, spacing = "s")

  output$med_paths <- shiny::renderTable({
    r <- result()
    shiny::req(r)
    p <- r$paths
    data.frame(
      Window = p$Window, Subgroup = p$Subgroup, Comparison = p$Comparison,
      Mediator = p$Mediator,
      a = paste(sprintf("%+.3g", p$a), p$a_unit),
      b = paste(sprintf("%+.3g", p$b), p$b_unit),
      stringsAsFactors = FALSE)
  }, striped = TRUE, spacing = "s")

  output$med_dl <- shiny::downloadHandler(
    filename = function() "metaboTypeR_mediation.csv",
    content = function(file) {
      utils::write.csv(result()$effects, file, row.names = FALSE)
    }
  )

  output$med_dl_paths <- shiny::downloadHandler(
    filename = function() "metaboTypeR_mediation_paths.csv",
    content = function(file) {
      utils::write.csv(result()$paths, file, row.names = FALSE)
    }
  )
}
