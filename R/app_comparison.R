# ============================================================
# app_comparison.R
# metaboTypeR
#
# Shared display of mt_compare_outcome() results, used by the
# Outcomes and Rhythms tabs. Output ids are prefixed, e.g.
# "oc_anova" and "rh_anova".
# ============================================================

comparison_results_ui <- function(r, error, prefix, subject_var,
                                  adjust = FALSE) {

  if (!is.null(r) && is.null(error)) {
    return(comparison_results_body(r, prefix, subject_var))
  }

  if (!is.null(error)) {
    return(shiny::div(class = "alert alert-danger",
                      shiny::strong("The model could not be fitted: "),
                      error))
  }

  if (is.null(r)) {
    return(shiny::div(
      class = "alert alert-light border",
      "Press ", shiny::strong("Compare groups"), " to fit the model",
      if (adjust) " with the chosen covariate (ANCOVA)", "."
    ))
  }

  NULL
}


comparison_results_body <- function(r, prefix, subject_var) {

  mixed <- !isFALSE(r$mixed)
  cov <- r$covariates

  shiny::tagList(
    if (length(r$notes)) {
      shiny::div(class = "alert alert-info small",
                 shiny::tags$ul(class = "mb-0",
                                lapply(r$notes, shiny::tags$li)))
    },
    bslib::card(
      bslib::card_header("Group comparison"),
      shiny::p(
        class = "small mb-2",
        format(r$n_obs, big.mark = ","), " observations from ",
        r$n_subjects, " animals",
        if (mixed) {
          paste0(" (random intercept per animal",
                 if (isTRUE(r$run_effect)) " and per run" else "", "). ")
        } else " (one value per animal: linear model). ",
        covariate_sentence(cov),
        if (isTRUE(r$singular)) {
          shiny::span(class = "text-danger",
                      " The fit is singular: treat with caution.")
        }
      ),
      if (!is.null(r$slope_check)) slope_check_line(r$slope_check),
      shiny::p(class = "small text-muted mb-2",
               "Model: ", shiny::code(readable_formula(r, subject_var))),
      bslib::layout_columns(
        col_widths = c(6, 6),
        shiny::div(
          shiny::h6("Estimated means (95% CI)"),
          shiny::plotOutput(paste0(prefix, "_emm_plot"), height = "300px")
        ),
        shiny::div(
          shiny::h6(if (mixed) "ANOVA (type III, Satterthwaite)" else
            "ANOVA (type III)"),
          shiny::div(style = "overflow-x: auto;",
                     shiny::tableOutput(paste0(prefix, "_anova")))
        )
      )
    ),
    bslib::card(
      bslib::card_header("Pairwise differences (Tukey adjusted)"),
      shiny::div(style = "overflow-x: auto; max-height: 360px;",
                 shiny::tableOutput(paste0(prefix, "_contrasts")))
    )
  )
}


covariate_sentence <- function(cov) {
  if (is.null(cov) || !nrow(cov)) return("Not adjusted for covariates. ")
  parts <- sprintf("%s (mean %.3g; slope %.3g per unit)", cov$Label,
                   cov$Mean, cov$Slope)
  paste0("Adjusted for ", paste(parts, collapse = " and "),
         ": means are at the average ",
         tolower(paste(cov$Label, collapse = " and ")), ". ")
}


slope_check_line <- function(check) {
  ok <- all(check$Equal_slopes)
  shiny::p(
    class = paste("small mb-2", if (ok) "text-success" else "text-danger"),
    shiny::strong("Equal-slopes check: "),
    paste0(check$Covariate, " x group p = ", format_p(check$p),
           collapse = "; "),
    if (ok) " (slopes similar across groups; ANCOVA assumption met)." else
      " (slopes differ between groups; see note above)."
  )
}


register_comparison_outputs <- function(output, prefix, comparison,
                                        label) {

  output[[paste0(prefix, "_emm_plot")]] <- shiny::renderPlot({
    shiny::req(comparison())
    app_plot_emmeans(comparison(), label())
  }, res = 96)

  output[[paste0(prefix, "_anova")]] <- shiny::renderTable({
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

  output[[paste0(prefix, "_contrasts")]] <- shiny::renderTable({
    shiny::req(comparison())
    ct <- comparison()$contrasts
    out <- data.frame(Comparison = ct$contrast, check.names = FALSE)
    if ("Phase" %in% names(ct)) out$Phase <- ct$Phase
    out$Difference <- signif(ct$estimate, 3)
    out$`95% CI` <- sprintf("%.3g to %.3g", ct$lower.CL, ct$upper.CL)
    out$p <- format_p(ct$p.value)
    out
  }, striped = TRUE, spacing = "s")

  invisible(NULL)
}


# Choices for the "Adjust for" menu, and the default for an outcome.

covariate_choices <- function(table) {
  have <- names(table)
  ch <- c("None" = "")
  if ("BodyMass_hourly" %in% have) {
    ch <- c(ch, "Body mass (that day, hourly QC)" = "BodyMass_hourly")
  }
  if ("LeanMass_g" %in% have) ch <- c(ch, "Lean mass" = "LeanMass_g")
  if (all(c("LeanMass_g", "FatMass_g") %in% have)) {
    ch <- c(ch, "Lean + fat mass" = "LeanMass_g+FatMass_g")
  }
  other <- setdiff(attr(table, "animal_covariates"),
                   c("LeanMass_g", "FatMass_g"))
  if (length(other)) ch <- c(ch, stats::setNames(other, other))
  ch
}

default_covariate <- function(table, adjust) {
  if (!isTRUE(adjust)) return("")
  if ("LeanMass_g" %in% names(table)) return("LeanMass_g")
  if ("BodyMass_hourly" %in% names(table)) return("BodyMass_hourly")
  ""
}

parse_covariates <- function(x) {
  if (is.null(x) || !nzchar(x)) return(character())
  strsplit(x, "+", fixed = TRUE)[[1]]
}
