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

  if (!is.null(error)) {
    return(shiny::div(class = "alert alert-danger",
                      shiny::strong("The model could not be fitted: "),
                      error))
  }

  if (is.null(r)) {
    return(shiny::div(
      class = "alert alert-light border",
      "Press ", shiny::strong("Compare groups"), " to fit the model",
      if (adjust) " with body mass as a covariate", "."
    ))
  }

  bm <- r$body_mass
  mixed <- !isFALSE(r$mixed)

  shiny::tagList(
    bslib::card(
      bslib::card_header("Group comparison"),
      shiny::p(
        class = "small mb-2",
        format(r$n_obs, big.mark = ","), " observations from ",
        r$n_subjects, " animals",
        if (mixed) " (random intercept per animal). " else
          " (one value per animal: linear model). ",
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
