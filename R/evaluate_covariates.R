#' Evaluate Candidate Covariates
#'
#' Compare candidate biological explanations
#' against a baseline model and determine
#' whether treatment effects persist.
#'
#' @param data Data frame.
#' @param outcome Outcome variable.
#' @param baseline Baseline variables.
#' @param candidate_covariates Variables to evaluate.
#' @param treatment Variable of interest.
#' @param subject_var Subject identifier variable.
#' @param day_var Time variable for random slopes.
#' @param standardize Logical. Should candidate covariates be standardized?
#'
#' @return metabo_comparison object.
#'
#' @export

evaluate_covariates <- function(

  data,

  outcome,

  baseline,

  candidate_covariates,

  treatment,

  subject_var = "subject.id",

  day_var = "exp.day",

  standardize = FALSE

) {

  mods <-

    compare_models(

      data = data,

      outcome = outcome,

      baseline = baseline,

      candidate_covariates =
        candidate_covariates,

      subject_var = subject_var,

      day_var = day_var

    )

  comparison_table <-

    summarize_models(
      mods
    )

  treatment_table <-

    treatment_persistence(

      mods,

      treatment

    )

  importance_table <-

    variable_importance(
      comparison_table
    )

  out <- list(

    models =
      mods,

    model_table =
      comparison_table,

    treatment_summary =
      treatment_table,

    importance_summary =
      importance_table

  )

  class(out) <-
    "metabo_comparison"

  out

}
