#' Explain a Metabolic Phenotype
#'
#' Compare biological explanations for an outcome
#' and determine whether treatment effects persist.
#'
#' @param data Data frame.
#' @param outcome Outcome variable.
#' @param treatment Variable of interest.
#' @param baseline Baseline model variables.
#' @param candidate_covariates Candidate explanatory variables.
#' @param subject_var Subject identifier.
#' @param day_var Time variable.
#' @param standardize Logical. Should candidate covariates be standardized?
#'
#' @return metabo_explanation object.
#'
#' @export

explain_outcome <- function(

  data,

  outcome,

  treatment,

  baseline,

  candidate_covariates,

  subject_var = "subject.id",

  day_var = "exp.day",

  standardize = FALSE

) {

  comparison <-

    evaluate_covariates(

      data = data,

      outcome = outcome,

      baseline = baseline,

      candidate_covariates =
        candidate_covariates,

      treatment = treatment,

      subject_var = subject_var,

      day_var = day_var,

      standardize = standardize

    )

  comparison$covariate_ranking <-

    rank_covariates(
      comparison
    )

  comparison$interpretation <-

    interpret_comparison(
      comparison
    )

  class(comparison) <-

    "metabo_explanation"

  comparison

}
