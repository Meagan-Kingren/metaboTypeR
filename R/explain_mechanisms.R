#' Explain conditional physiological contributions to a phenotype
#'
#' Fits a longitudinal mixed-effects model and performs conditional Shapley
#' decomposition for designated physiological or mechanistic variables.
#' Variables supplied through `adjustment_covariates` are included in every
#' subset model but do not receive Shapley contributions.
#'
#' @param data A data frame containing the outcome, adjustment covariates,
#'   mechanism variables, subject identifier, and experimental-day variable.
#' @param outcome A single character string naming the numeric outcome.
#' @param adjustment_covariates A character vector naming variables that
#'   should be included in every subset model but excluded from attribution.
#' @param mechanism_variables A nonempty character vector naming physiological
#'   or mechanistic variables that should receive Shapley contributions.
#' @param subject_var A single character string naming the subject identifier.
#'   Defaults to `"subject.id"`.
#' @param day_var A single character string naming the experimental-day
#'   variable. Defaults to `"exp.day"`.
#'
#' @param random_effects Optional extra random-effect terms, e.g.
#'   `"(1 | run_id)"`, added to every model.
#' @return An object of class `metabo_phenotype` containing the fitted model,
#'   conditional Shapley variance partition, numerical stability diagnostics,
#'   and generated interpretation.
#'
#' @details
#' Mechanistic attribution partitions incremental Nakagawa marginal R2 among
#' the supplied `mechanism_variables`, conditional on all variables supplied
#' through `adjustment_covariates`.
#'
#' This is statistical attribution. The function does not independently
#' establish mediation or a causal biological mechanism.
#'
#' @examples
#' \dontrun{
#' result <- explain_mechanisms(
#'   data = analysis_data,
#'   outcome = "kcal_hr_M",
#'   adjustment_covariates = c(
#'     "sex",
#'     "exp.day",
#'     "injury",
#'     "housing_temp"
#'   ),
#'   mechanism_variables = c(
#'     "Food_QC",
#'     "BodyMass_QC",
#'     "PedMeters_QC"
#'   )
#' )
#' }
#'
#' @export
explain_mechanisms <- function(
    data,
    outcome,
    adjustment_covariates,
    mechanism_variables,
    subject_var = "subject.id",
    day_var = "exp.day",
    random_effects = character()
) {

  explain_phenotype(
    data = data,
    outcome = outcome,
    adjustment_covariates =
      adjustment_covariates,
    explanatory_covariates =
      mechanism_variables,
    analysis_type = "mechanism",
    subject_var = subject_var,
    day_var = day_var,
    random_effects = random_effects
  )
}
