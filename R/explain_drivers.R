#' Explain experimental-driver contributions to a phenotype
#'
#' Fits a longitudinal mixed-effects model and performs conditional Shapley
#' decomposition for designated experimental-driver variables. Variables
#' supplied through `adjustment_covariates` are included in every subset
#' model but do not receive Shapley contributions.
#'
#' @param data A data frame containing the outcome, adjustment covariates,
#'   driver variables, subject identifier, and experimental-day variable.
#' @param outcome A single character string naming the numeric outcome.
#' @param adjustment_covariates A character vector naming variables that
#'   should be included in every subset model but excluded from attribution.
#' @param driver_variables A nonempty character vector naming experimental
#'   driver variables that should receive Shapley contributions.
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
#' Driver attribution partitions incremental Nakagawa marginal R2 among the
#' supplied `driver_variables`, conditional on the variables supplied through
#' `adjustment_covariates`.
#'
#' The resulting percentages are shares of incremental marginal R2, not
#' percentages of total observed phenotype variance and not causal effects.
#'
#' @examples
#' \dontrun{
#' result <- explain_drivers(
#'   data = analysis_data,
#'   outcome = "kcal_hr_M",
#'   adjustment_covariates = c(
#'     "sex",
#'     "exp.day"
#'   ),
#'   driver_variables = c(
#'     "injury",
#'     "housing_temp"
#'   )
#' )
#' }
#'
#' @export
explain_drivers <- function(
    data,
    outcome,
    adjustment_covariates,
    driver_variables,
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
      driver_variables,
    analysis_type = "driver",
    subject_var = subject_var,
    day_var = day_var,
    random_effects = random_effects
  )
}
