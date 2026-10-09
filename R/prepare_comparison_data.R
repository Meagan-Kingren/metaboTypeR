#' Prepare Data for Model Comparison
#'
#' Ensures all models are fit using the
#' same complete-case dataset.
#'
#' @param data Data frame.
#' @param outcome Outcome variable.
#' @param baseline Baseline predictors.
#' @param candidate_covariates Candidate predictors.
#' @param subject_var Subject identifier.
#' @param day_var Time variable.
#'
#' @return Complete-case data frame.
#'
#' @export

prepare_comparison_data <- function(
    data,
    outcome,
    baseline,
    candidate_covariates,
    subject_var = "subject.id",
    day_var = "exp.day"
) {

  vars_needed <-

    unique(

      c(

        outcome,
        baseline,
        candidate_covariates,
        subject_var,
        day_var

      )

    )

  data_complete <-

    data[
      stats::complete.cases(
        data[, vars_needed]
      ),
    ]

  data_complete

}
