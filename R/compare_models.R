#' Compare Candidate Models
#'
#' @param data Data frame.
#' @param outcome Outcome variable.
#' @param baseline Baseline predictors.
#' @param candidate_covariates Candidate predictors.
#' @param subject_var Subject identifier.
#' @param day_var Time variable.
#' @param standardize Logical. Should candidate covariates be standardized?
#'
#' @return Named list of models.
#'
#' @export

compare_models <- function(

  data,

  outcome,

  baseline,

  candidate_covariates,

  subject_var = "subject.id",

  day_var = "exp.day",

  standardize = FALSE

) {

  dat <-

    prepare_comparison_data(

      data = data,

      outcome = outcome,

      baseline = baseline,

      candidate_covariates = candidate_covariates,

      subject_var = subject_var,

      day_var = day_var

    )

  if (standardize) {

    dat <-

      standardize_predictors(

        data = dat,

        variables = candidate_covariates

      )

  }

  models <- list()

  models$baseline <-

    build_model(

      data = dat,

      outcome = outcome,

      predictors = baseline,

      subject_var = subject_var,

      day_var = day_var

    )

  for (covariate in candidate_covariates) {

    name <-

      paste0(
        "plus_",
        covariate
      )

    models[[name]] <-

      build_model(

        data = dat,

        outcome = outcome,

        predictors = c(
          baseline,
          covariate
        ),

        subject_var = subject_var,

        day_var = day_var

      )

  }

  models$full <-

    build_model(

      data = dat,

      outcome = outcome,

      predictors = c(
        baseline,
        candidate_covariates
      ),

      subject_var = subject_var,

      day_var = day_var

    )

  attr(models, "nobs") <-

    nrow(dat)

  class(models) <-

    "metabo_model_set"

  models

}
