#' Compare Nested Mixed Models
#'
#' Compare candidate explanatory variables against
#' a baseline mixed effects model.
#'
#' @param data Data frame.
#' @param outcome Outcome variable.
#' @param baseline Baseline predictors.
#' @param candidate_covariates Variables to test.
#' @param subject_var Subject identifier.
#' @param day_var Random slope variable.
#'
#' @return metabo_model_set object.
#'
#' @export

compare_models <- function(

  data,

  outcome,

  baseline,

  candidate_covariates,

  subject_var = "subject.id",

  day_var = "exp.day"

) {

  models <- list()

  models$baseline <-

    build_model(

      data = data,

      outcome = outcome,

      predictors = baseline,

      subject_var = subject_var,

      day_var = day_var

    )

  for(v in candidate_covariates) {

    model_name <-

      paste0(
        "plus_",
        v
      )

    models[[model_name]] <-

      build_model(

        data = data,

        outcome = outcome,

        predictors = c(
          baseline,
          v
        ),

        subject_var = subject_var,

        day_var = day_var

      )

  }

  models$full <-

    build_model(

      data = data,

      outcome = outcome,

      predictors = c(
        baseline,
        candidate_covariates
      ),

      subject_var = subject_var,

      day_var = day_var

    )

  class(models) <- "metabo_model_set"

  models

}
