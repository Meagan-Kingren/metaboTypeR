#' Explain Phenotype Variation
#'
#' Quantify biological contributors to
#' phenotype variability.
#'
#' @param data Data frame.
#' @param outcome Outcome variable.
#' @param adjustment_covariates Variables retained in all models.
#' @param explanatory_covariates Candidate explanatory variables.
#' @param subject_var Subject identifier.
#' @param day_var Time variable.
#'
#' @return metabo_phenotype object.
#'
#' @export

explain_phenotype <- function(

  data,

  outcome,

  adjustment_covariates,

  explanatory_covariates,

  subject_var = "subject.id",

  day_var = "exp.day"

) {

  full_model <-

    build_model(

      data = data,

      outcome = outcome,

      predictors = c(

        adjustment_covariates,

        explanatory_covariates

      ),

      subject_var = subject_var,

      day_var = day_var

    )

  phenotype <- list(

    model = full_model,

    variance_partition =

      variance_partition(
        full_model
      )

  )

  phenotype$interpretation <-

    interpret_phenotype(
      phenotype
    )

  class(phenotype) <-

    "metabo_phenotype"

  phenotype

}
