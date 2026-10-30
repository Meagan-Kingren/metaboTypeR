#' Explain Phenotype Variation
#'
#' Quantify contributors to phenotype variation
#' using Shapley variance decomposition.
#'
#' @param data Data frame containing phenotype data.
#' @param outcome Outcome variable.
#' @param adjustment_covariates Variables retained in all models.
#' @param explanatory_covariates Variables evaluated for attribution.
#' @param analysis_type One of "general", "driver", or "mechanism".
#' @param subject_var Subject identifier column.
#' @param day_var Time variable column.
#'
#' @return A metabo_phenotype object.
#'
#' @export

explain_phenotype <- function(

  data,

  outcome,

  adjustment_covariates,

  explanatory_covariates,

  analysis_type = c(
    "general",
    "driver",
    "mechanism"
  ),

  subject_var = "subject.id",

  day_var = "exp.day"

) {

  analysis_type <-

    match.arg(
      analysis_type
    )

  full_model <-

    build_model(

      data = data,

      outcome = outcome,

      predictors = c(

        adjustment_covariates,

        explanatory_covariates

      ),

      subject_var =
        subject_var,

      day_var =
        day_var

    )

  phenotype <- list(

    model =
      full_model,

    analysis_type =
      analysis_type,

    adjustment_covariates =
      adjustment_covariates,

    explanatory_covariates =
      explanatory_covariates,

    variance_partition =

      variance_partition(
        full_model
      )

  )

  phenotype$stability <-

    check_attribution_stability(
      phenotype
    )

  phenotype$interpretation <-

    interpret_phenotype(
      phenotype
    )

  class(phenotype) <-

    "metabo_phenotype"

  phenotype

}
